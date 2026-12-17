use std::{
    collections::{BTreeMap, HashSet},
    process::Command,
    sync::Arc,
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};

use crate::{
    RepositoryPath,
    command::{CommandLimits, read_command},
    repository::{RepositoryRead, RepositoryState},
    resolve_argument,
    snapshot::{
        ChangeKind, ContentClassification, LineStats, ObjectState, ObservedPath, PathRecord,
        PathState, Relocation, WorktreeStamp, read_index_stamp,
    },
    stash::{StashSide, StashSource, StashTarget},
    store::RepositoryStore,
};

/// Stops pull request preparation when the selected commits cannot merge cleanly.
#[derive(Debug)]
pub struct MergeConflict;

impl std::fmt::Display for MergeConflict {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("Merge conflicts. Resolve them before creating the PR.")
    }
}

impl std::error::Error for MergeConflict {}

#[derive(Clone, Debug)]
pub struct ComparisonRequest {
    pub reference: String,
    /// Pinned head for a merge-base comparison, or absent for existing comparison modes.
    pub head: Option<String>,
    /// Compare the base with tracked files saved in the checked-out worktree.
    pub worktree: bool,
    pub path: Option<RepositoryPath>,
}

#[derive(Debug)]
pub struct ComparisonObservation {
    /// Retain old-to-new branch paths before narrowing the displayed file list.
    pub renames: BTreeMap<String, String>,
    /// Index identity observed together with a base-to-index comparison.
    pub index_stamp: Option<crate::snapshot::IndexStamp>,
    pub commit: gix::ObjectId,
    /// Full symbolic ref, or commit ID for a detached worktree.
    pub checkout: Option<String>,
    pub worktree: bool,
    pub path: Vec<ObservedPath>,
}

/// Identify the branch being reviewed independently of its moving tip.
pub fn checkout_identity(repository: &gix::Repository) -> Result<String> {
    use crate::snapshot::HeadState;
    Ok(match crate::snapshot::read_head(repository)? {
        HeadState::Detached { target } => target.to_string(),
        HeadState::Attached { reference, .. } | HeadState::Unborn { reference } => {
            String::from_utf8(reference).unwrap_or_else(|error| {
                // Ref names can contain non-UTF-8 bytes. Never collapse them with lossy decoding.
                format!("bytes:{:02x?}", error.as_bytes())
            })
        }
    })
}

/// Compare the immutable snapshots of one stash layer without reading the live checkout.
pub async fn observe_stash(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    target: StashTarget,
    side: StashSide,
) -> Result<ComparisonObservation> {
    let worker = Arc::clone(&repository);
    let analysis = Arc::clone(&store.analysis);
    let generation = repository.generation();
    Ok(store
        .read(
            repository,
            target.object.len(),
            move |local, cancellation| {
                let mut check = || cancellation.check();
                let source = StashSource::select(&local, &target)?;
                let (before, after) = match side {
                    StashSide::Staged => (Some(source.base), source.index),
                    StashSide::Unstaged => (Some(source.index), source.worktree),
                    StashSide::Untracked => {
                        let Some(untracked) = source.untracked else {
                            return Ok(ComparisonObservation {
                                renames: BTreeMap::new(),
                                index_stamp: None,
                                checkout: None,
                                commit: source.worktree,
                                worktree: false,
                                path: Vec::new(),
                            });
                        };
                        (None, untracked)
                    }
                };
                let mut command = crate::writer::git_command(&worker)?;
                command.args([
                    "diff-tree",
                    "--root",
                    "--no-commit-id",
                    "-r",
                    "--raw",
                    "--no-abbrev",
                    "-z",
                    "--find-renames=50%",
                    "--no-ext-diff",
                    "--no-textconv",
                ]);
                if let Some(before) = before {
                    command.arg(before.to_string());
                }
                command.arg(after.to_string()).arg("--");
                let output = read_command(
                    &mut command,
                    CommandLimits {
                        stderr_bytes: 4096,
                        timeout: Duration::from_secs(30),
                    },
                    &mut check,
                )?;
                ensure!(
                    output.status.success(),
                    "stash comparison failed: {}",
                    String::from_utf8_lossy(&output.stderr)
                );
                let mut path = parse(&output.stdout)?
                    .into_iter()
                    .map(|change| ObservedPath {
                        change,
                        analysis: Default::default(),
                        worktree: WorktreeStamp::Unobserved,
                        origin: None,
                        worktree_count: None,
                    })
                    .collect::<Vec<_>>();
                crate::snapshot::collect_line_stats(
                    &local,
                    &worker.identity,
                    &mut path,
                    Some(&analysis),
                    Some(&worker.line_stats),
                    false,
                    &mut check,
                )?;
                for observed in &mut path {
                    for prepared in observed.analysis.iter_mut().flatten() {
                        prepared.generation = Some(generation);
                    }
                }
                Ok(ComparisonObservation {
                    renames: BTreeMap::new(),
                    index_stamp: None,
                    checkout: None,
                    commit: after,
                    worktree: false,
                    path,
                })
            },
        )
        .await?
        .value)
}

pub async fn observe(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    request: ComparisonRequest,
) -> Result<RepositoryRead<ComparisonObservation>> {
    ensure!(
        !request.reference.is_empty() && !request.reference.chars().any(char::is_control),
        "invalid comparison reference"
    );
    ensure!(
        request.head.as_ref().is_none_or(|head| !request.worktree
            && !head.is_empty()
            && !head.chars().any(char::is_control)),
        "invalid comparison head"
    );
    let path = request.path.as_ref().map(resolve_argument).transpose()?;
    let retained = request.reference.capacity()
        + request.head.as_ref().map_or(0, String::capacity)
        + request
            .path
            .as_ref()
            .map_or(0, RepositoryPath::retained_bytes);
    let worker = Arc::clone(&repository);
    let generation = repository.generation();
    let analysis = Arc::clone(&store.analysis);
    let skip_line_stats = store
        .diagnostic_skip_line_stats
        .load(std::sync::atomic::Ordering::Relaxed);
    store
        .read(repository, retained, move |mut local, cancellation| {
            let started = Instant::now();
            let mut check = || {
                cancellation.check()?;
                ensure!(
                    started.elapsed() < Duration::from_secs(30),
                    "comparison enumeration exceeded 30 seconds"
                );
                Ok(())
            };
            let root_path = local.workdir().context("comparison requires worktree")?.to_owned();
            let root = root_path.as_path();
            let checkout = request
                .worktree
                .then(|| checkout_identity(&local))
                .transpose()?;
            let index = request
                .worktree
                .then(|| read_index_stamp(&worker.identity.index, &mut check))
                .transpose()?;
            check()?;
            let spec = format!("{}^{{commit}}", request.reference);
            let commit = local
                .rev_parse_single(spec.as_str())
                .context("comparison reference unavailable")?
                .detach();
            let head = request
                .head
                .as_ref()
                .map(|head| {
                    local
                        .rev_parse_single(format!("{head}^{{commit}}").as_str())
                        .map(|resolved| resolved.detach())
                        .context("comparison head unavailable")
                })
                .transpose()?;
            let baseline = if let Some(head) = head {
                local
                    .merge_base(commit, head)
                    .context("comparison branches have no merge base")?
                    .detach()
            } else {
                commit
            };
            check()?;
            if let Some(head) = head {
                ensure_mergeable(root, commit, head, &mut check)?;
            }
            let mut command = Command::new("git");
            command
                .args(["-c", "core.fsmonitor=false", "-c", "diff.autoRefreshIndex=false"])
                .args([
                    "--no-pager",
                    "--no-optional-locks",
                    "--literal-pathspecs",
                    "-C",
                ])
                .arg(root);
            if request.worktree {
                command.args([
                    "diff",
                    "--ita-invisible-in-index",
                    "--diff-filter=ACDMRT",
                    "--ignore-submodules=none",
                ]);
            } else {
                command.args([
                    "diff-tree",
                    "--root",
                    "--no-commit-id",
                    "--first-parent",
                    "-m",
                    "-r",
                ]);
            }
            command
                .args([
                    "--raw",
                    "--no-abbrev",
                    "-z",
                    "--find-renames=50%",
                    "--no-ext-diff",
                    "--no-textconv",
                ])
                .arg(baseline.to_string());
            if let Some(head) = head {
                command.arg(head.to_string());
            }
            command.arg("--");
            if !request.worktree
                && let Some(path) = path
            {
                command.arg(path);
            }
            let output = read_command(
                &mut command,
                CommandLimits {
                    stderr_bytes: 4096,
                    timeout: Duration::from_secs(30),
                },
                &mut check,
            )?;
            ensure!(
                output.status.success(),
                "comparison enumeration failed: {}",
                String::from_utf8_lossy(&output.stderr)
            );
            let records = parse(&output.stdout)?;
            let mut path = Vec::with_capacity(records.len());
            let mut renames = BTreeMap::new();
            for mut change in records {
                check()?;
                if request.worktree
                    && let PathState::Tracked {
                        relocation: Some(relocation),
                        ..
                    } = &change.state
                    && relocation.kind == ChangeKind::Renamed
                    && let (Ok(old), Ok(new)) = (
                        std::str::from_utf8(relocation.origin.raw()),
                        std::str::from_utf8(change.path.raw()),
                    )
                {
                    renames.insert(old.to_owned(), new.to_owned());
                }
                // Filter after rename detection so a single-file review retains both endpoints.
                if request.worktree
                    && request.path.as_ref().is_some_and(|path| {
                        path != &change.path
                            && !matches!(&change.state, PathState::Tracked {
                                relocation: Some(relocation), ..
                            } if path == &relocation.origin)
                    })
                {
                    continue;
                }
                let stamp = if request.worktree {
                    let stamp = crate::snapshot::read_worktree_stamp(root, &change.path)?;
                    if let PathState::Tracked { index: endpoint, .. } = &mut change.state
                        && endpoint.mode != 0 && endpoint.object.is_null()
                        && let Some(object) = crate::content::comparison_worktree_object(
                            &mut local, &worker.identity, &change.path, &stamp, &mut check,
                        )?
                    {
                        endpoint.object = object;
                    }
                    ensure!(stamp == crate::snapshot::read_worktree_stamp(root, &change.path)?, "working file changed during comparison");
                    if matches!(&change.state, PathState::Tracked { head, index, relocation: None } if head == index) {
                        continue;
                    }
                    stamp
                } else { WorktreeStamp::Unobserved };
                path.push(ObservedPath {
                    analysis: Default::default(),
                    change,
                    worktree: stamp,
                    origin: None,
                    worktree_count: None,
                });
            }
            // Branch reviews request header counts by page. Embedded commit
            // comparisons publish their counts with the initial headings.
            if !request.worktree && head.is_none() {
                crate::snapshot::collect_line_stats(
                    &local,
                    &worker.identity,
                    &mut path,
                    Some(&analysis),
                    Some(&worker.line_stats),
                    skip_line_stats,
                    &mut check,
                )?;
            }
            for observed in &mut path {
                for prepared in observed.analysis.iter_mut().flatten() {
                    prepared.generation = Some(generation);
                }
            }
            if let Some(index) = &index {
                ensure!(
                    *index == read_index_stamp(&worker.identity.index, &mut check)?,
                    "index changed during comparison enumeration"
                );
            }
            if let Some(head) = &checkout {
                ensure!(
                    *head == checkout_identity(&local)?,
                    "checkout changed during comparison enumeration"
                );
            }
            Ok(ComparisonObservation {
                renames,
                index_stamp: index,
                checkout,
                commit,
                worktree: request.worktree,
                path,
            })
        })
        .await
}

/// Read the title for a proposed PR after checking the immutable comparison.
pub async fn pull_request_title(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    base: String,
    head: String,
) -> Result<String> {
    let read = store
        .read(
            repository,
            base.len() + head.len(),
            move |local, cancellation| {
                let base = super::pinned::find_commit(&local, &base)?;
                let head = super::pinned::find_commit(&local, &head)?;
                let ancestor = local
                    .merge_base(base.id, head.id)
                    .context("PR branches have no merge base")?
                    .detach();
                let root = local
                    .workdir()
                    .context("PR preparation requires a worktree")?;
                let mut check = || cancellation.check();
                ensure_mergeable(root, base.id, head.id, &mut check)?;
                ensure!(
                    local.find_commit(ancestor)?.tree_id()? != head.tree_id()?,
                    "No changes between the selected base and head"
                );

                let mut read_history = |arguments: &[&str]| -> Result<String> {
                    let output = read_command(
                        Command::new("git").current_dir(root).args(arguments),
                        CommandLimits {
                            stderr_bytes: 4096,
                            timeout: Duration::from_secs(30),
                        },
                        &mut check,
                    )?;
                    ensure!(
                        output.status.success(),
                        "Could not read PR commits: {}",
                        String::from_utf8_lossy(&output.stderr)
                    );
                    String::from_utf8(output.stdout).context("Decode PR commit output as UTF-8")
                };
                let range = format!("{}..{}", base.id, head.id);
                let ids = read_history(&["rev-list", "--reverse", &range])?;
                let first = ids
                    .lines()
                    .next()
                    .context("No commits found on the PR branch")?;
                let message = read_history(&[
                    "show",
                    "-s",
                    "--no-show-signature",
                    "--no-notes",
                    "--encoding=UTF-8",
                    "--format=%B",
                    first,
                ])?;
                Ok(message.lines().next().unwrap_or_default().to_owned())
            },
        )
        .await?;
    Ok(read.value)
}

fn ensure_mergeable(
    root: &std::path::Path,
    base: gix::ObjectId,
    head: gix::ObjectId,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let output = read_command(
        Command::new("git")
            .args(["-c", "core.fsmonitor=false"])
            .args(["--no-pager", "--no-optional-locks", "-C"])
            .arg(root)
            .args(["merge-tree", "--write-tree", "--quiet"])
            .arg(base.to_string())
            .arg(head.to_string()),
        CommandLimits {
            stderr_bytes: 4096,
            timeout: Duration::from_secs(30),
        },
        check,
    )?;
    match output.status.code() {
        Some(0) => Ok(()),
        Some(1) => Err(MergeConflict.into()),
        _ => crate::error::bail!(
            "merge conflict check failed: {}",
            String::from_utf8_lossy(&output.stderr)
        ),
    }
}

/// Decode raw tree or cached-index comparison records with captured endpoints.
pub(super) fn parse(bytes: &[u8]) -> Result<Vec<PathRecord>> {
    if bytes.is_empty() {
        return Ok(Vec::new());
    }
    ensure!(
        bytes.last() == Some(&0),
        "comparison metadata is not NUL terminated"
    );
    let mut segment = bytes[..bytes.len() - 1].split(|byte| *byte == 0);
    let mut records = Vec::new();
    let mut seen = HashSet::new();
    while let Some(header) = segment.next() {
        let field: Vec<_> = header.split(|byte| *byte == b' ').collect();
        ensure!(
            field.len() == 5 && field[0].first() == Some(&b':'),
            "invalid raw comparison header"
        );
        let mode = |bytes: &[u8]| -> Result<u32> {
            Ok(u32::from_str_radix(std::str::from_utf8(bytes)?, 8)?)
        };
        let old = ObjectState {
            mode: mode(&field[0][1..])?,
            object: gix::ObjectId::from_hex(field[2])?,
        };
        let new = ObjectState {
            mode: mode(field[1])?,
            object: gix::ObjectId::from_hex(field[3])?,
        };
        let kind = match field[4].first() {
            Some(b'A') => ChangeKind::Added,
            Some(b'D') => ChangeKind::Deleted,
            Some(b'M') => ChangeKind::Modified,
            Some(b'T') => ChangeKind::TypeChanged,
            Some(b'R') => ChangeKind::Renamed,
            Some(b'C') => ChangeKind::Copied,
            Some(b'U') => ChangeKind::Unmerged,
            _ => crate::error::bail!("unsupported raw comparison status"),
        };
        let first =
            RepositoryPath::new(segment.next().context("comparison path missing")?.to_vec())?;
        let (path, relocation) = if matches!(kind, ChangeKind::Renamed | ChangeKind::Copied) {
            let similarity = std::str::from_utf8(&field[4][1..])?.parse::<u8>()?;
            ensure!(similarity <= 100, "invalid relocation similarity");
            (
                RepositoryPath::new(
                    segment
                        .next()
                        .context("comparison destination missing")?
                        .to_vec(),
                )?,
                Some(Relocation {
                    kind,
                    origin: first,
                    similarity,
                }),
            )
        } else {
            (first, None)
        };
        ensure!(seen.insert(path.clone()), "duplicate comparison path");
        records.push(PathRecord {
            path,
            staged: kind,
            unstaged: ChangeKind::Unchanged,
            worktree_mode: None,
            submodule: None,
            state: PathState::Tracked {
                head: old,
                index: new,
                relocation,
            },
            staged_stats: LineStats::Unknown,
            unstaged_stats: LineStats::Unknown,
            content: ContentClassification::Unknown,
        });
    }
    Ok(records)
}
