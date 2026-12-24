use std::{
    collections::{BTreeMap, HashMap, HashSet},
    fs::OpenOptions,
    io::Read,
    time::Instant,
};

use crate::error::{Context, Result, ensure};
use forge_syntax::source::{Representation, SourceIdentity};

use crate::{
    RepositoryPath,
    command::{CommandLimits, read_command},
    content::{
        ContentRequest, ContentResult, ContentSource, IndexStage, WorktreeConversion, acquire,
    },
    repository::RepositoryState,
    resolve_argument,
    snapshot::{
        HeadState, IndexStamp, WorktreeStamp, metadata_stamp, read_head, read_index_stamp,
        read_worktree_stamp,
    },
    validate_path,
};

use super::{GitWriteAction, PatchDirection, git_command};

#[derive(Debug, Eq, PartialEq)]
struct PathPrecondition {
    index: Vec<u8>,
    head_tracked: bool,
    worktree_policy: WorktreePolicy,
    worktree: Option<(WorktreeStamp, Option<gix::ObjectId>)>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum WorktreePolicy {
    Current,
    IndexOnly,
    Metadata,
    Content,
}

impl WorktreePolicy {
    fn capture(
        self,
        repository: &RepositoryState,
        path: &RepositoryPath,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Option<(WorktreeStamp, Option<gix::ObjectId>)>> {
        check()?;
        match self {
            Self::Current | Self::IndexOnly => Ok(None),
            Self::Metadata => {
                let root = repository
                    .identity
                    .worktree_root
                    .as_ref()
                    .context("missing worktree root")?;
                Ok(Some((read_worktree_stamp(root, path)?, None)))
            }
            Self::Content => fingerprint(repository, path, check).map(Some),
        }
    }
}

#[derive(Debug, Eq, PartialEq)]
pub(super) struct WritePrecondition {
    head: HeadState,
    index: Option<IndexStamp>,
    path: HashMap<RepositoryPath, PathPrecondition>,
    publish_upstream: Option<Vec<u8>>,
}

impl WritePrecondition {
    pub(super) fn validate_snapshots(
        &self,
        head: &HeadState,
        source_snapshots: &[crate::snapshot::PathSnapshot],
    ) -> Result<()> {
        ensure!(
            self.head == *head,
            "HEAD changed since the displayed observation; refresh Forge"
        );
        for source in source_snapshots {
            let target = self
                .path
                .get(&source.change.path)
                .context("source snapshot was not prepared")?;
            if target.worktree_policy == WorktreePolicy::Current {
                continue;
            }
            let mut expected_index = Vec::new();
            match &source.change.state {
                crate::snapshot::PathState::Tracked { head, index, .. } => {
                    if head.mode == 0
                        && index.mode == 0
                        && source.change.staged == crate::snapshot::ChangeKind::Unchanged
                        && source.change.unstaged == crate::snapshot::ChangeKind::Added
                    {
                        let placeholder = crate::snapshot::ObjectState {
                            mode: source
                                .change
                                .worktree_mode
                                .context("intent-to-add file mode missing")?,
                            object: gix::objs::compute_hash(
                                index.object.kind(),
                                gix::objs::Kind::Blob,
                                &[],
                            )?,
                        };
                        append_index(&mut expected_index, &source.change.path, &placeholder, 0);
                    } else {
                        append_index(&mut expected_index, &source.change.path, index, 0);
                    }
                }
                crate::snapshot::PathState::Conflict { base, ours, theirs } => {
                    for (stage, object) in [(1, base), (2, ours), (3, theirs)] {
                        append_index(&mut expected_index, &source.change.path, object, stage);
                    }
                }
                _ => {}
            }
            ensure!(
                target.index == expected_index,
                "selected index changed since the displayed observation; refresh Forge"
            );
            if let Some((stamp, _)) = &target.worktree
                && source.worktree != WorktreeStamp::Unchecked
            {
                ensure!(
                    stamp == &source.worktree,
                    "selected source changed since the displayed observation; refresh Forge"
                );
            }
            if let crate::snapshot::PathState::Tracked {
                relocation: Some(relocation),
                ..
            } = &source.change.state
                && relocation.kind == crate::snapshot::ChangeKind::Renamed
                && let Some(origin) = self.path.get(&relocation.origin)
            {
                if source.change.staged == crate::snapshot::ChangeKind::Renamed {
                    ensure!(
                        origin.index.is_empty(),
                        "rename index changed since the displayed observation; refresh Forge"
                    );
                }
                if let Some((stamp, _)) = &origin.worktree
                    && source.origin != Some(WorktreeStamp::Unchecked)
                {
                    ensure!(
                        Some(stamp) == source.origin.as_ref(),
                        "rename source changed since the displayed observation; refresh Forge"
                    );
                }
            }
        }
        Ok(())
    }

    pub(super) fn capture(
        local: &mut gix::Repository,
        repository: &RepositoryState,
        action: &GitWriteAction,
        check: &mut dyn FnMut() -> Result<()>,
        timing: &mut BTreeMap<&'static str, u128>,
    ) -> Result<Self> {
        check()?;
        if let GitWriteAction::UpdateRepositoryConfig { expected, .. } = action {
            super::config::validate(repository, expected, check)?;
        }
        let started = Instant::now();
        let head = read_head(local)?;
        timing.insert("head", started.elapsed().as_micros());
        let started = Instant::now();
        let publish_upstream = if let GitWriteAction::PublishBranch {
            name,
            expected_head,
        } = action
        {
            ensure!(
                matches!(&head, HeadState::Attached { reference, .. } if reference.as_slice() == format!("refs/heads/{name}").as_bytes()),
                "publish branch is no longer the current branch"
            );
            if let Some(expected) = expected_head {
                ensure!(
                    matches!(&head, HeadState::Attached { target, .. } if target.to_string().eq_ignore_ascii_case(expected)),
                    "publish HEAD changed after generation capture"
                );
            }
            let output = read_command(
                git_command(repository)?.args([
                    "rev-parse",
                    "--abbrev-ref",
                    "--symbolic-full-name",
                    "@{upstream}",
                ]),
                CommandLimits {
                    stderr_bytes: 65536,
                    timeout: std::time::Duration::from_secs(10),
                },
                &mut *check,
            )?;
            output.status.success().then_some(output.stdout)
        } else {
            None
        };
        timing.insert("upstream", started.elapsed().as_micros());
        let started = Instant::now();
        let index = if action.paths().is_empty() {
            Some(read_index_stamp(&repository.identity.index, check)?)
        } else {
            None
        };
        timing.insert("index", started.elapsed().as_micros());
        let started = Instant::now();
        let selected = action.paths();
        let mut path = HashMap::with_capacity(selected.len());
        let actions = match action {
            GitWriteAction::Batch { action } => action.as_slice(),
            action => std::slice::from_ref(action),
        };
        validate_ancestors(local, repository, actions, check)?;
        let policy: HashMap<_, _> = actions
            .iter()
            .flat_map(|action| {
                let policy = match action {
                    GitWriteAction::Stage { .. } | GitWriteAction::StageAll { .. } => {
                        WorktreePolicy::Current
                    }
                    GitWriteAction::Unstage { .. }
                    | GitWriteAction::UnstageAll { .. }
                    | GitWriteAction::Patch {
                        direction: PatchDirection::Unstage,
                        ..
                    } => WorktreePolicy::IndexOnly,
                    GitWriteAction::Patch {
                        direction: PatchDirection::Stage | PatchDirection::Index { .. },
                        ..
                    } => WorktreePolicy::Metadata,
                    _ => WorktreePolicy::Content,
                };
                action.paths().into_iter().map(move |path| (path, policy))
            })
            .collect();
        let inspected: Vec<_> = selected
            .iter()
            .filter(|path| policy[*path] != WorktreePolicy::Current)
            .cloned()
            .collect();
        timing.insert("target_setup", started.elapsed().as_micros());
        let started = Instant::now();
        let mut selected_index = bulk_index(repository, &selected, check)?;
        timing.insert("selected_index", started.elapsed().as_micros());
        let started = Instant::now();
        let selected_head = bulk_head(repository, &inspected, &head, check)?;
        timing.insert("selected_head", started.elapsed().as_micros());
        let started = Instant::now();
        for target in &selected {
            let worktree_policy = policy[target];
            let index = if worktree_policy == WorktreePolicy::Current {
                Vec::new()
            } else {
                selected_index.remove(target).unwrap_or_default()
            };
            let worktree = worktree_policy.capture(repository, target, check)?;
            path.insert(
                target.clone(),
                PathPrecondition {
                    head_tracked: selected_head.contains(target),
                    worktree_policy,
                    index,
                    worktree,
                },
            );
        }
        timing.insert("selected_paths", started.elapsed().as_micros());
        let started = Instant::now();
        validate_patch(local, repository, action, check)?;
        timing.insert("patch_validation", started.elapsed().as_micros());
        let started = Instant::now();
        ensure!(
            head == read_head(local)?,
            "HEAD changed while preparing write"
        );
        timing.insert("head_recheck", started.elapsed().as_micros());
        let started = Instant::now();
        if let Some(index) = &index {
            ensure!(
                *index == read_index_stamp(&repository.identity.index, check)?,
                "index changed while preparing write"
            );
        }
        timing.insert("index_recheck", started.elapsed().as_micros());
        let started = Instant::now();
        let mut current_index = bulk_index(repository, &inspected, check)?;
        for selected in &selected {
            let target = &path[selected];
            ensure!(
                target.worktree_policy == WorktreePolicy::Current
                    || target.index == current_index.remove(selected).unwrap_or_default(),
                "target index changed while preparing write"
            );
            if let Some((stamp, _)) = &target.worktree {
                ensure!(
                    *stamp
                        == read_worktree_stamp(
                            repository
                                .identity
                                .worktree_root
                                .as_ref()
                                .context("missing worktree")?,
                            selected
                        )?,
                    "target changed while preparing write"
                );
            }
        }
        if let GitWriteAction::UpdateRepositoryConfig { expected, .. } = action {
            super::config::validate(repository, expected, check)?;
        }
        timing.insert("target_recheck", started.elapsed().as_micros());
        Ok(Self {
            head,
            index,
            path,
            publish_upstream,
        })
    }

    pub(super) fn validate(
        &self,
        local: &mut gix::Repository,
        repository: &RepositoryState,
        action: &GitWriteAction,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        let current = Self::capture(local, repository, action, check, &mut BTreeMap::new())?;
        ensure!(
            *self == current,
            "captured HEAD, index entry, mode, or source bytes changed"
        );
        Ok(())
    }

    pub(super) fn has_publish_upstream(&self) -> bool {
        self.publish_upstream.is_some()
    }

    pub(super) fn unborn(&self) -> bool {
        matches!(self.head, HeadState::Unborn { .. })
    }

    pub(super) fn validate_target(
        &self,
        repository: &RepositoryState,
        path: &RepositoryPath,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        check()?;
        let target = self.path.get(path).context("target was not captured")?;
        ensure!(
            self.head == read_head(&repository.local_repository()?)?,
            "HEAD changed before target execution"
        );
        ensure!(
            target.worktree_policy == WorktreePolicy::Current
                || target.index == index_entries(repository, path, check)?,
            "target index changed before execution"
        );
        if let Some(expected) = &target.worktree {
            ensure!(
                Some(expected)
                    == target
                        .worktree_policy
                        .capture(repository, path, check)?
                        .as_ref(),
                "target source changed before execution"
            );
        }
        Ok(())
    }

    pub(super) fn validate_targets(
        &self,
        repository: &RepositoryState,
        path: &[RepositoryPath],
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        check()?;
        ensure!(
            self.head == read_head(&repository.local_repository()?)?,
            "HEAD changed before chunk execution"
        );
        // Discard removes an untracked replacement before restoring its
        // tracked descendants. Revalidate the complete selection first.
        let mut selection = std::borrow::Cow::Borrowed(path);
        let replacements: HashSet<_> = path
            .iter()
            .filter(|target| {
                self.path
                    .get(*target)
                    .is_some_and(|p| p.worktree_policy == WorktreePolicy::Content)
                    && !self.tracked(target)
            })
            .map(RepositoryPath::raw)
            .collect();
        if !replacements.is_empty() {
            selection.to_mut().extend(
                self.path
                    .keys()
                    .filter(|target| {
                        ancestors(target.raw()).any(|parent| replacements.contains(parent))
                    })
                    .cloned(),
            );
        }
        let path = selection.as_ref();
        let inspected: Vec<_> = path
            .iter()
            .filter(|path| {
                self.path
                    .get(*path)
                    .is_some_and(|captured| captured.worktree_policy != WorktreePolicy::Current)
            })
            .cloned()
            .collect();
        let mut index = bulk_index(repository, &inspected, check)?;
        for path in path {
            let captured = self
                .path
                .get(path)
                .context("chunk target was not captured")?;
            ensure!(
                captured.worktree_policy == WorktreePolicy::Current
                    || captured.index == index.remove(path).unwrap_or_default(),
                "chunk target index changed before execution"
            );
            if let Some(expected) = &captured.worktree {
                ensure!(
                    Some(expected)
                        == captured
                            .worktree_policy
                            .capture(repository, path, check)?
                            .as_ref(),
                    "chunk target source changed before execution"
                );
            }
        }
        Ok(())
    }

    pub(super) fn tracked(&self, path: &RepositoryPath) -> bool {
        self.path
            .get(path)
            .is_some_and(|target| !target.index.is_empty() || target.head_tracked)
    }

    pub(super) fn patch_presence(
        &self,
        path: &RepositoryPath,
        direction: PatchDirection,
    ) -> (bool, bool) {
        if let PatchDirection::Index {
            before_exists,
            after_exists,
        } = direction
        {
            return (before_exists, after_exists);
        }
        let target = self.path.get(path).expect("captured patch target");
        if matches!(
            direction,
            PatchDirection::Unstage | PatchDirection::DiscardStaged
        ) {
            (target.head_tracked, !target.index.is_empty())
        } else {
            (
                !target.index.is_empty(),
                !matches!(target.worktree, Some((WorktreeStamp::Missing, _))),
            )
        }
    }
}

fn append_index(
    output: &mut Vec<u8>,
    path: &RepositoryPath,
    object: &crate::snapshot::ObjectState,
    stage: u8,
) {
    if object.mode == 0 || object.object.is_null() {
        return;
    }
    output.extend_from_slice(format!("{:06o} {} {stage}\t", object.mode, object.object).as_bytes());
    output.extend_from_slice(path.raw());
    output.push(0);
}

fn ancestors(path: &[u8]) -> impl Iterator<Item = &[u8]> {
    path.iter()
        .enumerate()
        .filter_map(|(i, byte)| (*byte == b'/').then_some(&path[..i]))
}

// Reset and restore can silently remove an ancestor of a selected child.
// A different operation in the same batch cannot authorize that removal.
fn validate_ancestors(
    local: &gix::Repository,
    repository: &RepositoryState,
    actions: &[GitWriteAction],
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    for operation in actions {
        let (path, discard) = match operation {
            GitWriteAction::Stage { path } | GitWriteAction::StageAll { path } => (path, false),
            GitWriteAction::Unstage { path } | GitWriteAction::UnstageAll { path } => (path, false),
            GitWriteAction::Discard { path, .. } => (path, true),
            _ => continue,
        };
        let index = local.index_or_empty()?;
        let targets: HashSet<_> = path.iter().map(RepositoryPath::raw).collect();
        let mut checked = HashSet::new();
        for target in path {
            check()?;
            for parent in ancestors(target.raw()) {
                if targets.contains(parent) || !checked.insert(parent) {
                    continue;
                }
                ensure!(
                    index.entry_range(parent.into()).is_none(),
                    "write selection omits an indexed ancestor"
                );
                if discard {
                    let root = repository
                        .identity
                        .worktree_root
                        .as_ref()
                        .context("missing worktree root")?;
                    let ancestor = RepositoryPath::new(parent.to_vec())?;
                    ensure!(
                        matches!(
                            read_worktree_stamp(root, &ancestor)?,
                            WorktreeStamp::Missing | WorktreeStamp::Directory(_)
                        ),
                        "discard selection omits a replacement ancestor"
                    );
                }
            }
        }
    }
    Ok(())
}

/// Returns the selected paths that still have content or an index entry for `git add` to match.
/// Whole-file staging captures no precondition, so another writer may stage a deletion between
/// source capture and the Git write. A path absent from both the worktree and the index already has its
/// deletion staged, and Git rejects it as an unmatched pathspec rather than treating it as a no-op.
pub(super) fn stageable_paths(
    repository: &RepositoryState,
    path: &[RepositoryPath],
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<RepositoryPath>> {
    let root = repository
        .identity
        .worktree_root
        .as_ref()
        .context("missing worktree root")?;
    let selected: HashSet<_> = path.iter().map(RepositoryPath::raw).collect();
    let mut missing = Vec::new();
    let mut stageable = Vec::with_capacity(path.len());
    for target in path {
        check()?;
        // Git refuses pathspecs beyond a symlink. The validated ancestor
        // already stages removal of its complete indexed subtree.
        if ancestors(target.raw()).any(|prefix| selected.contains(prefix)) {
            continue;
        }
        stageable.push(target);
        if read_worktree_stamp(root, target)? == WorktreeStamp::Missing {
            missing.push(target.clone());
        }
    }
    let indexed = bulk_index(repository, &missing, check)?;
    let missing: HashSet<_> = missing.into_iter().collect();
    Ok(stageable
        .into_iter()
        .filter(|target| !missing.contains(target) || indexed.contains_key(*target))
        .cloned()
        .collect())
}

/// Restrict small read-only Git queries at the source. Bulk callers filter the same records locally.
fn select_read_paths(command: &mut std::process::Command, paths: &[RepositoryPath]) -> Result<()> {
    if crate::reader::prefer_literal_paths(paths) {
        command.arg("--");
        for path in paths {
            command.arg(resolve_argument(path)?);
        }
    }
    Ok(())
}

// A literal pathspec also selects descendants. Only collapse a subtree when
// every affected entry is selected and the worktree now has a leaf there.
fn validate_subtree(
    repository: &RepositoryState,
    selected: &HashSet<&[u8]>,
    entry: &[u8],
    verified: &mut HashSet<RepositoryPath>,
) -> Result<()> {
    for prefix in ancestors(entry).filter(|prefix| selected.contains(prefix)) {
        ensure!(
            selected.contains(entry),
            "write selection omits a directory descendant"
        );
        let parent = RepositoryPath::new(prefix.to_vec())?;
        if !verified.contains(&parent) {
            let root = repository
                .identity
                .worktree_root
                .as_ref()
                .context("missing worktree root")?;
            ensure!(
                matches!(
                    read_worktree_stamp(root, &parent)?,
                    WorktreeStamp::File(_) | WorktreeStamp::Symlink { .. }
                ),
                "write target denotes a directory rather than one path"
            );
            verified.insert(parent);
        }
    }
    Ok(())
}

fn bulk_index(
    repository: &RepositoryState,
    path: &[RepositoryPath],
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<HashMap<RepositoryPath, Vec<u8>>> {
    if path.is_empty() {
        return Ok(HashMap::new());
    }
    let selected: HashSet<&[u8]> = path.iter().map(RepositoryPath::raw).collect();
    let mut command = git_command(repository)?;
    command.args(["ls-files", "--stage", "-z"]);
    select_read_paths(&mut command, path)?;
    let output = read_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 4096,
            timeout: std::time::Duration::from_secs(30),
        },
        &mut *check,
    )?;
    ensure!(
        output.status.success(),
        "cannot inspect selected index: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let mut verified = HashSet::new();
    let mut captured: HashMap<RepositoryPath, Vec<u8>> = HashMap::new();
    for record in output
        .stdout
        .split(|byte| *byte == 0)
        .filter(|record| !record.is_empty())
    {
        check()?;
        let offset = record
            .iter()
            .position(|byte| *byte == b'\t')
            .context("invalid index record")?
            + 1;
        let indexed = &record[offset..];
        validate_subtree(repository, &selected, indexed, &mut verified)?;
        if selected.contains(indexed) {
            let entry = captured
                .entry(RepositoryPath::new(indexed.to_vec())?)
                .or_default();
            entry.extend_from_slice(record);
            entry.push(0);
        }
    }
    Ok(captured)
}

fn bulk_head(
    repository: &RepositoryState,
    path: &[RepositoryPath],
    head: &HeadState,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<HashSet<RepositoryPath>> {
    if path.is_empty() || matches!(head, HeadState::Unborn { .. }) {
        return Ok(HashSet::new());
    }
    let selected: HashSet<&[u8]> = path.iter().map(RepositoryPath::raw).collect();
    let mut command = git_command(repository)?;
    command.args(["ls-tree", "-r", "-z", "HEAD"]);
    select_read_paths(&mut command, path)?;
    let output = read_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 4096,
            timeout: std::time::Duration::from_secs(30),
        },
        &mut *check,
    )?;
    ensure!(
        output.status.success(),
        "cannot inspect selected HEAD: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let mut captured = HashSet::new();
    for record in output
        .stdout
        .split(|byte| *byte == 0)
        .filter(|record| !record.is_empty())
    {
        check()?;
        let offset = record
            .iter()
            .position(|byte| *byte == b'\t')
            .context("invalid HEAD tree record")?
            + 1;
        let entry = &record[offset..];
        if selected.contains(entry) {
            captured.insert(RepositoryPath::new(entry.to_vec())?);
        } else {
            ensure!(
                !ancestors(entry).any(|parent| selected.contains(parent)),
                "write selection omits a HEAD descendant"
            );
        }
    }
    Ok(captured)
}

fn head_contains(
    repository: &RepositoryState,
    path: &RepositoryPath,
    head: &HeadState,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<bool> {
    if matches!(head, HeadState::Unborn { .. }) {
        return Ok(false);
    }
    let mut command = git_command(repository)?;
    command
        .args(["ls-tree", "-z", "HEAD", "--"])
        .arg(resolve_argument(path)?);
    let output = read_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 4096,
            timeout: std::time::Duration::from_secs(30),
        },
        check,
    )?;
    ensure!(
        output.status.success(),
        "cannot inspect target HEAD: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(!output.stdout.is_empty())
}

fn index_entries(
    repository: &RepositoryState,
    path: &RepositoryPath,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    let mut command = git_command(repository)?;
    command
        .args(["ls-files", "--stage", "-z", "--"])
        .arg(resolve_argument(path)?);
    let output = read_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 4096,
            timeout: std::time::Duration::from_secs(30),
        },
        check,
    )?;
    ensure!(
        output.status.success(),
        "cannot inspect target index: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    for record in output
        .stdout
        .split(|byte| *byte == 0)
        .filter(|record| !record.is_empty())
    {
        let (_, indexed) = record.split_at(
            record
                .iter()
                .position(|byte| *byte == b'\t')
                .context("invalid index entry")?
                + 1,
        );
        ensure!(
            indexed == path.raw(),
            "write target denotes a directory rather than one path"
        );
    }
    Ok(output.stdout)
}

/// Capture the same path identity and contents for write preconditions and deletion consent.
pub(crate) fn fingerprint(
    repository: &RepositoryState,
    path: &RepositoryPath,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<(WorktreeStamp, Option<gix::ObjectId>)> {
    let root = repository
        .identity
        .worktree_root
        .as_ref()
        .context("missing worktree root")?;
    let stamp = read_worktree_stamp(root, path)?;
    let digest = match &stamp {
        WorktreeStamp::Missing | WorktreeStamp::Symlink { .. } => None,
        WorktreeStamp::File(metadata) => {
            let mut options = OpenOptions::new();
            options.read(true);
            #[cfg(unix)]
            {
                use std::os::unix::fs::OpenOptionsExt;
                options.custom_flags(libc::O_NOFOLLOW);
            }
            #[cfg(windows)]
            {
                use std::os::windows::fs::OpenOptionsExt;
                options.custom_flags(0x0020_0000);
            }
            let mut file = options
                .open(validate_path(root, path)?)
                .context("open exact mutation source")?;
            let opened = file.metadata()?;
            ensure!(
                opened.is_file() && !opened.is_symlink() && *metadata == metadata_stamp(&opened)?,
                "source changed before capture"
            );
            let mut hasher = gix::hash::hasher(gix::hash::Kind::Sha256);
            let mut scratch = [0; 8192];
            let mut length = 0;
            loop {
                check()?;
                let count = file.read(&mut scratch)?;
                if count == 0 {
                    break;
                }
                length += count as u64;
                ensure!(length <= metadata.length, "source grew while captured");
                hasher.update(&scratch[..count]);
            }
            ensure!(
                length == metadata.length && *metadata == metadata_stamp(&file.metadata()?)?,
                "source changed while captured"
            );
            Some(hasher.try_finalize()?)
        }
        _ => crate::error::bail!("mutation requires a file, symlink, or missing path"),
    };
    ensure!(
        stamp == read_worktree_stamp(root, path)?,
        "source path changed while captured"
    );
    Ok((stamp, digest))
}

fn validate_patch(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    action: &GitWriteAction,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    if let GitWriteAction::Batch { action } = action {
        for action in action {
            validate_patch(local, repository, action, check)?;
        }
        return Ok(());
    }
    if let GitWriteAction::DiscardCombined { staged, unstaged } = action {
        validate_patch_target(
            local,
            repository,
            PatchDirection::DiscardStaged,
            staged,
            check,
        )?;
        return validate_patch_target(local, repository, PatchDirection::Discard, unstaged, check);
    }
    let GitWriteAction::Patch { direction, target } = action else {
        return Ok(());
    };
    validate_patch_target(local, repository, *direction, target, check)
}

fn validate_patch_target(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    direction: PatchDirection,
    target: &super::PatchTarget,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let index_expected = if matches!(
        direction,
        PatchDirection::Unstage | PatchDirection::DiscardStaged
    ) {
        target.analysis.source().new_side().identity()
    } else {
        target.analysis.source().old().identity()
    };
    validate_content(
        local,
        repository,
        ContentSource::IndexStage {
            path: target.path.clone(),
            stage: IndexStage::Normal,
        },
        index_expected,
        check,
    )?;
    if matches!(direction, PatchDirection::Index { .. }) {
        return Ok(());
    }
    if matches!(
        direction,
        PatchDirection::Unstage | PatchDirection::DiscardStaged
    ) {
        let head = read_head(local)?;
        if !head_contains(repository, &target.path, &head, check)? {
            ensure!(
                target.analysis.source().old().identity()
                    == SourceIdentity::from_bytes(b"", Representation::GitCanonical),
                "patch HEAD source is missing"
            );
        } else {
            let mut command = git_command(repository)?;
            let mut source = std::ffi::OsString::from("HEAD:");
            source.push(resolve_argument(&target.path)?);
            command
                .args(["show", "--no-ext-diff", "--no-textconv"])
                .arg(source);
            let output = read_command(
                &mut command,
                CommandLimits {
                    stderr_bytes: 4096,
                    timeout: std::time::Duration::from_secs(30),
                },
                &mut *check,
            )?;
            ensure!(output.status.success(), "patch base is unavailable in HEAD");
            ensure!(
                SourceIdentity::from_bytes(&output.stdout, Representation::GitCanonical)
                    == target.analysis.source().old().identity(),
                "patch HEAD source changed"
            );
        }
    }
    if !matches!(
        direction,
        PatchDirection::Unstage | PatchDirection::DiscardStaged
    ) {
        validate_content(
            local,
            repository,
            ContentSource::Worktree {
                path: target.path.clone(),
                conversion: WorktreeConversion::GitCanonical,
            },
            target.analysis.source().new_side().identity(),
            check,
        )?;
    }
    Ok(())
}

fn validate_content(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    source: ContentSource,
    expected: SourceIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let result = acquire(
        local,
        repository,
        ContentRequest {
            source,
            expected: Some(expected),
        },
        check,
    )?;
    match result {
        ContentResult::Ready(_) => Ok(()),
        ContentResult::Missing
            if expected == SourceIdentity::from_bytes(b"", Representation::GitCanonical) =>
        {
            Ok(())
        }
        unavailable => crate::error::bail!("patch source unavailable: {unavailable:?}"),
    }
}
