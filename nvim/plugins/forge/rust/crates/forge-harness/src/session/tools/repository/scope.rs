use forge_diff::source::DocumentPair;
use std::path::PathBuf;
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};

use crate::error::{Context, Result, ensure};
use crate::session::tools::ControlToolResult;
use forge_diff::engine::DiffEngine;
use forge_git::RepositoryPath;
use forge_git::content::{ContentRequest, ContentResult, ContentSource, WorktreeConversion};
use forge_git::repository::RepositoryState;
use forge_git::snapshot::{ChangeKind, HeadState, PathRecord, PathState};
use forge_git::store::RepositoryStore;
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::workers::WorkPriority;

#[derive(serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ObservedHead {
    Unborn {
        reference_hex: String,
    },
    Attached {
        reference_hex: String,
        object: String,
    },
    Detached {
        object: String,
    },
}

#[derive(serde::Serialize)]
struct RepositoryPage<'a> {
    session: &'a str,
    interaction: &'a str,
    head: &'a ObservedHead,
    items: &'a [RepositoryRecord],
    total: usize,
    next_offset: Option<usize>,
    fresh_observation: bool,
}

#[derive(serde::Serialize)]
struct ObservedPath {
    path_hex: String,
    display: String,
}

#[derive(serde::Serialize)]
struct PathChanges {
    path: ObservedPath,
    origin: Option<ObservedPath>,
    staged: &'static str,
    unstaged: &'static str,
}

#[derive(serde::Serialize)]
struct FileState {
    path: ObservedPath,
    state: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    reason: Option<&'static str>,
}

#[derive(serde::Serialize)]
struct FileHunk {
    old_lines: [usize; 2],
    new_lines: [usize; 2],
    removed: String,
    added: String,
}

#[derive(serde::Serialize)]
struct FileChanges {
    path: ObservedPath,
    origin: Option<ObservedPath>,
    state: &'static str,
    hunks: Vec<FileHunk>,
    old_identity: String,
    new_identity: String,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum RepositoryRecord {
    Path(ObservedPath),
    Status(PathChanges),
    State(FileState),
    Diff(FileChanges),
}

use crate::session::approvals::document::PermissionDecision;
use crate::session::approvals::matcher::{
    CompiledPermissionDocument, PermissionRequest, PermissionTarget,
};

const MAX_REPLY_BYTES: usize = 256 * 1024;

/// Restricts repository inspection to one live session state interaction and its captured read policy.
pub struct RepositoryToolScope {
    session: String,
    interaction: String,
    workspace: PathBuf,
    policy: Arc<CompiledPermissionDocument>,
    repository: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    active: AtomicBool,
    cancelled: Arc<AtomicBool>,
    authority: std::sync::RwLock<Option<crate::session::tasks::TaskAuthority>>,
}

pub(crate) struct RepositoryToolLease(Arc<RepositoryToolScope>);

impl RepositoryToolLease {
    pub(crate) fn bind_authority(
        &self,
        authority: Option<crate::session::tasks::TaskAuthority>,
    ) -> Result<()> {
        *self.0.authority.write().map_err(|_| {
            crate::error::HarnessError::Poisoned("repository authority lock poisoned")
        })? = authority;
        Ok(())
    }
}

impl Drop for RepositoryToolLease {
    fn drop(&mut self) {
        self.0.active.store(false, Ordering::Release);
    }
}

use forge_tools::repository::{DiffSide, Inspection};

impl RepositoryToolScope {
    pub(crate) fn open(
        session: String,
        interaction: String,
        workspace: PathBuf,
        policy: Arc<CompiledPermissionDocument>,
        cancelled: Arc<AtomicBool>,
        repository: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
    ) -> Result<(Arc<Self>, RepositoryToolLease)> {
        ensure!(
            !session.is_empty() && !interaction.is_empty(),
            "repository tools require an active session and interaction"
        );
        ensure!(
            workspace.is_absolute() && policy.workspace() == workspace,
            "repository tool workspace differs from the active policy"
        );
        let scope = Arc::new(Self {
            session,
            interaction,
            workspace,
            policy,
            repository,
            diff,
            active: AtomicBool::new(true),
            cancelled,
            authority: std::sync::RwLock::new(None),
        });
        Ok((Arc::clone(&scope), RepositoryToolLease(scope)))
    }

    fn check(&self) -> Result<()> {
        ensure!(
            self.active.load(Ordering::Acquire) && !self.cancelled.load(Ordering::Acquire),
            "repository inspection belongs to an inactive interaction"
        );
        if let Some(authority) = self
            .authority
            .read()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("repository authority lock poisoned")
            })?
            .clone()
        {
            authority.validate_scope()?;
        }
        Ok(())
    }

    async fn authorize(
        &self,
        repository: &Arc<RepositoryState>,
        path: &RepositoryPath,
    ) -> Result<()> {
        self.check()?;
        let root = repository
            .identity
            .worktree_root
            .clone()
            .context("repository has no worktree")?;
        let path = path.clone();
        let input_bytes = path.retained_bytes() + root.as_os_str().len() * 2;
        let absolute = self
            .repository
            .read(
                Arc::clone(repository),
                input_bytes,
                move |_, cancellation| {
                    cancellation.check()?;
                    let result = forge_git::validate_path(&root, &path)?;
                    cancellation.check()?;
                    Ok(result)
                },
            )
            .await?
            .value;
        self.check()?;
        let path = absolute
            .to_str()
            .context("repository path cannot be represented by the active read policy")?;
        let evaluation = self.policy.evaluate(&PermissionRequest {
            id: self.interaction.clone(),
            provider: forge_provider_api::ProviderId::new("harness-repository")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![PermissionTarget::Read { path: path.into() }],
        })?;
        ensure!(
            evaluation.decision == PermissionDecision::Allow,
            "active policy does not authorize repository path inspection"
        );
        Ok(())
    }

    /// Collect authorized changed files for fresh workspace diagnostic requests.
    pub(crate) async fn diagnostic_paths(&self) -> Result<Vec<PathBuf>> {
        self.check()?;
        let Some(repository) = self.repository.open(self.workspace.clone()).await? else {
            return Ok(Vec::new());
        };
        let snapshot = repository.snapshot(&self.repository).await?;
        let root = repository
            .identity
            .worktree_root
            .as_ref()
            .context("repository has no worktree")?;
        let mut paths = Vec::new();
        for observed in &snapshot.path {
            self.authorize(&repository, &observed.change.path).await?;
            let path = forge_git::validate_path(root, &observed.change.path)?;
            if path.is_file() {
                paths.push(path);
            }
        }
        self.check()?;
        Ok(paths)
    }

    pub(crate) async fn invoke(
        &self,
        name: &str,
        invocation: &crate::session::tools::ControlToolInvocation,
    ) -> Result<ControlToolResult> {
        self.check()?;
        ensure!(
            matches!(
                name,
                "repository_status"
                    | "repository_changed_paths"
                    | "repository_diff"
                    | "repository_file_diff"
            ),
            "unknown repository inspection tool"
        );
        ensure!(
            self.policy
                .evaluate(&PermissionRequest {
                    id: self.interaction.clone(),
                    provider: forge_provider_api::ProviderId::new("harness-repository")
                        .expect("static provider identity is valid"),
                    subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                    reason: None,
                    target_list: vec![PermissionTarget::Read {
                        path: self
                            .workspace
                            .to_str()
                            .context("workspace cannot be represented by read policy")?
                            .into()
                    }]
                })?
                .decision
                == PermissionDecision::Allow,
            "active policy does not authorize repository inspection"
        );
        let input = invocation.request.decode()?;
        self.read(name, input).await
    }

    async fn read(&self, name: &str, input: Inspection) -> Result<ControlToolResult> {
        let selected_path = input
            .path_hex
            .as_deref()
            .map(|path| {
                RepositoryPath::new(hex::decode(path).map_err(|error| {
                    forge_git::GitError::External {
                        operation: "path_hex must encode exact repository path bytes".into(),
                        source: Box::new(error),
                    }
                })?)
            })
            .transpose()?;
        if name == "repository_file_diff" {
            ensure!(selected_path.is_some(), "file_diff requires path_hex");
        }
        let operation = async {
            let repository = self
                .repository
                .open(self.workspace.clone())
                .await?
                .context("interaction workspace is not a Git repository")?;
            self.check()?;
            let snapshot = repository.snapshot(&self.repository).await?;
            self.check()?;
            let mut result = Vec::new();
            let mut retained = 0usize;
            let is_diff = matches!(name, "repository_diff" | "repository_file_diff");
            let limit = if is_diff { 8 } else { 256 };
            let selected: Vec<_> = snapshot
                .path
                .iter()
                .filter(|path| {
                    selected_path
                        .as_ref()
                        .is_none_or(|selected| path.change.path == *selected)
                })
                .collect();
            let head = match &snapshot.head {
                HeadState::Unborn { reference } => ObservedHead::Unborn {
                    reference_hex: hex::encode(reference),
                },
                HeadState::Attached { reference, target } => ObservedHead::Attached {
                    reference_hex: hex::encode(reference),
                    object: target.to_string(),
                },
                HeadState::Detached { target } => ObservedHead::Detached {
                    object: target.to_string(),
                },
            };
            let page = |items, next_offset| RepositoryPage {
                session: &self.session,
                interaction: &self.interaction,
                head: &head,
                items,
                total: selected.len(),
                next_offset,
                fresh_observation: true,
            };
            let capacity = MAX_REPLY_BYTES
                .saturating_sub(forge_tools::encoded_size(&page(&[], Some(selected.len())))? + 1);
            for observed in selected.iter().skip(input.offset).take(limit) {
                self.authorize(&repository, &observed.change.path).await?;
                if let PathState::Tracked {
                    relocation: Some(relocation),
                    ..
                } = &observed.change.state
                {
                    self.authorize(&repository, &relocation.origin).await?;
                }
                let record = if is_diff {
                    self.file_diff(&repository, &observed.change, input.side)
                        .await?
                } else if name == "repository_changed_paths" {
                    RepositoryRecord::Path(path_value(&observed.change.path))
                } else {
                    RepositoryRecord::Status(PathChanges {
                        path: path_value(&observed.change.path),
                        origin: relocation_value(&observed.change),
                        staged: change_name(observed.change.staged),
                        unstaged: change_name(observed.change.unstaged),
                    })
                };
                if !append_record(&mut result, &mut retained, record, capacity)? {
                    break;
                }
            }
            self.check()?;
            let end = (input.offset + result.len()).min(selected.len());
            let value = page(&result, (end < selected.len()).then_some(end));
            Ok::<_, crate::error::HarnessError>(ControlToolResult::structured(value)?)
        };
        self.collect(operation).await
    }

    async fn collect(
        &self,
        operation: impl std::future::Future<Output = Result<ControlToolResult>>,
    ) -> Result<ControlToolResult> {
        self.check()?;
        let result = tokio::time::timeout(std::time::Duration::from_secs(30), operation)
            .await
            .context("repository inspection exceeded 30 seconds")??;
        self.check()?;
        Ok(result)
    }

    async fn file_diff(
        &self,
        repository: &Arc<RepositoryState>,
        path: &PathRecord,
        side: DiffSide,
    ) -> Result<RepositoryRecord> {
        let change = match (&path.state, side) {
            (PathState::Untracked, DiffSide::Unstaged) => ChangeKind::Added,
            (_, DiffSide::Staged) => path.staged,
            (_, DiffSide::Unstaged) => path.unstaged,
        };
        if change == ChangeKind::Unchanged {
            return Ok(RepositoryRecord::State(FileState {
                path: path_value(&path.path),
                state: "unchanged",
                reason: None,
            }));
        }
        let empty = || {
            SourceVersion::new(Vec::new(), Representation::GitCanonical)
                .map(ContentSource::Supplied)
                .map_err(crate::error::HarnessError::from)
        };
        let (old, new) = match (&path.state, side) {
            (PathState::Tracked { head, index, .. }, DiffSide::Staged) => (
                if head.mode == 0 {
                    empty()?
                } else {
                    ContentSource::Object(head.object)
                },
                if index.mode == 0 {
                    empty()?
                } else {
                    ContentSource::Object(index.object)
                },
            ),
            (PathState::Tracked { index, .. }, DiffSide::Unstaged) => (
                if index.mode == 0 {
                    empty()?
                } else {
                    ContentSource::Object(index.object)
                },
                ContentSource::Worktree {
                    path: path.path.clone(),
                    conversion: WorktreeConversion::GitCanonical,
                },
            ),
            (PathState::Untracked, DiffSide::Unstaged) => (
                empty()?,
                ContentSource::Worktree {
                    path: path.path.clone(),
                    conversion: WorktreeConversion::GitCanonical,
                },
            ),
            _ => {
                return Ok(RepositoryRecord::State(FileState {
                    path: path_value(&path.path),
                    state: "unsupported",
                    reason: Some("conflicted or ignored source requires explicit inspection"),
                }));
            }
        };
        let old = self.content(repository, old).await?;
        let new = self.content(repository, new).await?;
        let (old, new) = match (old, new) {
            (Ok(old), Ok(new)) => (old, new),
            (Err(reason), _) | (_, Err(reason)) => {
                return Ok(RepositoryRecord::State(FileState {
                    path: path_value(&path.path),
                    state: reason,
                    reason: None,
                }));
            }
        };
        self.check()?;
        let analysis = DocumentPair::Both(old, new)
            .prepare(&self.diff, [None, None])
            .analyze_one(WorkPriority::Foreground)
            .await
            .map_err(|error| {
                crate::error::HarnessError::Rejected(format!(
                    "repository diff unavailable: {error:?}"
                ))
            })?;
        self.check()?;
        let mut hunks = Vec::new();
        for hunk in analysis.hunks() {
            let value = FileHunk {
                old_lines: [hunk.old_lines.start, hunk.old_lines.end],
                new_lines: [hunk.new_lines.start, hunk.new_lines.end],
                removed: std::str::from_utf8(
                    &analysis.source().old().bytes()[hunk.old_bytes.clone()],
                )?
                .to_owned(),
                added: std::str::from_utf8(
                    &analysis.source().new_side().bytes()[hunk.new_bytes.clone()],
                )?
                .to_owned(),
            };
            hunks.push(value);
        }
        let record = RepositoryRecord::Diff(FileChanges {
            path: path_value(&path.path),
            origin: relocation_value(path),
            state: "ready",
            hunks,
            old_identity: hex::encode(analysis.source().old().identity().content_hash),
            new_identity: hex::encode(analysis.source().new_side().identity().content_hash),
        });
        Ok(record)
    }

    async fn content(
        &self,
        repository: &Arc<RepositoryState>,
        source: ContentSource,
    ) -> Result<std::result::Result<SourceVersion, &'static str>> {
        self.check()?;
        let acquired = repository
            .content(
                &self.repository,
                ContentRequest {
                    source,
                    expected: None,
                },
            )
            .await?;
        self.check()?;
        Ok(match acquired.value {
            ContentResult::Ready(content) => Ok(content.source),
            ContentResult::Missing => Ok(SourceVersion::new(
                Vec::new(),
                Representation::GitCanonical,
            )?),
            ContentResult::Binary(_) => Err("binary"),
            ContentResult::Unavailable(_) => Err("unavailable"),
            ContentResult::Failed(error) => return Err(error.into()),
        })
    }
}

fn path_value(path: &RepositoryPath) -> ObservedPath {
    ObservedPath {
        path_hex: hex::encode(path.raw()),
        display: path.display_label(),
    }
}

fn relocation_value(path: &PathRecord) -> Option<ObservedPath> {
    match &path.state {
        PathState::Tracked {
            relocation: Some(relocation),
            ..
        } => Some(path_value(&relocation.origin)),
        _ => None,
    }
}

fn append_record(
    records: &mut Vec<RepositoryRecord>,
    retained: &mut usize,
    record: RepositoryRecord,
    capacity: usize,
) -> Result<bool> {
    let bytes = forge_tools::encoded_size(&record)?;
    if !records.is_empty() && bytes > capacity.saturating_sub(*retained + 1) {
        return Ok(false);
    }
    *retained += bytes + 1;
    records.push(record);
    Ok(true)
}
fn change_name(change: ChangeKind) -> &'static str {
    match change {
        ChangeKind::Unchanged => "unchanged",
        ChangeKind::Modified => "modified",
        ChangeKind::TypeChanged => "type_changed",
        ChangeKind::Added => "added",
        ChangeKind::Deleted => "deleted",
        ChangeKind::Renamed => "renamed",
        ChangeKind::Copied => "copied",
        ChangeKind::Unmerged => "unmerged",
    }
}
