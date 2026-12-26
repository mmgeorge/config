use forge_diff::source::DocumentPair;
use std::{
    collections::HashSet,
    io::Write,
    process::Command,
    sync::{
        Arc, Mutex,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};
use forge_diff::edit::EditSelection;
use tokio::sync::oneshot;

use crate::{
    RepositoryPath,
    command::{
        CommandLimits, CommandProgressSink, CommandStream, diagnostic_command, progress_command,
    },
    mutation::{MutationScope, OperationId},
    repository::RepositoryState,
    resolve_argument,
    snapshot::SettlementScope,
    store::RepositoryStore,
    write_queue::AdmissionGuard,
};

mod compound;
mod config;
mod precondition;
mod restore_index;
pub use precondition::fingerprint;
use precondition::{ValidationScope, WritePrecondition};
pub use restore_index::RestoreBranchIndex;
pub use restore_index::RestoreIndexChange;
pub use restore_index::RestoreIndexPath;

#[derive(Clone, Copy, Eq, PartialEq)]
enum BulkAction {
    Git(PathCommand),
    DeleteUntracked,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum PathCommand {
    Stage,
    Unstage,
    DiscardIndex,
    DiscardHead,
}

#[derive(Clone, Copy)]
enum ReversePatchStep {
    CheckIndex,
    CheckWorktree,
    ApplyIndex,
    ApplyWorktree,
}

struct PatchCapture<'action> {
    target: &'action PatchTarget,
    before_exists: bool,
    after_exists: bool,
}

enum WriteGroup<'action> {
    Bulk {
        action: BulkAction,
        target: Vec<RepositoryPath>,
    },
    Patch {
        direction: PatchDirection,
        target: Vec<PatchCapture<'action>>,
    },
    Single(&'action GitWriteAction),
}

fn append_bulk_group(groups: &mut Vec<WriteGroup<'_>>, action: BulkAction, path: &RepositoryPath) {
    if let Some(WriteGroup::Bulk {
        action: previous,
        target,
    }) = groups.last_mut()
        && *previous == action
    {
        target.push(path.clone());
    } else {
        groups.push(WriteGroup::Bulk {
            action,
            target: vec![path.clone()],
        });
    }
}

fn append_patch_group<'action>(
    groups: &mut Vec<WriteGroup<'action>>,
    direction: PatchDirection,
    patch: PatchCapture<'action>,
) {
    if let Some(WriteGroup::Patch {
        direction: previous,
        target,
    }) = groups.last_mut()
        && std::mem::discriminant(previous) == std::mem::discriminant(&direction)
    {
        target.push(patch);
    } else {
        groups.push(WriteGroup::Patch {
            direction,
            target: vec![patch],
        });
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PatchDirection {
    Index {
        before_exists: bool,
        after_exists: bool,
    },
    Unstage,
    Discard,
    DiscardStaged,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DiscardSource {
    Index,
    Head,
}

/// Exact text edit within one canonical comparison, never display row ranges.
#[derive(Clone, Debug)]
pub struct PatchTarget {
    pub path: RepositoryPath,
    /// Both complete sources that preconditions check, including the text outside the edit.
    pub source: DocumentPair<forge_syntax::source::SourceVersion>,
    /// Replacements against either side of `source`.
    pub edit: Box<EditSelection>,
}

#[derive(Clone, Debug)]
pub enum GitWriteAction {
    /// Create a new branch and linked checkout without switching the source worktree.
    CreateWorktree(Box<crate::worktree::Create>),
    /// Remove a registered checkout while retaining its branch.
    RemoveWorktree(Box<crate::worktree::Remove>),
    /// Delete a local branch under shared-ref admission.
    DeleteBranch(Box<crate::worktree::DeleteBranch>),
    /// Copy configured files under the destination worktree's mutation reservation.
    CopyWorktreePaths(Box<crate::worktree::CopyPaths>),
    /// A stash operation with explicit source and stack identities.
    Stash(Box<crate::stash::StashWrite>),
    /// Discard captured branch changes from the index and worktree.
    RestoreBranchIndex(Box<RestoreBranchIndex>),
    Batch {
        action: Vec<GitWriteAction>,
    },
    Stage {
        path: Vec<RepositoryPath>,
    },
    Unstage {
        path: Vec<RepositoryPath>,
    },
    /// Stage the unfiltered worktree. Keep captured paths for prediction and reconciliation.
    StageAll {
        path: Vec<RepositoryPath>,
    },
    /// Unstage the unfiltered index without moving HEAD or touching working files.
    UnstageAll {
        path: Vec<RepositoryPath>,
    },
    /// Restores selected source state and deletes only explicit captured untracked file targets.
    Discard {
        path: Vec<RepositoryPath>,
        source: DiscardSource,
    },
    Patch {
        direction: PatchDirection,
        target: PatchTarget,
    },
    DiscardCombined {
        staged: PatchTarget,
        unstaged: PatchTarget,
    },
    CreateBranch {
        name: String,
    },
    /// Uses captured text without starting an interactive editor or an automatic retry.
    Commit {
        message: String,
    },
    CommitWithEditor {
        command: String,
        amend: bool,
    },
    UpdateRepositoryConfig {
        expected: Option<Vec<u8>>,
        replacement: Vec<u8>,
    },
    Push,
    PublishBranch {
        name: String,
        expected_head: Option<String>,
    },
    /// Preserves configured tracking and pull reconciliation policy.
    Pull,
}

pub(crate) type SettlementHandler = Arc<dyn Fn(&WriteOutcome) -> Result<()> + Send + Sync>;

/// An admitted immutable intent. Dropping an unsubmitted intent releases its queue position.
pub struct GitWriteIntent {
    repository: Arc<RepositoryState>,
    action: GitWriteAction,
    precondition: Option<WritePrecondition>,
    expected: Mutex<
        Option<(
            crate::snapshot::HeadState,
            Vec<crate::snapshot::PathSnapshot>,
        )>,
    >,
    reservation: IntentReservation,
    progress: Option<CommandProgressSink>,
    settlement: Option<SettlementHandler>,
}

struct WriteExecution<'intent> {
    intent: &'intent GitWriteIntent,
    precondition: Option<WritePrecondition>,
}

impl std::ops::Deref for WriteExecution<'_> {
    type Target = GitWriteIntent;
    fn deref(&self) -> &Self::Target {
        self.intent
    }
}

impl WriteExecution<'_> {
    fn precondition(&self) -> &WritePrecondition {
        self.precondition
            .as_ref()
            .expect("only a message-only commit runs without captured sources")
    }
}

struct IntentReservation {
    store: Arc<RepositoryStore>,
    operation: OperationId,
    submitted: bool,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum WriteTargetState {
    Completed,
    Rejected,
    OutcomeUnknown,
    NotStarted,
}

#[derive(Clone, Debug)]
pub struct TargetOutcome {
    pub path: Option<RepositoryPath>,
    pub state: WriteTargetState,
    pub diagnostic: Option<String>,
    pub exit_code: Option<i32>,
}

#[derive(Clone, Debug)]
pub struct WriteOutcome {
    pub operation: OperationId,
    pub target: Vec<TargetOutcome>,
    pub affected: Vec<RepositoryPath>,
    /// Affected-path status collected after execution. None requires a full refresh.
    pub settled: Option<WriteSettlement>,
    pub settlement_diagnostic: Option<String>,
    /// Typed failures encountered while committing and collecting this write.
    pub failures: Vec<Arc<crate::error::GitError>>,
}

#[derive(Clone, Debug)]
pub struct WriteSettlement {
    /// Generation fenced by the affected-path read.
    pub generation: crate::repository::RepositoryGeneration,
    pub head: crate::snapshot::HeadState,
    pub path: Vec<crate::snapshot::PathSnapshot>,
}

/// The consumer may cancel or drop this waiter without abandoning native ownership.
pub struct GitWriteTicket {
    pub(crate) operation: OperationId,
    store: Arc<RepositoryStore>,
    outcome: oneshot::Receiver<Arc<WriteOutcome>>,
    collected: bool,
}

/// Shares the repository store's Git write queue with checkpoint and other Git producers.
pub struct GitWriteService {
    pub(crate) store: Arc<RepositoryStore>,
}

impl GitWriteService {
    pub async fn reconcile(&self, repository: &Arc<RepositoryState>) -> Result<()> {
        let Some(worktree) = &repository.identity.worktree else {
            return Ok(());
        };
        let scope = vec![
            MutationScope::Index(worktree.clone()),
            MutationScope::WorktreeFiles(worktree.clone()),
        ];
        let operation = self.store.writes.quarantined(&scope);
        if operation.is_empty() {
            return Ok(());
        }
        repository.invalidate()?;
        repository.status_paths(&self.store).await?;
        self.store.writes.reconciled(&operation);
        Ok(())
    }

    pub fn new(store: Arc<RepositoryStore>) -> Self {
        Self { store }
    }

    /// Reserve queue order without disk access and allow the caller to attach source checks.
    pub fn reserve(
        &self,
        repository: Arc<RepositoryState>,
        action: GitWriteAction,
    ) -> Result<GitWriteIntent> {
        let reservation = self.reserve_intent(&repository, &action)?;
        Ok(GitWriteIntent::new(reservation, repository, action))
    }

    /// Reserve a queue position and capture sources once preceding writes settle.
    /// Submission revalidates these original sources.
    pub async fn reserve_with_preconditions(
        &self,
        repository: Arc<RepositoryState>,
        action: GitWriteAction,
    ) -> Result<GitWriteIntent> {
        let reservation = self.reserve_intent(&repository, &action)?;
        let operation = reservation.operation;
        let worker = Arc::clone(&repository);
        let waiting = Instant::now();
        self.store.writes.wait_ready(operation).await?;
        record_stage(operation, "capture_wait", waiting);
        let (action, precondition) = self
            .store
            .read(Arc::clone(&repository), move |mut local, cancellation| {
                let started = Instant::now();
                let mut check = || {
                    cancellation.check()?;
                    ensure!(
                        started.elapsed() < Duration::from_secs(30),
                        "capturing sources for the Git write exceeded 30 seconds"
                    );
                    Ok(())
                };
                let precondition =
                    WritePrecondition::capture(&mut local, &worker, &action, &mut check)?;
                record_stage(operation, "capture", started);
                Ok((action, precondition))
            })
            .await?
            .value;
        let mut intent = GitWriteIntent::new(reservation, repository, action);
        intent.precondition = Some(precondition);
        Ok(intent)
    }

    /// Start a worker that keeps the reservation until the child process is reaped.
    pub fn submit(&self, mut intent: GitWriteIntent) -> Result<GitWriteTicket> {
        ensure!(
            Arc::ptr_eq(&self.store, intent.store()),
            "intent belongs to another writer store"
        );
        let runtime =
            tokio::runtime::Handle::try_current().context("writer requires Tokio runtime")?;
        let operation = intent.reservation.operation;
        let (sender, outcome) = oneshot::channel();
        intent.reservation.submitted = true;
        runtime.spawn(async move {
            let waiting = Instant::now();
            let started = match intent.store().writes.wait_start(operation) {
                Ok(waiter) => waiter.await,
                Err(error) => Err(error),
            };
            record_stage(operation, "execution_wait", waiting);
            let outcome = match started {
                Ok(guard) => {
                    match tokio::task::spawn_blocking(move || {
                        crate::command::blocking_worker(|| execute(intent, guard))
                    })
                    .await
                    .map_err(crate::GitError::from)
                    .and_then(|result| result)
                    {
                        Ok(outcome) => outcome,
                        Err(error) => {
                            let mut outcome = WriteOutcome {
                                operation,
                                target: vec![TargetOutcome {
                                    path: None,
                                    state: WriteTargetState::OutcomeUnknown,
                                    exit_code: None,
                                    diagnostic: Some(format!("Git worker failed: {error}")),
                                }],
                                affected: Vec::new(),
                                settled: None,
                                settlement_diagnostic: None,
                                failures: Vec::new(),
                            };
                            outcome.failures.push(Arc::new(error));
                            outcome
                        }
                    }
                }
                Err(error) => {
                    let mut outcome =
                        intent.failure(WriteTargetState::NotStarted, error.to_string());
                    outcome.failures.push(Arc::new(error));
                    outcome
                }
            };
            let _ = sender.send(Arc::new(outcome));
        });
        Ok(GitWriteTicket {
            operation,
            store: Arc::clone(&self.store),
            outcome,
            collected: false,
        })
    }

    fn reserve_intent(
        &self,
        repository: &RepositoryState,
        action: &GitWriteAction,
    ) -> Result<IntentReservation> {
        action.validate()?;
        let operation = self.store.writes.admit(action.scopes(repository)?)?;
        tracing::info!(target: "forge::record", event_name = "git.write.admitted",
            operation_id = operation.value(), count = action.path_slice().len());
        Ok(IntentReservation {
            store: Arc::clone(&self.store),
            operation,
            submitted: false,
        })
    }
}

impl GitWriteTicket {
    pub async fn finish(mut self) -> Result<Arc<WriteOutcome>> {
        let result = (&mut self.outcome)
            .await
            .context("Git worker closed without an outcome");
        self.collected = true;
        result
    }
}

impl Drop for GitWriteTicket {
    fn drop(&mut self) {
        if !self.collected {
            self.store.writes.cancel(self.operation);
        }
    }
}

impl Drop for IntentReservation {
    fn drop(&mut self) {
        if !self.submitted {
            self.store.writes.cancel(self.operation);
        }
    }
}

impl GitWriteIntent {
    fn new(
        reservation: IntentReservation,
        repository: Arc<RepositoryState>,
        action: GitWriteAction,
    ) -> Self {
        Self {
            repository,
            action,
            precondition: None,
            expected: Mutex::new(None),
            reservation,
            progress: None,
            settlement: None,
        }
    }

    fn store(&self) -> &Arc<RepositoryStore> {
        &self.reservation.store
    }

    /// Reject displayed source snapshots that differ from this prepared write.
    /// Check selected index entries and worktree stamps without reading unrelated paths.
    /// Failure leaves the intent unsubmitted and performs no Git mutation.
    pub fn validate_source_snapshots(
        &self,
        head: &crate::snapshot::HeadState,
        source_snapshots: Vec<crate::snapshot::PathSnapshot>,
    ) -> Result<()> {
        let paths = self.action.path_slice();
        if !paths
            .iter()
            .eq(source_snapshots.iter().map(|source| &source.change.path))
        {
            let selected: HashSet<_> = paths.iter().collect();
            ensure!(
                source_snapshots
                    .iter()
                    .all(|source| selected.contains(&source.change.path)),
                "snapshot contains an unselected write source"
            );
        }
        if let Some(precondition) = &self.precondition {
            precondition.validate_snapshots(head, &source_snapshots)
        } else {
            *self.expected.lock().expect("write expected-source lock") =
                Some((head.clone(), source_snapshots));
            Ok(())
        }
    }

    /// Replace replayed targets without dropping a whole-section intent or widening a selection.
    pub fn replace_action(&mut self, action: GitWriteAction) -> Result<()> {
        ensure!(
            self.precondition.is_none(),
            "prepared write cannot replace its captured action"
        );
        action.validate()?;
        let original: HashSet<_> = self.action.paths().into_iter().collect();
        ensure!(
            action.paths().iter().all(|path| original.contains(path)),
            "replayed write broadened its selected paths"
        );
        let action = match &self.action {
            GitWriteAction::StageAll { .. } | GitWriteAction::UnstageAll { .. } => {
                let updated = action.for_worktree_section()?;
                ensure!(
                    std::mem::discriminant(&updated) == std::mem::discriminant(&self.action),
                    "replayed section changed write direction"
                );
                updated
            }
            _ => {
                ensure!(
                    !matches!(
                        action,
                        GitWriteAction::StageAll { .. } | GitWriteAction::UnstageAll { .. }
                    ),
                    "replayed write broadened its scope"
                );
                action
            }
        };
        self.action = action;
        Ok(())
    }

    pub fn set_settlement_handler(&mut self, handler: SettlementHandler) -> Result<()> {
        ensure!(
            self.settlement.is_none(),
            "write settlement handler is already attached"
        );
        self.settlement = Some(handler);
        Ok(())
    }

    /// Attaches one bounded progress consumer before native execution starts.
    pub fn set_progress(&mut self, progress: CommandProgressSink) {
        let stdout = AtomicU64::new(0);
        let stderr = AtomicU64::new(0);
        self.progress = Some(Arc::new(move |mut chunk| {
            let counter = match chunk.stream {
                CommandStream::Stdout => &stdout,
                CommandStream::Stderr => &stderr,
            };
            chunk.sequence = counter
                .try_update(Ordering::AcqRel, Ordering::Acquire, |sequence| {
                    sequence.checked_add(1)
                })
                .map_err(|_| crate::error::rejected!("operation progress sequence exhausted"))?;
            progress(chunk)
        }));
    }

    pub fn operation(&self) -> OperationId {
        self.reservation.operation
    }

    fn failure(&self, state: WriteTargetState, diagnostic: String) -> WriteOutcome {
        WriteOutcome {
            operation: self.operation(),
            target: self
                .action
                .targets()
                .into_iter()
                .enumerate()
                .map(|(index, path)| TargetOutcome {
                    path,
                    state,
                    diagnostic: (index == 0).then(|| bounded_diagnostic(&diagnostic)),
                    exit_code: None,
                })
                .collect(),
            affected: self.action.paths(),
            settled: None,
            settlement_diagnostic: None,
            failures: Vec::new(),
        }
    }
}

impl GitWriteAction {
    /// Promote a selection of whole files in one direction to a worktree section action.
    pub fn for_worktree_section(self) -> Result<Self> {
        match self {
            Self::Stage { path } => return Ok(Self::StageAll { path }),
            Self::Unstage { path } => return Ok(Self::UnstageAll { path }),
            _ => {}
        }
        let parts = match &self {
            Self::Batch { action } => action.as_slice(),
            action => std::slice::from_ref(action),
        };
        let stage = matches!(parts.first(), Some(Self::Stage { .. }));
        ensure!(
            parts.iter().all(|part| matches!(
                (stage, part),
                (true, Self::Stage { .. }) | (false, Self::Unstage { .. })
            )),
            "worktree section requires whole-file targets in one direction"
        );
        let path = self.paths();
        Ok(if stage {
            Self::StageAll { path }
        } else {
            Self::UnstageAll { path }
        })
    }

    /// Borrow contiguous whole-file targets without copying a large selection.
    fn path_slice(&self) -> std::borrow::Cow<'_, [RepositoryPath]> {
        match self {
            Self::Stage { path }
            | Self::Unstage { path }
            | Self::StageAll { path }
            | Self::UnstageAll { path }
            | Self::Discard { path, .. } => std::borrow::Cow::Borrowed(path),
            Self::Stash(action) => std::borrow::Cow::Owned(action.paths()),
            Self::RestoreBranchIndex(action) => {
                std::borrow::Cow::Owned(action.paths().cloned().collect())
            }
            Self::Batch { action } => {
                std::borrow::Cow::Owned(action.iter().flat_map(Self::paths).collect())
            }
            Self::Patch { target, .. } | Self::DiscardCombined { staged: target, .. } => {
                std::borrow::Cow::Borrowed(std::slice::from_ref(&target.path))
            }
            Self::UpdateRepositoryConfig { .. } => {
                std::borrow::Cow::Owned(vec![RepositoryPath::project_config()])
            }
            _ => std::borrow::Cow::Borrowed(&[]),
        }
    }

    fn paths(&self) -> Vec<RepositoryPath> {
        self.path_slice().into_owned()
    }

    fn targets(&self) -> Vec<Option<RepositoryPath>> {
        let path = self.paths();
        if path.is_empty() {
            vec![None]
        } else {
            path.into_iter().map(Some).collect()
        }
    }

    /// Get the targets a standalone write reports. A stash moves its paths as one unit.
    fn reported_targets(&self) -> Vec<Option<RepositoryPath>> {
        match self {
            Self::Stash(_) => vec![None],
            action => action.targets(),
        }
    }

    fn write_groups(&self, precondition: &WritePrecondition) -> Vec<WriteGroup<'_>> {
        let mut pending = vec![self];
        let mut groups = Vec::new();
        while let Some(action) = pending.pop() {
            match action {
                Self::Batch { action } => pending.extend(action.iter().rev()),
                Self::Stage { path } | Self::StageAll { path } => {
                    for path in path {
                        append_bulk_group(&mut groups, BulkAction::Git(PathCommand::Stage), path);
                    }
                }
                Self::Unstage { path } | Self::UnstageAll { path } => {
                    for path in path {
                        append_bulk_group(&mut groups, BulkAction::Git(PathCommand::Unstage), path);
                    }
                }
                Self::Discard { path, source } => {
                    // Remove captured replacement leaves before restoring children,
                    // regardless of the order in which the view selected them.
                    let mut ordered: Vec<_> = path.iter().collect();
                    ordered.sort_by_key(|target| precondition.tracked(target));
                    for path in ordered {
                        let command = match source {
                            DiscardSource::Index => PathCommand::DiscardIndex,
                            DiscardSource::Head => PathCommand::DiscardHead,
                        };
                        let action = if precondition.tracked(path) {
                            BulkAction::Git(command)
                        } else {
                            BulkAction::DeleteUntracked
                        };
                        append_bulk_group(&mut groups, action, path);
                    }
                }
                Self::Patch { direction, target }
                    if *direction != PatchDirection::DiscardStaged =>
                {
                    let (before_exists, after_exists) =
                        precondition.patch_presence(&target.path, *direction);
                    append_patch_group(
                        &mut groups,
                        *direction,
                        PatchCapture {
                            target,
                            before_exists,
                            after_exists,
                        },
                    );
                }
                single => groups.push(WriteGroup::Single(single)),
            }
        }
        groups
    }

    fn validate(&self) -> Result<()> {
        if let Self::UpdateRepositoryConfig { replacement, .. } = self {
            std::str::from_utf8(replacement).context("repository config is not UTF-8")?;
            ensure!(!replacement.contains(&0), "repository config contains NUL");
        }
        if let Self::Batch { action } = self {
            ensure!(
                !action.is_empty(),
                "batch requires at least one path operation"
            );
            for action in action {
                ensure!(
                    matches!(
                        action,
                        Self::Stage { .. }
                            | Self::Unstage { .. }
                            | Self::Discard { .. }
                            | Self::Patch { .. }
                            | Self::DiscardCombined { .. }
                    ),
                    "batch accepts only non-nested path operations"
                );
                action.validate()?;
            }
        }
        let paths = self.path_slice();
        if let Self::RestoreBranchIndex(_) = self {
            ensure!(!paths.is_empty(), "restore requires explicit targets");
        }
        if matches!(
            self,
            Self::Stage { .. }
                | Self::Unstage { .. }
                | Self::StageAll { .. }
                | Self::UnstageAll { .. }
                | Self::Discard { .. }
        ) {
            ensure!(!paths.is_empty(), "write requires explicit targets");
        }
        let mut unique = HashSet::new();
        for path in paths.iter() {
            resolve_argument(path)?;
            ensure!(unique.insert(path), "duplicate write target");
        }
        if let Self::CreateBranch { name } | Self::PublishBranch { name, .. } = self {
            ensure!(
                !name.is_empty() && !name.starts_with('-') && !name.contains('\0'),
                "invalid branch name"
            );
        }
        if let Self::CommitWithEditor { command, .. } = self {
            ensure!(
                !command.is_empty() && !command.contains('\0'),
                "invalid commit editor bridge"
            );
        }
        if let Self::DiscardCombined { staged, unstaged } = self {
            ensure!(
                staged.path == unstaged.path,
                "compound discard paths differ"
            );
            ensure!(
                staged.source.new_side().identity() == unstaged.source.old().identity(),
                "compound discard index sources differ"
            );
            validate_patch_selection(staged, PatchDirection::DiscardStaged)?;
            validate_patch_selection(unstaged, PatchDirection::Discard)?;
        }
        if let Self::Patch { direction, target } = self {
            validate_patch_selection(target, *direction)?;
        }
        Ok(())
    }

    fn scopes(&self, repository: &RepositoryState) -> Result<Vec<MutationScope>> {
        let worktree = repository
            .identity
            .worktree
            .clone()
            .context("write requires worktree")?;
        let mut scopes = vec![MutationScope::Index(worktree.clone())];
        if !matches!(
            self,
            Self::Unstage { .. }
                | Self::UnstageAll { .. }
                | Self::Patch {
                    direction: PatchDirection::Unstage,
                    ..
                }
                | Self::Push
                | Self::PublishBranch { .. }
        ) {
            scopes.push(MutationScope::WorktreeFiles(worktree));
        }
        if self.shared_refs() {
            scopes.push(MutationScope::SharedRefs(
                repository.identity.storage.clone(),
            ));
        }
        Ok(scopes)
    }

    fn shared_refs(&self) -> bool {
        matches!(
            self,
            Self::CreateBranch { .. }
                | Self::CreateWorktree(_)
                | Self::RemoveWorktree(_)
                | Self::DeleteBranch(_)
                | Self::Stash(_)
                | Self::Commit { .. }
                | Self::CommitWithEditor { .. }
                | Self::Push
                | Self::PublishBranch { .. }
                | Self::Pull
        )
    }
}

fn execute(mut intent: GitWriteIntent, guard: AdmissionGuard) -> WriteOutcome {
    let operation = intent.operation();
    let started = Instant::now();
    let interactive = matches!(intent.action, GitWriteAction::CommitWithEditor { .. });
    let mut check = || {
        ensure!(!guard.cancellation_requested(), "Git write cancelled");
        ensure!(
            interactive || started.elapsed() < Duration::from_secs(120),
            "Git write exceeded 120 seconds"
        );
        Ok(())
    };
    let prepared = (|| -> Result<Option<WritePrecondition>> {
        if matches!(intent.action, GitWriteAction::Commit { .. }) && intent.precondition.is_none() {
            return Ok(None);
        }
        let mut local = intent.repository.local_repository()?;
        let precondition = match intent.precondition.take() {
            Some(precondition) => {
                precondition.validate(
                    &mut local,
                    &intent.repository,
                    &intent.action,
                    &mut check,
                )?;
                precondition
            }
            None => WritePrecondition::capture(
                &mut local,
                &intent.repository,
                &intent.action,
                &mut check,
            )?,
        };
        if let Some((head, source_snapshots)) = intent
            .expected
            .lock()
            .expect("write expected-source lock")
            .as_ref()
        {
            precondition.validate_snapshots(head, source_snapshots)?;
        }
        Ok(Some(precondition))
    })();
    record_stage(operation, "validate", started);
    let precondition = match prepared {
        Ok(precondition) => precondition,
        Err(error) => {
            let mut outcome = intent.failure(
                WriteTargetState::Rejected,
                format!("write precondition rejected: {error:#}"),
            );
            outcome.failures.push(Arc::new(error));
            if !outcome.affected.is_empty() {
                match settle_paths(
                    &intent.repository,
                    SettlementScope::Paths(&outcome.affected),
                ) {
                    Ok(path) => outcome.settled = Some(path),
                    Err(error) => {
                        retain_settlement_failure(
                            &mut outcome,
                            "rejected write reconciliation failed",
                            error,
                        );
                    }
                }
                if let Err(error) = intent.repository.invalidate() {
                    retain_settlement_failure(
                        &mut outcome,
                        "rejected write invalidation failed",
                        error,
                    );
                }
            }
            leave_queue(guard, &outcome);
            return outcome;
        }
    };
    let intent = WriteExecution {
        intent: &intent,
        precondition,
    };

    let mut outcome = WriteOutcome {
        operation,
        target: Vec::new(),
        affected: intent.action.paths(),
        settled: None,
        settlement_diagnostic: None,
        failures: Vec::new(),
    };
    let executing = Instant::now();
    let mut stopped = false;
    let mut used_root = false;
    let groups = match (&intent.action, &intent.precondition) {
        (action @ GitWriteAction::Commit { .. }, None) => vec![WriteGroup::Single(action)],
        (_, Some(precondition)) => intent.action.write_groups(precondition),
        (_, None) => unreachable!("uncaptured write must be a message-only commit"),
    };
    for group in groups {
        let chunk: Vec<_> = match &group {
            WriteGroup::Bulk { target, .. } => target.iter().cloned().map(Some).collect(),
            WriteGroup::Patch { target, .. } => target
                .iter()
                .map(|target| Some(target.target.path.clone()))
                .collect(),
            WriteGroup::Single(action) => action.reported_targets(),
        };
        if stopped {
            outcome
                .target
                .extend(chunk.iter().cloned().map(|path| TargetOutcome {
                    path,
                    state: WriteTargetState::NotStarted,
                    exit_code: None,
                    diagnostic: None,
                }));
            continue;
        }
        let path: Vec<_> = chunk.iter().flatten().cloned().collect();
        let validated = match &group {
            WriteGroup::Single(GitWriteAction::CreateWorktree(create)) => {
                create.validate(&intent.repository.identity, &mut check)
            }
            // A restore revalidates its captured sources once it holds the index.
            WriteGroup::Single(GitWriteAction::RestoreBranchIndex(_)) => Ok(()),
            WriteGroup::Single(_) if path.is_empty() => Ok(()),
            WriteGroup::Single(_) => intent.precondition().validate_targets(
                &intent.repository,
                &path,
                ValidationScope::Target,
                &mut check,
            ),
            WriteGroup::Bulk { .. } | WriteGroup::Patch { .. } => {
                intent.precondition().validate_targets(
                    &intent.repository,
                    &path,
                    ValidationScope::Chunk,
                    &mut check,
                )
            }
        };
        if let Err(error) = validated {
            let error = Arc::new(error);
            outcome.failures.push(Arc::clone(&error));
            outcome
                .target
                .extend(
                    chunk
                        .iter()
                        .cloned()
                        .enumerate()
                        .map(|(index, path)| TargetOutcome {
                            path,
                            state: WriteTargetState::Rejected,
                            exit_code: None,
                            diagnostic: (index == 0)
                                .then(|| bounded_diagnostic(&format!("{error:#}"))),
                        }),
                );
            stopped = true;
            continue;
        }
        let result = match group {
            WriteGroup::Bulk { action, target } => {
                run_path_group(&intent, action, target, &mut check, &mut used_root)
            }
            WriteGroup::Patch { direction, target } => {
                run_patch_group(&intent, direction, &target, &mut check)
            }
            WriteGroup::Single(action) => run_single_write(&intent, action, &mut check),
        };
        let exit_code = result.as_ref().ok().and_then(|output| output.status.code());
        let (state, diagnostic) = match result {
            Ok(output) if output.status.success() => (WriteTargetState::Completed, None),
            Ok(output) => (
                WriteTargetState::OutcomeUnknown,
                Some(format!(
                    "Git exited {}: {}",
                    output.status,
                    String::from_utf8_lossy(&output.stderr)
                )),
            ),
            Err(error) => {
                let diagnostic = format!("{error:#}");
                outcome.failures.push(Arc::new(error));
                (WriteTargetState::OutcomeUnknown, Some(diagnostic))
            }
        };
        stopped = state != WriteTargetState::Completed;
        outcome
            .target
            .extend(chunk.iter().cloned().enumerate().map(|(index, path)| {
                TargetOutcome {
                    path,
                    state,
                    diagnostic: diagnostic
                        .as_ref()
                        .filter(|_| index == 0)
                        .map(|text| bounded_diagnostic(text)),
                    exit_code,
                }
            }));
    }

    record_stage(operation, "execute", executing);
    // Invalidate every possibly changed repository before releasing cooperative writer scopes.
    let invalidated = if intent.action.shared_refs() {
        intent
            .store()
            .invalidate_storage(&intent.repository.identity.storage)
            .map(|_| ())
    } else {
        intent.repository.invalidate().map(|_| ())
    };
    if let Err(error) = invalidated {
        retain_settlement_failure(&mut outcome, "invalidation failed", error);
    } else if !outcome.affected.is_empty() {
        let reading = Instant::now();
        let scope = match (used_root, stopped) {
            (true, false) => SettlementScope::ConfirmIndex,
            (true, true) => SettlementScope::Worktree,
            (false, _) => SettlementScope::Paths(&outcome.affected),
        };
        match settle_paths(&intent.repository, scope) {
            Ok(path) => outcome.settled = Some(path),
            Err(error) => {
                retain_settlement_failure(&mut outcome, "affected-path settlement failed", error);
            }
        }
        record_stage(operation, "settle", reading);
    }
    if let Some(handler) = &intent.settlement {
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| handler(&outcome)));
        match result {
            Ok(Ok(())) => {}
            Ok(Err(error)) => {
                retain_settlement_failure(&mut outcome, "native consumer settlement failed", error)
            }
            Err(_) => retain_settlement_failure(
                &mut outcome,
                "native consumer settlement panicked",
                crate::GitError::Rejected("native consumer settlement panicked".into()),
            ),
        }
    }
    leave_queue(guard, &outcome);
    outcome
}

/// Block later writes until reconciliation when the affected paths could not be read back.
fn leave_queue(guard: AdmissionGuard, outcome: &WriteOutcome) {
    if !outcome.affected.is_empty() && outcome.settled.is_none() {
        guard.finish_quarantined();
    } else {
        guard.finish();
    }
}

/// Record how long one stage of a write took.
fn record_stage(operation: OperationId, stage: &'static str, started: Instant) {
    tracing::info!(target: "forge::record", event_name = "git.write.stage",
        operation_id = operation.value(), stage,
        duration_ms = started.elapsed().as_secs_f64() * 1000.0);
}

/// Count each Git process that changes the repository, without its arguments or input.
fn record_command(operation: OperationId) {
    tracing::info!(target: "forge::record", event_name = "git.write.command",
        operation_id = operation.value());
}

pub(crate) fn git_command(repository: &RepositoryState) -> Result<Command> {
    let mut command = Command::new("git");
    command
        .args([
            "--no-pager",
            "--no-optional-locks",
            "--literal-pathspecs",
            "-C",
        ])
        .arg(
            repository
                .identity
                .worktree_root
                .as_ref()
                .context("write requires worktree root")?,
        )
        .args(["-c", "core.fsmonitor=false"]);
    Ok(command)
}

fn bounded_diagnostic(text: &str) -> String {
    if text.len() <= 2048 {
        return text.to_owned();
    }
    let notice = "\n[Diagnostic truncated]\n";
    let mut end = 1024;
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    let mut start = text.len() - (2048 - end - notice.len());
    while !text.is_char_boundary(start) {
        start += 1;
    }
    format!("{}{notice}{}", &text[..end], &text[start..])
}

fn retain_settlement_failure(outcome: &mut WriteOutcome, operation: &str, error: crate::GitError) {
    let error = Arc::new(error.context(operation));
    let diagnostic = format!("{error:#}");
    outcome.failures.push(error);
    outcome.settlement_diagnostic = Some(bounded_diagnostic(&match outcome
        .settlement_diagnostic
        .take()
    {
        Some(previous) => format!("{previous}\n{diagnostic}"),
        None => diagnostic,
    }));
}

/// Reports a path group whose targets already hold the requested state, so no process ran.
fn completed_without_command() -> std::process::Output {
    #[cfg(unix)]
    use std::os::unix::process::ExitStatusExt;
    #[cfg(windows)]
    use std::os::windows::process::ExitStatusExt;
    std::process::Output {
        status: std::process::ExitStatus::from_raw(0),
        stdout: Vec::new(),
        stderr: Vec::new(),
    }
}

fn run_path_group(
    intent: &WriteExecution<'_>,
    action: BulkAction,
    path: Vec<RepositoryPath>,
    check: &mut dyn FnMut() -> Result<()>,
    used_root: &mut bool,
) -> Result<std::process::Output> {
    let action = match action {
        BulkAction::DeleteUntracked => {
            for path in &path {
                check()?;
                let destination = crate::validate_path(
                    intent
                        .repository
                        .identity
                        .worktree_root
                        .as_ref()
                        .context("discard root missing")?,
                    path,
                )?;
                #[cfg(windows)]
                {
                    use std::os::windows::fs::FileTypeExt;
                    if std::fs::symlink_metadata(&destination)?
                        .file_type()
                        .is_symlink_dir()
                    {
                        std::fs::remove_dir(destination)
                            .context("delete captured directory link")?;
                        continue;
                    }
                }
                std::fs::remove_file(destination).context("delete captured untracked file")?;
            }
            return Ok(completed_without_command());
        }
        BulkAction::Git(action) => action,
    };
    let whole = matches!(
        intent.action,
        GitWriteAction::StageAll { .. } | GitWriteAction::UnstageAll { .. }
    ) && !intent.precondition().unborn()
        && {
            let selected: HashSet<_> = path.iter().collect();
            let current = crate::reader::StatusReader::worktree_paths(
                &intent.repository.local_repository()?,
                check,
            )?;
            current.path.iter().all(|record| {
                !matches!(record.state, crate::snapshot::PathState::Conflict { .. })
                    && (selected.contains(&record.path)
                        || if action == PathCommand::Stage {
                            !matches!(record.state, crate::snapshot::PathState::Untracked)
                                && record.unstaged == crate::snapshot::ChangeKind::Unchanged
                        } else {
                            record.staged == crate::snapshot::ChangeKind::Unchanged
                        })
            })
        };
    let selected = if !whole && action == PathCommand::Stage {
        precondition::stageable_paths(&intent.repository, &path, check)?
    } else {
        path
    };
    if selected.is_empty() {
        return Ok(completed_without_command());
    }
    let mut command = git_command(&intent.repository)?;
    match action {
        PathCommand::Stage => {
            command.arg("add");
        }
        PathCommand::Unstage if intent.precondition().unborn() => {
            command.args(["rm", "--cached", "-f"]);
        }
        PathCommand::Unstage => {
            command.args(["reset", "--quiet", "HEAD"]);
        }
        PathCommand::DiscardIndex => {
            command.args(["restore", "--worktree"]);
        }
        PathCommand::DiscardHead if intent.precondition().unborn() => {
            command.args(["rm", "-f"]);
        }
        PathCommand::DiscardHead => {
            command.args(["restore", "--source=HEAD", "--staged", "--worktree"]);
        }
    }
    let mut input = Vec::new();
    if whole {
        *used_root = true;
        if action == PathCommand::Stage {
            command.arg("-A");
        }
        command.args(["--", "."]);
    } else {
        command.args(["--pathspec-from-file=-", "--pathspec-file-nul"]);
        for path in &selected {
            input.extend_from_slice(path.raw());
            input.push(0);
        }
    }
    record_command(intent.operation());
    progress_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 64 * 1024,
            timeout: Duration::from_secs(120),
        },
        (!whole).then_some(input.as_slice()),
        intent.progress.as_ref(),
        check,
    )
}

fn run_patch_group(
    intent: &WriteExecution<'_>,
    direction: PatchDirection,
    target: &[PatchCapture<'_>],
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<std::process::Output> {
    let mut input = Vec::new();
    for capture in target.iter() {
        check()?;
        let patch = encode_patch(capture.target, capture.before_exists, capture.after_exists)?;
        input.extend_from_slice(&patch);
    }
    let mut command = git_command(&intent.repository)?;
    command.args(["apply", "--unidiff-zero", "--whitespace=nowarn"]);
    match direction {
        PatchDirection::Index { .. } => {
            command.arg("--cached");
        }
        PatchDirection::Unstage => {
            command.args(["--cached", "--reverse"]);
        }
        PatchDirection::DiscardStaged => unreachable!("a staged discard runs alone"),
        PatchDirection::Discard => {
            command.arg("--reverse");
        }
    }
    command.arg("-");
    record_command(intent.operation());
    progress_command(
        &mut command,
        CommandLimits {
            stderr_bytes: 64 * 1024,
            timeout: Duration::from_secs(120),
        },
        Some(&input),
        intent.progress.as_ref(),
        check,
    )
}

fn run_single_write(
    intent: &WriteExecution<'_>,
    action: &GitWriteAction,
    check: &mut (impl Fn() -> Result<()> + Sync),
) -> Result<std::process::Output> {
    check()?;
    let mut command = git_command(&intent.repository)?;
    let mut input = None;
    match action {
        GitWriteAction::RestoreBranchIndex(action) => {
            restore_index::run(
                &intent.repository,
                action,
                |local, check| {
                    intent
                        .precondition()
                        .validate(local, &intent.repository, &intent.action, check)
                },
                check,
            )?;
            return Ok(completed_without_command());
        }
        GitWriteAction::Stash(action) => {
            let paths = action.paths();
            record_command(intent.operation());
            return crate::stash::transfer::run(
                &intent.repository,
                action,
                |check| {
                    intent.precondition().validate_targets(
                        &intent.repository,
                        &paths,
                        ValidationScope::Chunk,
                        check,
                    )
                },
                check,
            );
        }
        GitWriteAction::Patch {
            direction: PatchDirection::DiscardStaged,
            target,
        } => return discard_staged_patch(intent, target, check),
        GitWriteAction::DiscardCombined { staged, unstaged } => {
            return compound::discard(intent, staged, unstaged, check);
        }
        GitWriteAction::UpdateRepositoryConfig {
            expected,
            replacement,
        } => {
            return config::replace(
                &intent.repository,
                expected,
                replacement,
                intent.operation(),
                check,
            );
        }
        GitWriteAction::CreateBranch { name } => {
            command.args(["switch", "-c", name]);
        }
        GitWriteAction::CreateWorktree(create) => {
            use crate::worktree::BranchMode;
            command.args(["worktree", "add"]);
            let target = match create.mode {
                BranchMode::Local => &create.branch,
                BranchMode::Remote => {
                    command.args(["--track", "-b", &create.branch]);
                    &create.base.reference
                }
                BranchMode::New => {
                    command.args(["--no-track", "-b", &create.branch]);
                    &create.base.commit
                }
            };
            command
                .arg("--")
                .arg(create.root.join(&create.branch))
                .arg(target);
        }
        GitWriteAction::DeleteBranch(delete) => {
            delete.prepare(&intent.repository, &mut command, check)?;
        }
        GitWriteAction::RemoveWorktree(remove) => {
            remove.prepare(&intent.repository, &mut command, check)?;
        }
        GitWriteAction::CopyWorktreePaths(copy) => {
            copy.execute(&intent.repository.identity, check)?;
            return Ok(completed_without_command());
        }
        GitWriteAction::Commit { message } => {
            command
                .args(["commit", "--file=-", "--edit"])
                .env("GIT_EDITOR", ":");
            input = Some(message.as_bytes().to_vec());
        }
        GitWriteAction::CommitWithEditor {
            command: editor,
            amend,
        } => {
            command.arg("commit");
            if *amend {
                command.args(["--amend", "--only"]);
            }
            command
                .env("GIT_EDITOR", editor)
                .env("GIT_SEQUENCE_EDITOR", editor);
        }
        GitWriteAction::Push => {
            command.args(["push", "--progress"]);
        }
        GitWriteAction::PublishBranch { name, .. } => {
            command.args(["push", "--progress"]);
            if !intent.precondition().has_publish_upstream() {
                command.args(["-u", "origin", name]);
            }
        }
        GitWriteAction::Pull => {
            command.args(["pull", "--progress"]);
        }
        GitWriteAction::Batch { .. }
        | GitWriteAction::Stage { .. }
        | GitWriteAction::Unstage { .. }
        | GitWriteAction::StageAll { .. }
        | GitWriteAction::UnstageAll { .. }
        | GitWriteAction::Discard { .. }
        | GitWriteAction::Patch { .. } => unreachable!("path writes run in groups"),
    }
    let limits = CommandLimits {
        stderr_bytes: 64 * 1024,
        timeout: if matches!(action, GitWriteAction::CommitWithEditor { .. }) {
            Duration::MAX
        } else {
            Duration::from_secs(120)
        },
    };
    let run = if matches!(
        action,
        GitWriteAction::Commit { .. } | GitWriteAction::CommitWithEditor { .. }
    ) {
        diagnostic_command
    } else {
        progress_command
    };
    record_command(intent.operation());
    run(
        &mut command,
        limits,
        input.as_deref(),
        intent.progress.as_ref(),
        check,
    )
}

fn discard_staged_patch(
    intent: &WriteExecution<'_>,
    target: &PatchTarget,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<std::process::Output> {
    let (before_exists, after_exists) = intent
        .precondition()
        .patch_presence(&target.path, PatchDirection::DiscardStaged);
    let patch = encode_patch(target, before_exists, after_exists)?;
    let mut collected = run_reverse_patch(
        intent,
        &patch,
        ReversePatchStep::CheckIndex,
        64 * 1024,
        check,
    )?;
    for step in [
        ReversePatchStep::CheckWorktree,
        ReversePatchStep::ApplyIndex,
        ReversePatchStep::ApplyWorktree,
    ] {
        if !collected.status.success() {
            return Ok(collected);
        }
        let output = run_reverse_patch(
            intent,
            &patch,
            step,
            64 * 1024 - collected.stderr.len(),
            check,
        )?;
        collected.status = output.status;
        collected.stdout.extend(output.stdout);
        collected.stderr.extend(output.stderr);
    }
    Ok(collected)
}

fn run_reverse_patch(
    intent: &WriteExecution<'_>,
    patch: &[u8],
    step: ReversePatchStep,
    stderr_bytes: usize,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<std::process::Output> {
    check()?;
    let mut command = git_command(&intent.repository)?;
    command.args([
        "apply",
        "--reverse",
        "--unidiff-zero",
        "--whitespace=nowarn",
    ]);
    match step {
        ReversePatchStep::CheckIndex => {
            command.args(["--cached", "--check"]);
        }
        ReversePatchStep::CheckWorktree => {
            command.arg("--check");
        }
        ReversePatchStep::ApplyIndex => {
            command.arg("--cached");
        }
        ReversePatchStep::ApplyWorktree => {}
    }
    command.arg("-");
    record_command(intent.operation());
    progress_command(
        &mut command,
        CommandLimits {
            stderr_bytes,
            timeout: Duration::from_secs(120),
        },
        Some(patch),
        intent.progress.as_ref(),
        check,
    )
}

fn validate_patch_selection(target: &PatchTarget, direction: PatchDirection) -> Result<()> {
    let (old, new) = (target.source.old(), target.source.new_side());
    ensure!(
        !target.edit.is_empty() && old.identity() != new.identity(),
        "patch contains no changes"
    );
    let baseline = match direction {
        PatchDirection::Index { .. } => old,
        PatchDirection::Unstage | PatchDirection::Discard | PatchDirection::DiscardStaged => new,
    };
    if target.edit.before().identity() != baseline.identity() {
        return Err(forge_diff::edit::EditError::DifferentSource.into());
    }
    Ok(())
}

fn encode_patch(target: &PatchTarget, before_exists: bool, after_exists: bool) -> Result<Vec<u8>> {
    let before = target.edit.before().clone();
    let after = target.edit.apply()?.after().clone();
    let source = if before.identity() == target.source.old().identity() {
        DocumentPair::Both(before, after)
    } else {
        DocumentPair::Both(after, before)
    };
    let analysis = source.exact();
    let before_exists = before_exists || !analysis.source().old().bytes().is_empty();
    let after_exists = after_exists || !analysis.source().new_side().bytes().is_empty();
    let mut output = Vec::new();
    output.extend_from_slice(b"--- ");
    if before_exists {
        write_path(b"a/", target.path.raw(), &mut output)?;
    } else {
        output.extend_from_slice(b"/dev/null");
    }
    output.extend_from_slice(b"\n+++ ");
    if after_exists {
        write_path(b"b/", target.path.raw(), &mut output)?;
    } else {
        output.extend_from_slice(b"/dev/null");
    }
    output.push(b'\n');
    for hunk in analysis.hunks() {
        writeln!(
            output,
            "@@ -{},{} +{},{} @@",
            hunk.old_lines.start + usize::from(!hunk.old_lines.is_empty()),
            hunk.old_lines.len(),
            hunk.new_lines.start + usize::from(!hunk.new_lines.is_empty()),
            hunk.new_lines.len()
        )?;
        output.extend_from_slice(&analysis.patch(&[hunk.id])?.bytes);
    }
    Ok(output)
}

fn write_path(prefix: &[u8], path: &[u8], output: &mut Vec<u8>) -> Result<()> {
    output.push(b'"');
    for byte in prefix.iter().chain(path) {
        match byte {
            b'"' | b'\\' => {
                output.push(b'\\');
                output.push(*byte);
            }
            32..=126 => output.push(*byte),
            _ => write!(output, "\\{byte:03o}")?,
        }
    }
    output.push(b'"');
    Ok(())
}

fn settle_paths(
    repository: &RepositoryState,
    scope: SettlementScope<'_>,
) -> Result<WriteSettlement> {
    let started = Instant::now();
    let generation = repository.generation();
    let mut check = || {
        ensure!(
            started.elapsed() < Duration::from_secs(30),
            "settlement exceeded 30 seconds"
        );
        Ok(())
    };
    let local = repository.local_repository()?;
    let head = crate::snapshot::read_head(&local)?;
    let index = crate::snapshot::read_index_stamp(&repository.identity.index, &mut check)?;
    let mut observe =
        || crate::snapshot::collect_affected(&local, &repository.identity, scope, &mut check);
    let collected = observe().or_else(|_| observe())?;
    ensure!(
        collected.head == head && collected.index == index,
        "repository changed during settlement"
    );
    ensure!(
        generation == repository.generation(),
        "affected-path settlement was invalidated"
    );
    Ok(WriteSettlement {
        generation,
        head,
        path: collected.path,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_diff::{RawHunkId, edit::EditDirection};
    use forge_syntax::source::{Representation, SourceVersion};

    /// Combine the first and last changes of three, leaving the middle one out.
    fn combined_patch(direction: EditDirection) -> String {
        let source = |text: &str| {
            SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap()
        };
        let source = DocumentPair::Both(
            source("apple\nbasil\ncarrot\ndill\nendive\n"),
            source("apricot\nbasil\nchard\nchive\ndill\nendive\nfennel\n"),
        );
        let analysis = source.clone().exact();
        let [first, _, last] = analysis.hunks() else {
            panic!("expected three changes");
        };
        let capture =
            |hunk: RawHunkId| EditSelection::capture(&analysis, &[hunk], direction).unwrap();
        let target = PatchTarget {
            path: RepositoryPath::new(b"garden.txt".to_vec()).unwrap(),
            source,
            edit: Box::new(capture(last.id).combine(capture(first.id)).unwrap()),
        };
        String::from_utf8(encode_patch(&target, true, true).unwrap()).unwrap()
    }

    #[test]
    fn combined_edits_keep_exact_patch_bytes_in_both_directions() {
        let patch = |insertion: &str| {
            format!(
                "--- \"a/garden.txt\"\n+++ \"b/garden.txt\"\n\
                 @@ -1,1 +1,1 @@\n-apple\n+apricot\n{insertion}\n+fennel\n"
            )
        };
        assert_eq!(
            combined_patch(EditDirection::Forward),
            patch("@@ -5,0 +6,1 @@")
        );
        // A reverse edit starts from the new side, which keeps the unselected middle change.
        assert_eq!(
            combined_patch(EditDirection::Reverse),
            patch("@@ -6,0 +7,1 @@")
        );
    }
}
