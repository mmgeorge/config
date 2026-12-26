//! Undo exchanges: stop the turn, restore files, rewind the provider, then save the history.

use std::{path::PathBuf, sync::Arc, time::Duration};

use forge_git::store::RepositoryStore;
use forge_history::exchange_summary::record::CompletedExchangeSummary;
use tokio::sync::OwnedRwLockWriteGuard;

use super::{
    Exchange, HistoryDisposition, Session,
    command::{CommandError, CommandOutcome},
    exchange::undo::ThreadRewind,
    failure::{OperationError, StopError},
    services::SessionServices,
    turn_command::CommandResult,
    turn_stop::{CommandPermit, StopPurpose, StopSteps, stop_turn},
    updates::SessionUpdate,
};
use crate::error::{Context, Result};
use crate::history::objects::ObjectStore;
use crate::history::{ExchangeCheckpointRole, HistoryStore};
use crate::session::checkpoints::{
    CheckpointRecord, GitCheckpoint, RestoreJournal, RestorePreview, RestoreState,
    RunningRestoreClaim,
};
use crate::session::rollback::{
    PreparedRollbackToken, RestoreRevision, RollbackCommand, RollbackError, RollbackOutcome,
    RollbackSelection, require_workspace_checkpoints, rewind_target,
};
use crate::session::timeline::SessionTimeline;
use crate::workspace::WorkspaceKind;

mod edit_range;

const LOCK_LIMIT: Duration = Duration::from_secs(60);
const WORK_LIMIT: Duration = Duration::from_secs(60);

/// Undo or preview an earlier exchange. A preview of a finished restore leaves the turn running.
pub(super) async fn roll_back(
    steps: &StopSteps,
    command: RollbackCommand,
    permit: CommandPermit,
) -> CommandResult {
    // Keep other work out until this job returns. A caller that gives up ends the job before the
    // session saves its result, but the session starts no provider work until that save finishes.
    let _locks = if command.requires_collection() {
        stop_turn(steps, StopPurpose::Cancel, permit, None).await?;
        (None, Some(lock_provider(steps).await?))
    } else {
        let permit = tokio::time::timeout(LOCK_LIMIT, permit.acquire()).await;
        (permit.map_err(|_| busy())??, None)
    };
    let job = steps.apply(move |scope| {
        scope.limit_work(WORK_LIMIT, || StopError::Overdue.into());
        Ok(scope.live.rollback_job(&command))
    });
    let result = match job.await? {
        Ok(job) => {
            let mut work = Some(job.run().await);
            // Files or the provider can already have changed, so save even without a caller.
            steps
                .record(
                    move |live, services| {
                        let work = work.take().expect("a rollback is saved once");
                        Ok(finish(live, services, *work))
                    },
                    unsaved_rollback,
                )
                .await?
        }
        Err(error) => Err(error),
    };
    Ok(result
        .map(CommandOutcome::Rollback)
        .map_err(CommandError::Rollback))
}

/// Wait until no other work uses the provider, then keep that work out.
async fn lock_provider(steps: &StopSteps) -> Result<OwnedRwLockWriteGuard<()>, OperationError> {
    let lane = steps.apply(|scope| {
        scope.remove_limit();
        Ok(scope.services.provider.lane.clone())
    });
    let provider = tokio::time::timeout(LOCK_LIMIT, lane.await?.write_owned());
    provider.await.map_err(|_| busy())
}

/// Get the failure to block the session with if it left the provider and history out of step.
fn unsaved_rollback(
    result: &std::result::Result<RollbackOutcome, RollbackError>,
) -> Option<crate::HarnessError> {
    match result {
        Err(error @ RollbackError::RecoveryRequired) => Some(error.clone().into()),
        _ => None,
    }
}

/// Save the rollback. The restore journal keeps a failed one available for recovery.
fn finish(
    live: &mut Session,
    services: &SessionServices,
    work: RollbackJobResult,
) -> (
    std::result::Result<RollbackOutcome, RollbackError>,
    Vec<SessionUpdate>,
) {
    let result = live.finish_rollback(work);
    // Discard context reads that started before the rewind.
    services.provider.replace(live.provider_handle());
    match result {
        Ok((outcome, updates)) => (Ok(outcome), updates),
        Err(error) => {
            tracing::error!(%error, "rollback did not finish");
            (Err(error), Vec::new())
        }
    }
}

fn busy() -> OperationError {
    StopError::Rejected(CommandError::ProviderBusy).into()
}

/// Carry the job result and the resources the session must hold while applying it.
pub(super) type RollbackJobResult = std::result::Result<RollbackUpdate, RollbackFailure>;

/// A preview, provider rewind, or file restore for the session to finish.
pub(super) enum RollbackUpdate {
    Preview {
        preview: RestorePreview,
        restore_revision: Option<RestoreRevision>,
    },
    Rewound(Box<ThreadRewind>),
    RestoredFiles {
        journal: RestoreJournal,
        rewind: Option<Box<ThreadRewind>>,
        claim: RunningRestoreClaim,
    },
}

enum RollbackWork {
    Preview(Box<RestoreRange>),
    Reverse {
        journal: Box<RestoreJournal>,
        revision: RestoreRevision,
    },
    Rewind(Box<ThreadRewind>),
    Restore(Box<RestoreFiles>),
}

/// Run rollback work without retaining the session lock.
pub(super) struct RollbackJob {
    objects: ObjectStore,
    repositories: Arc<RepositoryStore>,
    work: RollbackWork,
}

impl RollbackJob {
    /// Restore files before rewinding the provider and retain the claim for the session.
    pub(super) async fn run(self) -> Box<RollbackJobResult> {
        let result = match self.work {
            RollbackWork::Preview(range) => Self::preview(self.objects, *range)
                .await
                .map_err(RollbackFailure::from),
            RollbackWork::Reverse { journal, revision } => {
                Self::reverse(self.objects, *journal, revision)
                    .await
                    .map_err(RollbackFailure::from)
            }
            RollbackWork::Rewind(mut rewind) => match rewind.run().await {
                Ok(()) => Ok(RollbackUpdate::Rewound(rewind)),
                Err(error) => Err(RollbackFailure {
                    error: rewind_error(&error),
                    _rewind: Some(rewind),
                    _claim: None,
                }),
            },
            RollbackWork::Restore(files) => files.run(self.objects, self.repositories).await,
        };
        Box::new(result)
    }

    async fn preview(
        objects: ObjectStore,
        range: RestoreRange,
    ) -> std::result::Result<RollbackUpdate, RollbackError> {
        let preview = tokio::task::spawn_blocking(move || {
            let RestoreRange {
                workspace,
                repository_id,
                expected,
                target,
                exchanges,
                summaries,
            } = range;
            let mut preview = RestorePreview::prepare_in_repository(
                &objects,
                &workspace,
                &expected,
                &target,
                repository_id,
            )
            .map_err(|error| preview_step_failure("preparing the restore preview", &error))?;
            preview.exchange_ids = exchanges;
            edit_range::warn(&mut preview, &objects, &target, &expected, summaries);
            preview
                .save(&objects)
                .map_err(|error| preview_step_failure("saving the restore preview", &error))?;
            Ok::<_, RollbackError>(preview)
        })
        .await
        .map_err(|error| {
            preview_worker_failure("collecting the restore preview worker", error)
        })??;
        Ok(RollbackUpdate::Preview {
            preview,
            restore_revision: None,
        })
    }

    async fn reverse(
        objects: ObjectStore,
        journal: RestoreJournal,
        revision: RestoreRevision,
    ) -> std::result::Result<RollbackUpdate, RollbackError> {
        let preview = tokio::task::spawn_blocking(move || {
            let preview = journal.reverse(&objects).map_err(|error| {
                preview_step_failure("preparing the reverse restore preview", &error)
            })?;
            preview.save(&objects).map_err(|error| {
                preview_step_failure("saving the reverse restore preview", &error)
            })?;
            Ok::<_, RollbackError>(preview)
        })
        .await
        .map_err(|error| {
            preview_worker_failure("collecting the reverse restore preview worker", error)
        })??;
        Ok(RollbackUpdate::Preview {
            preview,
            restore_revision: Some(revision),
        })
    }
}

/// Keep the restore claim and rewind handles alive until the session receives the error.
pub(super) struct RollbackFailure {
    error: RollbackError,
    _rewind: Option<Box<ThreadRewind>>,
    _claim: Option<RunningRestoreClaim>,
}

impl From<RollbackError> for RollbackFailure {
    fn from(error: RollbackError) -> Self {
        Self {
            error,
            _rewind: None,
            _claim: None,
        }
    }
}

struct RestoreRange {
    workspace: PathBuf,
    repository_id: String,
    expected: CheckpointRecord,
    target: CheckpointRecord,
    exchanges: Vec<String>,
    summaries: Vec<Option<CompletedExchangeSummary>>,
}

struct RestoreFiles {
    preview: RestorePreview,
    resume: bool,
    rewind: Option<Box<ThreadRewind>>,
    claim: RunningRestoreClaim,
}

impl RestoreFiles {
    async fn run(
        self,
        objects: ObjectStore,
        repositories: Arc<RepositoryStore>,
    ) -> RollbackJobResult {
        let Self {
            preview,
            resume,
            mut rewind,
            claim,
        } = self;
        let result = async {
            let journal = GitCheckpoint::new(&preview.workspace)
                .apply_preview(repositories, objects, preview, resume)
                .await
                .map_err(|error| RollbackError::RestoreIncomplete {
                    cause: crate::error::display_error_chain(&error),
                })?;
            if let Some(rewind) = &mut rewind {
                rewind
                    .run()
                    .await
                    .map_err(|error| RollbackError::ThreadNotRewound {
                        cause: format!("{error:#}"),
                    })?;
            }
            Ok(journal)
        }
        .await;
        match result {
            Ok(journal) => Ok(RollbackUpdate::RestoredFiles {
                journal,
                rewind,
                claim,
            }),
            Err(error) => Err(RollbackFailure {
                error,
                _rewind: rewind,
                _claim: Some(claim),
            }),
        }
    }
}

impl Session {
    /// Validate the selected history and reserve a job after the active turn has stopped.
    pub(super) fn rollback_job(
        &mut self,
        command: &RollbackCommand,
    ) -> std::result::Result<RollbackJob, RollbackError> {
        let work = match command {
            RollbackCommand::Prepare(selection) => {
                let (history, _) = self.rollback_history(selection)?;
                let range = self.restore_range(&selection.exchange_id, &history)?;
                RollbackWork::Preview(Box::new(range))
            }
            RollbackCommand::Apply(PreparedRollbackToken::Thread { selection }) => {
                self.rollback_history(selection)?;
                let rewind = self
                    .prepare_thread_rewind(
                        &selection.exchange_id,
                        &selection.latest_exchange_id,
                        false,
                    )
                    .map_err(|error| RollbackError::Unsupported {
                        reason: crate::error::display_error_chain(&error),
                    })?;
                RollbackWork::Rewind(Box::new(rewind))
            }
            RollbackCommand::Apply(token @ PreparedRollbackToken::Workspace { .. }) => {
                let preview = self.selected_restore_preview(token)?;
                RollbackWork::Restore(Box::new(self.restore_files(preview, false)?))
            }
            RollbackCommand::ResumeRestore(revision) => {
                let journal = self.restore_journal()?;
                revision.validate(&journal)?;
                if journal.state == RestoreState::Complete {
                    return Err(RollbackError::SelectionChanged);
                }
                RollbackWork::Restore(Box::new(self.restore_files(journal.preview, true)?))
            }
            RollbackCommand::PrepareUndoRestore(revision) => {
                let journal = self.restore_journal()?;
                revision.validate(&journal)?;
                if !crate::workspace::same(&journal.preview.workspace, &self.info.workspace) {
                    return Err(RollbackError::SelectionChanged);
                }
                RollbackWork::Reverse {
                    journal: Box::new(journal),
                    revision: revision.clone(),
                }
            }
        };
        Ok(RollbackJob {
            objects: self.store.objects.clone(),
            repositories: self.runtime.repositories.clone(),
            work,
        })
    }

    /// Record the rewind and close the restore journal before releasing the restore claim.
    pub(super) fn finish_rollback(
        &mut self,
        result: RollbackJobResult,
    ) -> std::result::Result<(RollbackOutcome, Vec<SessionUpdate>), RollbackError> {
        let (rewind, files) = match result.map_err(|failure| failure.error)? {
            RollbackUpdate::Preview {
                preview,
                restore_revision,
            } => {
                if let Some(revision) = restore_revision {
                    revision.validate(&self.restore_journal()?)?;
                }
                return Ok((
                    RollbackOutcome::Prepared {
                        token: self.rollback_token(&preview.id)?,
                        files: preview.path.len(),
                        warnings: preview.warning,
                    },
                    Vec::new(),
                ));
            }
            RollbackUpdate::Rewound(rewind) => (Some(rewind), None),
            RollbackUpdate::RestoredFiles {
                rewind,
                journal,
                claim,
            } => (rewind, Some((journal, claim))),
        };
        let events = match rewind {
            Some(rewind) => self
                .apply_thread_rewind(*rewind)
                .map_err(|_| RollbackError::RecoveryRequired)?,
            None => Vec::new(),
        };
        if let Some((mut journal, _claim)) = files {
            journal.state = RestoreState::Complete;
            journal
                .save(&self.store.objects)
                .map_err(|_| RollbackError::RecoveryRequired)?;
        }
        Ok((RollbackOutcome::Restored, events))
    }

    fn restore_files(
        &mut self,
        preview: RestorePreview,
        resume: bool,
    ) -> std::result::Result<RestoreFiles, RollbackError> {
        let rewind = self.rollback_preview_rewind(&preview)?.map(Box::new);
        // Claim the journal before the worker can write it or change any files.
        let claim = RunningRestoreClaim::hold(&self.store.objects, &self.info.id);
        Ok(RestoreFiles {
            preview,
            resume,
            rewind,
            claim,
        })
    }

    fn restore_range(
        &self,
        exchange_id: &str,
        history: &[Exchange],
    ) -> std::result::Result<RestoreRange, RollbackError> {
        self.require_restore_recovered()
            .map_err(|_| RollbackError::RecoveryRequired)?;
        let id = self
            .store
            .checkpoint_exchange_id(&self.info.id, exchange_id)
            .map_err(|error| preview_step_failure("finding the checkpoint owner", &error))?;
        let position = history
            .iter()
            .position(|exchange| exchange.id == id)
            .ok_or(RollbackError::SelectionChanged)?;
        if history[position].disposition() != HistoryDisposition::Current {
            return Err(RollbackError::SelectionChanged);
        }
        require_workspace_checkpoints(&history[position..])?;
        if !history[position..].iter().all(Exchange::is_finished) {
            return Err(RollbackError::SelectionChanged);
        }
        let exchanges: Vec<_> = history[position..]
            .iter()
            .map(|exchange| exchange.id.clone())
            .collect();
        self.store
            .require_settled_exchange_tree(&self.info.id, &exchanges)
            .map_err(|error| preview_step_failure("checking descendant settlement", &error))?;
        // Applying rewinds the conversation after restoring files, so a rewind known to be
        // impossible refuses the preview before the user confirms any restore.
        rewind_target(
            history,
            position,
            &self
                .rewind_provider()
                .map_err(|error| preview_step_failure("resolving the rewind provider", &error))?,
        )?;
        let (expected_exchange, expected_role) = history
            .iter()
            .rev()
            .find_map(|exchange| match exchange.disposition() {
                HistoryDisposition::Current => exchange
                    .checkpoint_after
                    .as_ref()
                    .map(|_| (exchange, ExchangeCheckpointRole::Closing)),
                HistoryDisposition::RolledBack => exchange
                    .checkpoint_before
                    .as_ref()
                    .map(|_| (exchange, ExchangeCheckpointRole::Initial)),
                HistoryDisposition::Superseded => None,
            })
            .ok_or(RollbackError::PreviewUnavailable)?;
        let expected = self
            .store
            .load_exchange_checkpoint(expected_exchange, expected_role)
            .map_err(|error| preview_step_failure("loading the expected checkpoint", &error))?
            .ok_or(RollbackError::PreviewUnavailable)?;
        let (target_exchange, target_role) = history[..position]
            .iter()
            .rev()
            .find(|exchange| exchange.disposition() == HistoryDisposition::Current)
            .map_or(
                (&history[position], ExchangeCheckpointRole::Initial),
                |exchange| (exchange, ExchangeCheckpointRole::Closing),
            );
        if matches!(target_role, ExchangeCheckpointRole::Closing) {
            require_workspace_checkpoints(std::slice::from_ref(target_exchange))?;
        }
        let target = self
            .store
            .load_exchange_checkpoint(target_exchange, target_role)
            .map_err(|error| preview_step_failure("loading the target checkpoint", &error))?
            .ok_or(RollbackError::PreviewUnavailable)?;
        if expected.session_id != self.info.id || target.session_id != self.info.id {
            return Err(RollbackError::SelectionChanged);
        }
        let WorkspaceKind::Git(workspace) = &self.runtime.workspace_kind else {
            return Err(RollbackError::PreviewUnavailable);
        };
        let repository_id = self
            .store
            .rollback_repository(
                workspace,
                history[position..]
                    .iter()
                    .filter(|exchange| exchange.disposition() == HistoryDisposition::Current)
                    .chain([expected_exchange, target_exchange]),
            )
            .map_err(|error| preview_step_failure("validating restore origins", &error))?;
        Ok(RestoreRange {
            summaries: history[position..]
                .iter()
                .filter(|exchange| exchange.disposition() == HistoryDisposition::Current)
                .map(|exchange| {
                    self.store
                        .rollback_edit_summary(&self.info.id, &exchange.id)
                })
                .collect(),
            workspace: workspace.clone(),
            repository_id,
            expected,
            target,
            exchanges,
        })
    }

    fn restore_journal(&self) -> std::result::Result<RestoreJournal, RollbackError> {
        RestoreJournal::load(&self.store.objects, &self.info.id)
            .map_err(|_| RollbackError::SelectionUnavailable)?
            .ok_or(RollbackError::JournalMissing)
    }

    /// Select a native rewind when the preview still has exchanges to remove.
    fn rollback_preview_rewind(
        &mut self,
        preview: &RestorePreview,
    ) -> std::result::Result<Option<ThreadRewind>, RollbackError> {
        if !crate::workspace::same(&preview.workspace, &self.info.workspace) {
            return Err(RollbackError::SelectionChanged);
        }
        let Some(first) = preview.exchange_ids.first() else {
            return Ok(None);
        };
        let history = self
            .store
            .list_exchange(&self.info.id)
            .map_err(|_| RollbackError::SelectionUnavailable)?;
        let position = history
            .iter()
            .position(|exchange| &exchange.id == first)
            .ok_or(RollbackError::SelectionChanged)?;
        if history[position].disposition() == HistoryDisposition::RolledBack {
            if !preview.exchange_ids.iter().enumerate().all(|(index, id)| {
                history.iter().any(|exchange| {
                    &exchange.id == id
                        && exchange.disposition()
                            == if index == 0 {
                                HistoryDisposition::RolledBack
                            } else {
                                HistoryDisposition::Superseded
                            }
                })
            }) {
                return Err(RollbackError::SelectionChanged);
            }
            return Ok(None);
        }
        if !history[position..]
            .iter()
            .map(|exchange| &exchange.id)
            .eq(preview.exchange_ids.iter())
        {
            return Err(RollbackError::SelectionChanged);
        }
        let latest = history
            .last()
            .ok_or(RollbackError::SelectionChanged)?
            .id
            .clone();
        self.prepare_thread_rewind(first, &latest, true)
            .map(Some)
            .map_err(|error| RollbackError::Unsupported {
                reason: crate::error::display_error_chain(&error),
            })
    }
}

/// Carry the cause through rollback's serializable failure boundary.
fn preview_step_failure(
    operation: &str,
    error: &(dyn std::error::Error + 'static),
) -> RollbackError {
    RollbackError::PreviewStepFailed {
        operation: operation.to_owned(),
        cause: crate::error::display_error_chain(error),
    }
}

/// Report why collection failed without forwarding the worker's panic payload.
fn preview_worker_failure(operation: &str, error: tokio::task::JoinError) -> RollbackError {
    let cause = if error.is_cancelled() {
        "worker was cancelled"
    } else {
        "worker panicked"
    };
    RollbackError::PreviewStepFailed {
        operation: operation.to_owned(),
        cause: cause.to_owned(),
    }
}

impl Session {
    /// Capture the retained preview selected by a transport request.
    pub(crate) fn rollback_token(
        &self,
        preview_id: &str,
    ) -> std::result::Result<PreparedRollbackToken, RollbackError> {
        let preview = RestorePreview::load(&self.store.objects, &self.info.id, preview_id)
            .map_err(|_| RollbackError::SelectionUnavailable)?;
        let mut token = PreparedRollbackToken::capture(&preview)?;
        if let Some(original) = &preview.recovery_of {
            let revision = self.restore_revision()?;
            if &revision.preview_id != original {
                return Err(RollbackError::SelectionChanged);
            }
            if let PreparedRollbackToken::Workspace { recovery, .. } = &mut token {
                *recovery = Some(revision);
            }
        }
        Ok(token)
    }

    /// Capture the interrupted restore selected by the editor.
    pub(crate) fn restore_revision(&self) -> std::result::Result<RestoreRevision, RollbackError> {
        RestoreRevision::capture(&self.restore_journal()?)
    }

    /// Pin the rollback selection before queuing the command.
    pub(crate) fn capture_rollback(
        &self,
        command: &RollbackCommand,
    ) -> std::result::Result<RollbackCommand, RollbackError> {
        let mut captured = command.clone();
        match &mut captured {
            RollbackCommand::Prepare(selection)
            | RollbackCommand::Apply(PreparedRollbackToken::Thread { selection }) => {
                let (_, digest) = self.rollback_history(selection)?;
                selection.history_digest = Some(digest);
            }
            RollbackCommand::Apply(token @ PreparedRollbackToken::Workspace { .. }) => {
                self.selected_restore_preview(token)?;
            }
            RollbackCommand::ResumeRestore(revision)
            | RollbackCommand::PrepareUndoRestore(revision) => {
                revision.validate(&self.restore_journal()?)?;
            }
        }
        Ok(captured)
    }

    fn rollback_history(
        &self,
        selection: &RollbackSelection,
    ) -> std::result::Result<(Vec<Exchange>, String), RollbackError> {
        let history = self
            .store
            .list_exchange(&self.info.id)
            .map_err(|_| RollbackError::SelectionUnavailable)?;
        if !history
            .last()
            .is_some_and(|exchange| exchange.id == selection.latest_exchange_id)
        {
            return Err(RollbackError::SelectionChanged);
        }
        let digest = selection.checked_history_digest(&history)?;
        Ok((history, digest))
    }

    fn selected_restore_preview(
        &self,
        token: &PreparedRollbackToken,
    ) -> std::result::Result<RestorePreview, RollbackError> {
        let PreparedRollbackToken::Workspace {
            preview_id,
            recovery,
            ..
        } = token
        else {
            unreachable!("only workspace rollback selects a file restore preview");
        };
        let preview = RestorePreview::load(&self.store.objects, &self.info.id, preview_id)
            .map_err(|_| RollbackError::SelectionUnavailable)?;
        token.validate(&preview)?;
        if let Some(revision) = recovery {
            revision.validate(&self.restore_journal()?)?;
        } else if preview.recovery_of.is_some() {
            return Err(RollbackError::SelectionChanged);
        }
        Ok(preview)
    }

    /// Require any previous file restore to finish before starting workspace work.
    pub(crate) fn require_restore_recovered(&self) -> Result<()> {
        Self::check_restore_journal(&self.store, &self.info.id)
    }

    /// Keep recovery attached to the checkout that owns the interrupted restore.
    pub(super) fn check_restore_journal(store: &HistoryStore, session_id: &str) -> Result<()> {
        if let Some(progress) =
            crate::session::checkpoints::RestoreJournal::progress(&store.objects, session_id)?
        {
            crate::error::ensure!(
                progress.state == crate::session::checkpoints::RestoreState::Complete,
                "an interrupted restore requires recovery before new workspace work; open Harness undo"
            );
        }
        Ok(())
    }

    /// Announce a committed conversation rollback together with the transcript
    /// patch that removes the rolled-back exchanges. Lua treats
    /// `interaction_rolled_back` as a state refresh, which never rewrites the
    /// transcript document, so the patch must travel with the event.
    pub(super) fn rolled_back_events(
        &mut self,
        exchange_ids: &[String],
    ) -> Result<Vec<SessionUpdate>> {
        self.following_usage = self.store.following_session_metrics(&self.info.id)?;
        self.cold_check_setup = self.store.follow_up_check_setup(&self.info.id)?;
        let first = exchange_ids
            .first()
            .context("rollback requires an exchange")?;
        let mut events = vec![SessionUpdate::InteractionRolledBack { id: first.clone() }];
        let removed = SessionTimeline::lock(&self.view.timeline)?
            .refresh_saved_exchanges(&self.store, exchange_ids.iter().map(String::as_str))?;
        let added = self.reconcile_timeline()?;
        let changes = [removed, added]
            .into_iter()
            .filter(|change| !change.is_empty());
        events.extend(changes.map(SessionUpdate::DocumentChanged));
        Ok(events)
    }
}

fn rewind_error(error: &crate::HarnessError) -> RollbackError {
    if matches!(
        error.kind(),
        crate::error::HarnessError::ProviderError(provider_error)
            if matches!(provider_error.as_ref(), forge_provider_api::ProviderError::Unsupported(_))
    ) {
        return RollbackError::Unsupported {
            reason: "The provider cannot rewind its conversation to this point; nothing changed"
                .into(),
        };
    }
    RollbackError::RewindFailed {
        cause: format!("{error:#}"),
    }
}
