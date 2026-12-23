//! Run retained rollback work without holding the exchange session state lock.
use super::*;
use crate::session::checkpoints::{
    CheckpointRecord, RestoreJournal, RestorePreview, RunningRestoreClaim,
};
use crate::session::rollback::{
    PreparedRollbackToken, RollbackCommand, RollbackFailure, RollbackOutcome,
};
use forge_history::exchange_summary::record::CompletedExchangeSummary;

mod edit_range;

/// Own immutable restore inputs and the native conversation rewind across asynchronous work.
pub(crate) struct RollbackEffect {
    objects: crate::history::objects::ObjectStore,
    repositories: Arc<forge_git::store::RepositoryStore>,
    work: RollbackWork,
    rewind: Option<execution::undo::ConversationRewind>,
    /// Keeps a file restore's incomplete journal from reading as interrupted until it commits.
    restore_claim: Option<RunningRestoreClaim>,
}
struct RestoreRange {
    workspace: std::path::PathBuf,
    repository_id: String,
    expected: CheckpointRecord,
    target: CheckpointRecord,
    exchanges: Vec<String>,
    summaries: Vec<Option<CompletedExchangeSummary>>,
}

enum RollbackWork {
    Preview(Box<RestoreRange>),
    Restore {
        preview: RestorePreview,
        resume: bool,
    },
    PreviewReverse(RestoreJournal),
    RewindConversation,
}
/// Carry settled work back to the sole owner for its synchronous commit.
pub(crate) struct RollbackEffectResult {
    prepared: Option<RestorePreview>,
    journal: Option<RestoreJournal>,
    rewind: Option<execution::undo::ConversationRewind>,
    authority: Option<crate::session::rollback::RestoreRevision>,
    failure: Option<RollbackFailure>,
    restore_claim: Option<RunningRestoreClaim>,
}
impl RollbackEffect {
    /// Restore files, then rewind the provider conversation, without session state ownership.
    ///
    /// Files restore first under their journal. A rewind failure after restoration leaves that
    /// journal incomplete, so restore recovery repeats both steps; the rewind is idempotent.
    pub(crate) async fn run(
        mut self,
    ) -> std::result::Result<RollbackEffectResult, RollbackFailure> {
        let authority = match &self.work {
            RollbackWork::PreviewReverse(journal) => {
                Some(crate::session::rollback::RestoreRevision::capture(journal)?)
            }
            RollbackWork::Preview(_)
            | RollbackWork::Restore { .. }
            | RollbackWork::RewindConversation => None,
        };
        let work = async {
            let (prepared, journal) = match self.work {
                RollbackWork::Preview(range) => {
                    let RestoreRange {
                        workspace,
                        repository_id,
                        expected,
                        target,
                        exchanges,
                        summaries,
                    } = *range;
                    let objects = self.objects.clone();
                    let preview = tokio::task::spawn_blocking(move || {
                        let mut preview = RestorePreview::prepare_in_repository(
                            &objects,
                            &workspace,
                            &expected,
                            &target,
                            repository_id,
                        )
                        .map_err(|error| {
                            preview_step_failure("preparing the restore preview", &error)
                        })?;
                        preview.exchange_ids = exchanges;
                        edit_range::warn(&mut preview, &objects, &target, &expected, summaries);
                        preview.save(&objects).map_err(|error| {
                            preview_step_failure("saving the restore preview", &error)
                        })?;
                        Ok::<_, RollbackFailure>(preview)
                    })
                    .await
                    .map_err(|error| {
                        preview_worker_failure("collecting the restore preview worker", error)
                    })??;
                    (Some(preview), None)
                }
                RollbackWork::PreviewReverse(journal) => {
                    let objects = self.objects.clone();
                    let preview = tokio::task::spawn_blocking(move || {
                        let preview = journal.reverse(&objects).map_err(|error| {
                            preview_step_failure("preparing the reverse restore preview", &error)
                        })?;
                        preview.save(&objects).map_err(|error| {
                            preview_step_failure("saving the reverse restore preview", &error)
                        })?;
                        Ok::<_, RollbackFailure>(preview)
                    })
                    .await
                    .map_err(|error| {
                        preview_worker_failure(
                            "collecting the reverse restore preview worker",
                            error,
                        )
                    })??;
                    (Some(preview), None)
                }
                RollbackWork::Restore { preview, resume } => {
                    let journal = GitCheckpoint::new(&preview.workspace)
                        .apply_preview(self.repositories, self.objects, preview, resume)
                        .await
                        .map_err(|error| RollbackFailure::RestoreIncomplete {
                            cause: crate::session::state::display_error_chain(&error),
                        })?;
                    (None, Some(journal))
                }
                RollbackWork::RewindConversation => (None, None),
            };
            Ok::<_, RollbackFailure>((prepared, journal))
        }
        .await;
        let (prepared, journal) = match work {
            Ok(settled) => settled,
            Err(failure) => {
                return Ok(RollbackEffectResult {
                    prepared: None,
                    journal: None,
                    rewind: self.rewind,
                    authority,
                    failure: Some(failure),
                    restore_claim: self.restore_claim,
                });
            }
        };
        let failure = match &mut self.rewind {
            Some(rewind) => rewind.run().await.err().map(|error| {
                let cause = crate::session::provider::lifecycle_error::display(&error);
                // An unsupported rewind target changes nothing, so repeating it cannot succeed.
                if journal.is_none()
                    && matches!(
                        error.kind(),
                        crate::error::HarnessError::ProviderError(provider_error)
                            if matches!(provider_error.as_ref(), forge_provider_api::ProviderError::Unsupported(_))
                    )
                {
                    RollbackFailure::Unsupported {
                        reason: "The provider cannot rewind its conversation to this point; nothing changed".into(),
                    }
                } else if journal.is_some() {
                    RollbackFailure::ConversationNotRewound { cause }
                } else {
                    RollbackFailure::RewindFailed { cause }
                }
            }),
            None => None,
        };
        Ok(RollbackEffectResult {
            prepared,
            journal,
            rewind: self.rewind,
            authority,
            failure,
            restore_claim: self.restore_claim,
        })
    }
}
impl SessionState {
    /// Reserve rollback after the runner has collected conflicting work.
    pub(crate) fn reserve_rollback(
        &mut self,
        command: RollbackCommand,
    ) -> std::result::Result<RollbackEffect, RollbackFailure> {
        let command = self.capture_rollback(&command)?;
        let mut rewind = None;
        let work = match command {
            RollbackCommand::Prepare(selection) => {
                self.require_restore_recovered()
                    .map_err(|_| RollbackFailure::RecoveryRequired)?;
                let id = self
                    .store
                    .checkpoint_owner(&self.session.id, &selection.exchange_id)
                    .map_err(|error| {
                        preview_step_failure("finding the checkpoint owner", &error)
                    })?;
                let history = self
                    .store
                    .list_exchange(&self.session.id)
                    .map_err(|error| preview_step_failure("loading rollback history", &error))?;
                let position = history
                    .iter()
                    .position(|exchange| exchange.id == id)
                    .ok_or(RollbackFailure::StaleAuthority)?;
                if history[position].disposition() != crate::session::HistoryDisposition::Current {
                    return Err(RollbackFailure::StaleAuthority);
                }
                crate::session::rollback::require_workspace_checkpoints(&history[position..])?;
                if !history[position..].iter().all(Exchange::is_finished) {
                    return Err(RollbackFailure::StaleAuthority);
                }
                let exchanges: Vec<_> = history[position..]
                    .iter()
                    .map(|exchange| exchange.id.clone())
                    .collect();
                self.store
                    .require_settled_exchange_tree(&self.session.id, &exchanges)
                    .map_err(|error| {
                        preview_step_failure("checking descendant settlement", &error)
                    })?;
                // Applying rewinds the conversation after restoring files, so a rewind known to be
                // impossible refuses the preview before the user confirms any restore.
                crate::session::rollback::rewind_target(
                    &history,
                    position,
                    &self.rewind_provider().map_err(|error| {
                        preview_step_failure("resolving the rewind provider", &error)
                    })?,
                )?;
                use crate::history::ExchangeCheckpointRole;
                let (expected_exchange, expected_role) = history
                    .iter()
                    .rev()
                    .find_map(|exchange| match exchange.disposition() {
                        crate::session::HistoryDisposition::Current => exchange
                            .checkpoint_after
                            .as_ref()
                            .map(|_| (exchange, ExchangeCheckpointRole::Closing)),
                        crate::session::HistoryDisposition::RolledBack => exchange
                            .checkpoint_before
                            .as_ref()
                            .map(|_| (exchange, ExchangeCheckpointRole::Initial)),
                        crate::session::HistoryDisposition::Superseded => None,
                    })
                    .ok_or(RollbackFailure::PreviewUnavailable)?;
                let expected = self
                    .store
                    .load_exchange_checkpoint(expected_exchange, expected_role)
                    .map_err(|error| {
                        preview_step_failure("loading the expected checkpoint", &error)
                    })?
                    .ok_or(RollbackFailure::PreviewUnavailable)?;
                let (target_exchange, target_role) = history[..position]
                    .iter()
                    .rev()
                    .find(|exchange| {
                        exchange.disposition() == crate::session::HistoryDisposition::Current
                    })
                    .map_or(
                        (&history[position], ExchangeCheckpointRole::Initial),
                        |exchange| (exchange, ExchangeCheckpointRole::Closing),
                    );
                if matches!(target_role, ExchangeCheckpointRole::Closing) {
                    crate::session::rollback::require_workspace_checkpoints(std::slice::from_ref(
                        target_exchange,
                    ))?;
                }
                let target = self
                    .store
                    .load_exchange_checkpoint(target_exchange, target_role)
                    .map_err(|error| preview_step_failure("loading the target checkpoint", &error))?
                    .ok_or(RollbackFailure::PreviewUnavailable)?;
                if expected.session_id != self.session.id || target.session_id != self.session.id {
                    return Err(RollbackFailure::StaleAuthority);
                }
                let WorkspaceKind::Git(workspace) = &self.workspace_kind else {
                    return Err(RollbackFailure::PreviewUnavailable);
                };
                let repository_id = self
                    .store
                    .rollback_repository(
                        workspace,
                        history[position..]
                            .iter()
                            .filter(|exchange| {
                                exchange.disposition()
                                    == crate::session::HistoryDisposition::Current
                            })
                            .chain([expected_exchange, target_exchange]),
                    )
                    .map_err(|error| preview_step_failure("validating restore origins", &error))?;
                RollbackWork::Preview(Box::new(RestoreRange {
                    summaries: history[position..]
                        .iter()
                        .filter(|exchange| {
                            exchange.disposition() == crate::session::HistoryDisposition::Current
                        })
                        .map(|exchange| {
                            self.store
                                .rollback_edit_summary(&self.session.id, &exchange.id)
                        })
                        .collect(),
                    workspace: workspace.clone(),
                    repository_id,
                    expected,
                    target,
                    exchanges,
                }))
            }
            RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }) => {
                rewind = Some(
                    self.prepare_conversation_rewind(
                        &selection.exchange_id,
                        &selection.latest_exchange_id,
                        false,
                    )
                    .map_err(|error| RollbackFailure::Unsupported {
                        reason: crate::session::state::display_error_chain(&error),
                    })?,
                );
                RollbackWork::RewindConversation
            }
            RollbackCommand::Apply(PreparedRollbackToken::Workspace { preview_id, .. }) => {
                let preview =
                    RestorePreview::load(&self.store.objects, &self.session.id, &preview_id)
                        .map_err(|_| RollbackFailure::AuthorityUnavailable)?;
                rewind = self.rollback_preview_rewind(&preview)?;
                RollbackWork::Restore {
                    preview,
                    resume: false,
                }
            }
            RollbackCommand::ResumeRestore(_) => {
                let journal = RestoreJournal::load(&self.store.objects, &self.session.id)
                    .map_err(|_| RollbackFailure::AuthorityUnavailable)?
                    .ok_or(RollbackFailure::JournalMissing)?;
                if journal.state == crate::session::checkpoints::RestoreState::Complete {
                    return Err(RollbackFailure::StaleAuthority);
                }
                rewind = self.rollback_preview_rewind(&journal.preview)?;
                RollbackWork::Restore {
                    preview: journal.preview,
                    resume: true,
                }
            }
            RollbackCommand::PrepareUndoRestore(_) => {
                let journal = RestoreJournal::load(&self.store.objects, &self.session.id)
                    .map_err(|_| RollbackFailure::AuthorityUnavailable)?
                    .ok_or(RollbackFailure::JournalMissing)?;
                if !crate::workspace::same(&journal.preview.workspace, &self.session.workspace) {
                    return Err(RollbackFailure::StaleAuthority);
                }
                RollbackWork::PreviewReverse(journal)
            }
        };
        // Claimed before the worker writes the journal, so no observer sees it unclaimed.
        let restore_claim = matches!(work, RollbackWork::Restore { .. })
            .then(|| RunningRestoreClaim::hold(&self.store.objects, &self.session.id));
        Ok(RollbackEffect {
            objects: self.store.objects.clone(),
            repositories: self.repositories.clone(),
            work,
            rewind,
            restore_claim,
        })
    }

    /// Commit settled rollback effects before the owner releases completion waiters.
    ///
    /// The result's restore claim drops only after the journal is marked complete or, on failure,
    /// left incomplete for recovery.
    pub(crate) fn commit_rollback_effect(
        &mut self,
        mut result: RollbackEffectResult,
    ) -> std::result::Result<(RollbackOutcome, Vec<SessionEvent>), RollbackFailure> {
        if let Some(failure) = result.failure {
            return Err(failure);
        }
        if let Some(preview) = result.prepared {
            if let Some(authority) = result.authority {
                let journal = RestoreJournal::load(&self.store.objects, &self.session.id)
                    .map_err(|_| RollbackFailure::AuthorityUnavailable)?
                    .ok_or(RollbackFailure::JournalMissing)?;
                authority.validate(&journal)?;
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
        let events = if let Some(rewind) = result.rewind {
            self.commit_conversation_rewind(rewind)
                .map_err(|_| RollbackFailure::RecoveryRequired)?
        } else {
            Vec::new()
        };
        if let Some(journal) = &mut result.journal {
            journal.state = crate::session::checkpoints::RestoreState::Complete;
            journal
                .save(&self.store.objects)
                .map_err(|_| RollbackFailure::RecoveryRequired)?;
        }
        // The journal is complete, so observers may now read it without the running claim.
        drop(result.restore_claim);
        Ok((RollbackOutcome::Restored, events))
    }

    /// Capture the native rewind only while history still needs its restore commit.
    fn rollback_preview_rewind(
        &mut self,
        preview: &RestorePreview,
    ) -> std::result::Result<Option<execution::undo::ConversationRewind>, RollbackFailure> {
        if !crate::workspace::same(&preview.workspace, &self.session.workspace) {
            return Err(RollbackFailure::StaleAuthority);
        }
        let Some(first) = preview.exchange_ids.first() else {
            return Ok(None);
        };
        let history = self
            .store
            .list_exchange(&self.session.id)
            .map_err(|_| RollbackFailure::AuthorityUnavailable)?;
        let position = history
            .iter()
            .position(|exchange| &exchange.id == first)
            .ok_or(RollbackFailure::StaleAuthority)?;
        if history[position].disposition() == crate::session::HistoryDisposition::RolledBack {
            if !preview.exchange_ids.iter().enumerate().all(|(index, id)| {
                history.iter().any(|exchange| {
                    &exchange.id == id
                        && exchange.disposition()
                            == if index == 0 {
                                crate::session::HistoryDisposition::RolledBack
                            } else {
                                crate::session::HistoryDisposition::Superseded
                            }
                })
            }) {
                return Err(RollbackFailure::StaleAuthority);
            }
            return Ok(None);
        }
        if !history[position..]
            .iter()
            .map(|exchange| &exchange.id)
            .eq(preview.exchange_ids.iter())
        {
            return Err(RollbackFailure::StaleAuthority);
        }
        let latest = history
            .last()
            .ok_or(RollbackFailure::StaleAuthority)?
            .id
            .clone();
        self.prepare_conversation_rewind(first, &latest, true)
            .map(Some)
            .map_err(|error| RollbackFailure::Unsupported {
                reason: crate::session::state::display_error_chain(&error),
            })
    }
}

/// Carry the cause through rollback's serializable failure boundary.
fn preview_step_failure(
    operation: &str,
    error: &(dyn std::error::Error + 'static),
) -> RollbackFailure {
    RollbackFailure::PreviewStepFailed {
        operation: operation.to_owned(),
        cause: crate::session::state::display_error_chain(error),
    }
}

/// Report why collection failed without forwarding the worker's panic payload.
fn preview_worker_failure(operation: &str, error: tokio::task::JoinError) -> RollbackFailure {
    let cause = if error.is_cancelled() {
        "worker was cancelled"
    } else {
        "worker panicked"
    };
    RollbackFailure::PreviewStepFailed {
        operation: operation.to_owned(),
        cause: cause.to_owned(),
    }
}
