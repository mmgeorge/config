//! Repair interrupted sessions and rewind native history to a known checkpoint.

use super::{ClaudeProvider, ClaudeBinding, LedgerTurn};
use crate::transport::conversation::{ClaudeConversation, wait_command};
use crate::process::SessionStart;
use crate::recovery::{RepairJournal, RepairStatus};
use crate::transport::wire::control::{OutboundControl, RewindRefusal, RewindResponse};
use crate::transport::wire::stdin::UserInput;
use crate::transport::wire::stdout::CommandState;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, operation_failure, with_cleanup};

impl ClaudeProvider {
    pub(super) async fn contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let session = self.binding(binding, OPERATION)?;
        let _operation = session.operation.lock().await;
        session
            .contains_history_checkpoint(&context, history, checkpoint, OPERATION)
            .await
    }

    pub(super) async fn rewind_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let payload = (binding.clone(), request.after.clone());
        let worker_context = context.clone();
        self.operations
            .rewind
            .observe(
                context,
                ProviderOperation::ThreadRewind,
                payload,
                async move {
                    provider
                        .rewind_session(worker_context, &binding, request.after)
                        .await
                },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::ThreadRewind,
                        interruption,
                        ProviderPhase::Observation,
                    )
                },
            )
            .await
    }

    /// Truncate native history after a checkpoint and retain the idle process when possible.
    async fn rewind_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        after: Option<forge_provider_api::CheckpointId>,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadRewind)?;
        let session = self.binding(binding, ProviderOperation::ThreadRewind)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadRewind)?;
        // The CLI resumes only at a transcript entry, so a rewind past every turn has no target.
        let Some(after) = after else {
            return Err(forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::NativeConversationRewind,
            )
            .into());
        };
        session
            .require_idle(ProviderOperation::ThreadRewind)
            .await?;
        let _operation = session.operation.lock().await;
        session.sink.check()?;
        context.check_admission(ProviderOperation::ThreadRewind)?;
        session
            .require_idle(ProviderOperation::ThreadRewind)
            .await?;
        let mut ledger = session.ledger.lock().await;
        let kept = ledger
            .iter()
            .position(|turn| turn.checkpoint.as_deref() == Some(after.as_str()));
        if let Some(kept) = kept
            && kept + 1 == ledger.len()
        {
            return Ok(());
        }
        let resume_at = kept
            .and_then(|kept| ledger[kept].resume_point())
            .unwrap_or(after.as_str());
        let first_discarded = kept.and_then(|kept| ledger.get(kept + 1));
        // The control removes its target, while the launch flag keeps its target. Only use the
        // control when the first discarded prompt is known to follow the retained entry.
        let native = match (first_discarded, ledger.last()) {
            (Some(first), Some(last)) if first.follows.as_deref() == Some(resume_at) => {
                let last_seen = last.rewind_note.as_deref().unwrap_or(&last.last_input);
                rewind_live(&session, &first.prompt, last_seen).await?
            }
            _ => LiveRewind::ResumeRequired,
        };
        let rewind_note = match native {
            LiveRewind::Applied => None,
            LiveRewind::ResumeRequired => {
                // The launch guard checks that a single discarded turn owns its whole suffix.
                let guarded_turn = first_discarded
                    .filter(|turn| turn.rewind_note.is_none() && !turn.absorbed_steering)
                    .filter(|_| kept.is_some_and(|kept| kept + 2 == ledger.len()))
                    .map(|turn| turn.prompt.clone());
                Some(rewind_by_resume(&session, resume_at.to_owned(), guarded_turn).await?)
            }
        };
        match kept {
            Some(kept) => {
                ledger.truncate(kept + 1);
                if let Some(rewind_note) = rewind_note {
                    ledger[kept].rewind_note = Some(rewind_note);
                }
            }
            None => ledger.clear(),
        }
        *session.fork_point.lock_unpoisoned() = Some(after.as_str().to_owned());
        Ok(())
    }
}

/// Report whether the live CLI could apply the requested cut.
enum LiveRewind {
    Applied,
    ResumeRequired,
}

/// Recover a stopped input, keeping the history uncut when its repair cannot be proven.
///
/// A failed proof once failed the interrupt and then every open of the session, because the
/// journal persisted and each open re-ran the same check. A live binding cannot do better than
/// the history Claude kept, so an unproven repair is released with a warning: at worst the
/// conversation keeps an input the model never answered. Transport and other failures still fail.
pub(super) async fn reconcile_or_release_stopped_input(
    conversation: &ClaudeConversation,
    journal: &RepairJournal,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    match reconcile_stopped_input(conversation, journal, operation).await {
        Err(error) if repair_unproven(&error) => {
            journal
                .clear()
                .map_err(|cause| crate::recovery::failure(operation, cause))
        }
        result => result,
    }
}

/// Identify a stopped-input repair that failed its proof rather than its transport.
fn repair_unproven(error: &ProviderError) -> bool {
    match error {
        ProviderError::Failure { failure, .. } => {
            failure.kind() == ProviderFailureKind::HistoryConflict
        }
        _ => false,
    }
}

/// Recover a stopped input and require its saved active branch to prove the cut.
pub(super) async fn reconcile_stopped_input(
    conversation: &ClaudeConversation,
    journal: &RepairJournal,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let report = |error| crate::recovery::failure(operation, error);
    let Some(intent) = journal.load().map_err(report)? else {
        return Ok(());
    };
    let RepairStatus::Cut { target, last_input } = journal.status(&intent).map_err(report)? else {
        return journal.clear().map_err(report);
    };
    let result = conversation
        .request(
            operation,
            OutboundControl::RewindConversation {
                target_message_uuid: target.to_string(),
                last_seen_user_message_uuid: last_input.to_string(),
            },
        )
        .await?;
    let response: RewindResponse = result.map_err(|error| report(error.into()))?;
    if !response.rewound
        || response.target_message_uuid.as_deref() != Some(target.to_string().as_str())
    {
        return Err(report(crate::recovery::RecoveryError::RepairRefused(
            response.error.unwrap_or_default(),
        )));
    }
    // Claude acknowledges an in-memory cut before its transcript writer flushes the branch.
    let persisted = tokio::time::timeout(std::time::Duration::from_secs(3), async {
        loop {
            match journal.status(&intent) {
                Ok(RepairStatus::Clean) => return journal.clear().map_err(report),
                Ok(RepairStatus::Cut {
                    target: pending, ..
                }) if pending == target => {}
                Ok(RepairStatus::Cut { .. }) => {
                    return Err(report(
                        crate::recovery::RecoveryError::RepairBoundaryChanged,
                    ));
                }
                Err(error) => return Err(report(error)),
            }
            tokio::time::sleep(std::time::Duration::from_millis(25)).await;
        }
    })
    .await;
    persisted.map_err(|error| {
        report(crate::recovery::RecoveryError::RepairedBranchNotSaved).with_source(error)
    })?
}

/// Apply an exclusive cut on the live CLI and require it to confirm the requested target.
async fn rewind_live(
    session: &ClaudeBinding,
    first_discarded: &str,
    last_seen: &str,
) -> Result<LiveRewind, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;
    let confirmed = session
        .conversation
        .request::<RewindResponse>(
            OPERATION,
            OutboundControl::RewindConversation {
                target_message_uuid: first_discarded.to_owned(),
                last_seen_user_message_uuid: last_seen.to_owned(),
            },
        )
        .await;
    let response = confirmed.and_then(|response| {
        response.map_err(|error| {
            ProviderError::from(
                ProviderFailure::new(OPERATION, ProviderFailureKind::Protocol).at_phase(
                    ProviderPhase::Observation,
                    FailureDisposition::Uncertain,
                ),
            )
            .with_source(error)
        })
    });
    let cause = match response {
        Ok(response) if response.rewound => {
            if response.target_message_uuid.as_deref() == Some(first_discarded) {
                return Ok(LiveRewind::Applied);
            }
            ProviderFailure::new(OPERATION, ProviderFailureKind::Protocol)
                .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain)
                .into()
        }
        Ok(response) if matches!(response.reason, Some(RewindRefusal::TargetNotFound)) => {
            return Ok(LiveRewind::ResumeRequired);
        }
        Ok(response) => {
            let disposition = match response.reason {
                Some(RewindRefusal::PersistFailed | RewindRefusal::StateChanged) => {
                    FailureDisposition::Invalidated
                }
                _ => FailureDisposition::Unchanged,
            };
            let cause = ProviderError::from_failure(
                ProviderFailure::new(OPERATION, ProviderFailureKind::Rejected)
                    .at_phase(ProviderPhase::Observation, disposition),
                response.error,
            );
            if disposition == FailureDisposition::Invalidated {
                session.invalidate(cause.clone()).await;
            }
            return Err(cause);
        }
        Err(error) => error,
    };
    if matches!(&cause, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Unchanged)
    {
        return Err(cause);
    }
    let cause = operation_failure(
        OPERATION,
        &cause,
        ProviderPhase::Observation,
        FailureDisposition::Invalidated,
    );
    session.invalidate(cause.clone()).await;
    Err(cause)
}

/// Keep a named transcript entry by resuming at it, then persist and select the new branch.
async fn rewind_by_resume(
    session: &ClaudeBinding,
    resume_at: String,
    drops_turn: Option<String>,
) -> Result<String, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;
    let session_id = session.conversation.id().to_owned();
    let rewound = session
        .conversation
        .restart(
            SessionStart::Resume {
                session_id: session_id.clone(),
                resume_at: Some(resume_at),
                drops_turn,
            },
            &session.cleanup,
        )
        .await;
    let persisted = match rewound {
        Ok(()) => append_note(
            session,
            "[Forge: the user rolled the conversation back to this point; later turns were discarded]",
            OPERATION,
        )
        .await,
        Err(error) => Err(error),
    };
    let note = match persisted {
        Ok(note) => note,
        Err(error) => {
            // A refused or unpersisted rewind leaves the transcript unchanged; resume it plainly.
            let restored = session
                .conversation
                .restart(
                    SessionStart::Resume {
                        session_id,
                        resume_at: None,
                        drops_turn: None,
                    },
                    &session.cleanup,
                )
                .await;
            return Err(match restored {
                Ok(()) => ProviderError::from_failure(
                    ProviderFailure::new(OPERATION, ProviderFailureKind::Rejected)
                        .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged),
                    error.message().map(str::to_owned),
                ),
                Err(restore) => {
                    let cause = with_cleanup(
                        operation_failure(
                            OPERATION,
                            &error,
                            ProviderPhase::Observation,
                            FailureDisposition::Invalidated,
                        ),
                        vec![restore],
                    );
                    session.invalidate(cause.clone()).await;
                    cause
                }
            });
        }
    };
    commit_truncation(session, OPERATION).await?;
    Ok(note)
}

/// Make a truncating restart the branch every later CLI process loads.
///
/// A CLI process that exits records its newest entry as the transcript's leaf checkpoint, and a
/// later resume or fork loads the chain of the newest checkpoint unless the transcript's newest
/// entry follows it. The process that a truncating restart replaces records the discarded branch
/// as it exits, and the restarted process records nothing until it exits in turn, so until then
/// the CLI loads the discarded branch: a fork at an answer given after the truncation is refused
/// because that answer is not in the loaded chain, and a plain resume brings the discarded
/// entries back. Ending the restarted process right after its note records the note, which every
/// later entry follows.
///
/// The caller holds the binding's operation lock while the CLI is idle. A failed restart leaves
/// the binding without a process, so it invalidates the binding.
pub(super) async fn commit_truncation(
    session: &ClaudeBinding,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let restarted = session
        .conversation
        .restart(
            SessionStart::Resume {
                session_id: session.conversation.id().to_owned(),
                resume_at: None,
                drops_turn: None,
            },
            &session.cleanup,
        )
        .await;
    if let Err(error) = restarted {
        let cause = operation_failure(
            operation,
            &error,
            ProviderPhase::Observation,
            FailureDisposition::Invalidated,
        );
        session.invalidate(cause.clone()).await;
        return Err(cause);
    }
    Ok(())
}

/// Append a transcript entry that starts no model request, and return its chain entry uuid.
pub(super) async fn append_note(
    session: &ClaudeBinding,
    text: &str,
    operation: ProviderOperation,
) -> Result<String, ProviderError> {
    let note = UserInput::note(uuid::Uuid::new_v4().to_string(), text);
    let mut observer = session.state.track_command(&note.uuid, false).await?;
    session.conversation.write(&note).await?;
    wait_command(
        &mut observer,
        |state| state == CommandState::Completed,
        operation,
    )
    .await
    .map(|_| note.uuid)
}

/// Name the chain entry the next input follows, while this process knows it.
///
/// `fork_point` is cleared whenever the CLI appended entries the adapter cannot name, such as a
/// compaction or a turn that reported no checkpoint; otherwise the newest ledger turn's resume
/// point is the newest entry of the kept history.
pub(super) async fn history_tip(session: &ClaudeBinding) -> Option<String> {
    if session.fork_point.lock_unpoisoned().is_none() {
        return None;
    }
    session
        .ledger
        .lock()
        .await
        .last()
        .and_then(LedgerTurn::resume_point)
        .map(ToOwned::to_owned)
}
