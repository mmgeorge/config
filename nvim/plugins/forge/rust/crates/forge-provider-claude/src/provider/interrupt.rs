//! End interrupted turns and withdraw the input they left unanswered.

use super::ClaudeBinding;
use super::history::{append_note, commit_truncation, reconcile_or_release_stopped_input};
use super::session::HistoryTip;
use crate::process::ThreadLaunch;
use crate::stopped_input::{self, RepairIntent};
use crate::thread_events::TurnEnd;
use forge_provider_api::{
    FailureDisposition, InvocationScope, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::dedicated::unanswered_interrupt;
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure};
use tokio::sync::oneshot;
use tokio_util::sync::CancellationToken;

/// Wait for the native result and send a native interrupt if cancellation wins the race.
pub(super) async fn await_turn_end(
    bound: &ClaudeBinding,
    scope: &InvocationScope,
    cancellation: &CancellationToken,
    follows: Option<&str>,
    mut ended: oneshot::Receiver<Result<TurnEnd, ProviderError>>,
) -> Result<TurnEnd, ProviderError> {
    let result = tokio::select! {
        biased;
        ended = &mut ended => ended,
        _ = cancellation.cancelled() => {
            let _operation = bound.operation.lock().await;
            bound.native.events.mark_interrupting(scope).await;
            record_interrupt_intent(bound, scope, follows).await?;
            let interrupted = async {
                if let Err(error) = bound.native.thread.interrupt().await {
                    bound.invalidate(error).await;
                }
                (&mut ended).await
            };
            match tokio::time::timeout(INTERRUPT_GRACE, interrupted).await {
                Ok(ended) => ended,
                Err(_) => {
                    bound.invalidate(unanswered_interrupt()).await;
                    ended.await
                }
            }
        }
    };
    result.map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport))?
}

/// Reconcile a saved stop record after the original turn's terminal frame.
pub(super) async fn repair_stopped_input(
    bound: &ClaudeBinding,
    end: &TurnEnd,
) -> Result<bool, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::TurnInterrupt;
    let Some(repair) = bound.native.repair.as_ref() else {
        return Ok(false);
    };
    let Some(mut intent) = repair
        .load()
        .map_err(|error| stopped_input::failure(OPERATION, error))?
    else {
        return Ok(false);
    };
    if end.outcome != forge_provider_api::turn::TurnOutcome::Interrupted || !end.unanswered {
        repair
            .clear()
            .map_err(|error| stopped_input::failure(OPERATION, error))?;
        return Ok(false);
    }
    intent.unanswered = true;
    if let Some(checkpoint) = end.checkpoint.as_deref() {
        intent.retained = uuid::Uuid::parse_str(checkpoint).ok();
    }
    repair
        .save(&intent)
        .map_err(|error| stopped_input::failure(OPERATION, error))?;
    if let Err(error) =
        reconcile_or_release_stopped_input(&bound.native.thread, repair, OPERATION).await
    {
        bound.invalidate(error.clone()).await;
        return Err(error);
    }
    Ok(true)
}

async fn record_interrupt_intent(
    bound: &ClaudeBinding,
    scope: &InvocationScope,
    follows: Option<&str>,
) -> Result<(), ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::TurnInterrupt;
    let Some(repair) = bound.native.repair.as_ref() else {
        return Ok(());
    };
    let _steering = bound.steering.write().await;
    let commands = bound.native.events.interrupt_commands(scope).await;
    if commands.is_empty() {
        return Ok(());
    }
    let inputs = commands
        .iter()
        .map(|command| uuid::Uuid::parse_str(command))
        .collect::<Result<_, _>>()
        .map_err(|error| stopped_input::failure(OPERATION, error.into()))?;
    repair
        .save(&RepairIntent {
            unanswered: false,
            inputs,
            retained: follows.and_then(|id| uuid::Uuid::parse_str(id).ok()),
        })
        .map_err(|error| stopped_input::failure(OPERATION, error))
}

/// How long an interrupted turn may take to end before its process is treated as wedged.
pub(super) const INTERRUPT_GRACE: std::time::Duration = std::time::Duration::from_secs(10);

/// The note that makes the removal of an unanswered request durable.
const REMOVED_REQUEST_NOTE: &str =
    "[Forge: a request the user stopped before it was answered was removed here]";

/// The note that withdraws an unanswered request no resume can remove.
const WITHDRAWN_REQUEST_NOTE: &str = "[Forge: the user stopped the request above before it was \
     answered and withdrew it; respond only to the messages that follow]";

/// Remove an interrupted request the CLI never answered before the thread continues.
///
/// The CLI keeps an interrupted prompt, and its `[Request interrupted by user]` marker, as user
/// entries, and the API joins consecutive user entries into one message. The next prompt then
/// reached the model in the same message as the unanswered request, and the model carried out
/// the cancelled request instead of the new one. A restart that resumes at the last entry before
/// the request drops it, and a note makes the truncation durable: the turn's own checkpoint when
/// the turn answered earlier input, as when a steer started a follow-up CLI turn after the
/// answer, or otherwise the entry the prompt followed, when the binding knows it. Otherwise, or
/// when the CLI refuses that resume, a note withdraws the request.
///
/// The removal also keeps the ledger's positions true: a later guarded rewind that drops the next
/// turn discards exactly that turn's entries, which the CLI refuses when the request and its
/// marker lie in the discarded range.
///
/// The caller holds the binding's operation lock while the CLI is idle.
pub(super) async fn withdraw_unanswered_request(
    bound: &ClaudeBinding,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    if let Some(journal) = bound.native.repair.as_ref() {
        reconcile_or_release_stopped_input(&bound.native.thread, journal, operation).await?;
    }
    let mut ledger = bound.native.ledger.lock().await;
    let Some(unanswered) = ledger.last().filter(|turn| turn.unanswered) else {
        return Ok(());
    };
    // The interrupt marker is a user entry, which a guarded resume refuses to discard, so the
    // resume is unguarded; the range holds only the request and the marker, because the
    // interrupt cancelled every queued steer.
    let newest = ledger.len() - 1;
    let resume = match unanswered.checkpoint.clone() {
        Some(checkpoint) => Some((newest, checkpoint)),
        None => newest
            .checked_sub(1)
            .zip(unanswered.follows.clone())
            .filter(|(kept, follows)| ledger[*kept].resume_point() == Some(follows.as_str())),
    };
    let session_id = bound.native.thread.id().to_owned();
    if let Some((kept, resume_at)) = resume {
        let resumed = bound
            .native
            .thread
            .restart(
                ThreadLaunch::Resume {
                    session_id: session_id.clone(),
                    resume_at: Some(resume_at),
                    drops_turn: None,
                },
                &bound.cleanup,
            )
            .await;
        let noted = match resumed {
            Ok(()) => append_note(bound, REMOVED_REQUEST_NOTE, operation).await,
            Err(error) => Err(error),
        };
        match noted {
            Ok(note) => {
                commit_truncation(bound, operation).await?;
                ledger.truncate(kept + 1);
                ledger[kept].rewind_note = Some(note);
                ledger[kept].unanswered = false;
                *bound.native.fork_point.lock_unpoisoned() =
                    ledger[kept].checkpoint.clone().map(HistoryTip::Rewound);
                return Ok(());
            }
            Err(error) => {
                // A refused or unpersisted resume leaves the transcript unchanged.
                let restored = bound
                    .native
                    .thread
                    .restart(ThreadLaunch::resume(session_id), &bound.cleanup)
                    .await;
                if let Err(restore) = restored {
                    let cause = operation_failure(
                        operation,
                        &error,
                        ProviderPhase::ReadingResult,
                        FailureDisposition::Invalidated,
                    )
                    .with_secondary(restore);
                    bound.invalidate(cause.clone()).await;
                    return Err(cause);
                }
            }
        }
    }
    let note = append_note(bound, WITHDRAWN_REQUEST_NOTE, operation).await?;
    // The ledger lock is held throughout, so the unanswered turn is still the newest one.
    let Some(withdrawn) = ledger.last_mut() else {
        return Ok(());
    };
    withdrawn.rewind_note = Some(note);
    withdrawn.unanswered = false;
    Ok(())
}
