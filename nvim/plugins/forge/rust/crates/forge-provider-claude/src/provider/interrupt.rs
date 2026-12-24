//! Fence interrupted work, cancel the invocation and withdraw unanswered input.

use super::error::unanswered_interrupt;
use super::history::{append_note, commit_truncation, reconcile_or_release_stopped_input};
use super::{ClaudeBinding, ClaudeProvider};
use crate::process::ThreadLaunch;
use crate::stopped_input::{self, RepairIntent};
use crate::thread_events::TurnEnd;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, InvocationScope, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure, with_cleanup};
use tokio::sync::oneshot;
use tokio_util::sync::CancellationToken;

impl ClaudeProvider {
    pub(super) async fn interrupt_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        let operation_id = context.id().clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let payload = (binding.clone(), request.clone());
        let scope = request.scope.clone();
        self.operations
            .cancel
            .observe(
                context,
                ProviderOperation::TurnInterrupt,
                payload,
                async move {
                    provider
                        .cancel_invocation(&binding, request.clone())
                        .await?;
                    let bound = provider.binding(&binding, ProviderOperation::TurnInterrupt)?;
                    let watermark = bound
                        .settlements
                        .record(&request.scope, ProviderOperation::TurnInterrupt)?
                        .watermark()?;
                    Ok(forge_provider_api::TurnInterruptResult {
                        withdrawn: None,
                        operation_id,
                        thread_id: request.scope.thread_id,
                        turn_id: request.scope.turn_id,
                        watermark,
                    })
                },
                move |interruption| {
                    cleanup_provider.interrupt_cancel(cleanup_binding, scope, interruption)
                },
            )
            .await
    }

    /// Revoke an exact binding before publishing interruption, then retain all close phases.
    pub(super) fn interrupt_binding(
        self,
        binding: BindingId,
        operation: ProviderOperation,
        interruption: forge_provider_api::OperationInterruption,
        phase: ProviderPhase,
    ) -> Interruption<impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static>
    {
        let provider = self.clone();
        let observation = interruption.failure(operation, phase, FailureDisposition::Invalidated);
        let cause = observation.clone();
        if let Ok(bound) = self.binding(&binding, operation) {
            bound.events.close_admission();
        }
        Interruption::new(observation, async move {
            let bound = provider.binding(&binding, operation)?;
            bound.invalidate(cause).await;
            provider.close_binding(&binding).await
        })
    }

    /// Retain exact invocation collection after cancellation observation ends without closing its binding.
    fn interrupt_cancel(
        self,
        binding: BindingId,
        scope: forge_provider_api::InvocationScope,
        interruption: forge_provider_api::OperationInterruption,
    ) -> Interruption<impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static>
    {
        let observation = interruption.failure(
            ProviderOperation::TurnInterrupt,
            ProviderPhase::Collection,
            FailureDisposition::Uncertain,
        );
        Interruption::new(observation, async move {
            self.collect_interrupted_input(&binding, scope).await
        })
    }

    /// Collect interrupted delivery without replacing its invocation or shortening its lifetime.
    pub(super) async fn collect_interrupted_input(
        &self,
        binding: &BindingId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        match self
            .cancel_invocation(
                binding,
                forge_provider_api::CancelRequest {
                    scope,
                    input: forge_provider_api::operations::InterruptInput::Retain,
                },
            )
            .await
        {
            Ok(_) => Ok(()),
            Err(ProviderError::Failure { failure, .. })
                if failure.kind() == ProviderErrorKind::WrongInvocation =>
            {
                Ok(())
            }
            Err(error) => Err(error),
        }
    }

    async fn cancel_invocation(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<(), ProviderError> {
        self.pending_inputs.cancel(binding, &request.scope).await;
        let bound = self.binding(binding, ProviderOperation::TurnInterrupt)?;
        let record = bound
            .settlements
            .record(&request.scope, ProviderOperation::TurnInterrupt)?;
        if let Some(result) = record.result() {
            return forge_provider_runtime::turn_runner::interrupt_outcome(result);
        }
        let task = bound
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| active.scope == request.scope)
            .and_then(|active| active.task.clone());
        if let Some(task) = task {
            task.interrupt().await?;
        }
        match tokio::time::timeout(INTERRUPT_SETTLEMENT_GRACE, record.wait()).await {
            Ok(settlement) => forge_provider_runtime::turn_runner::interrupt_outcome(settlement),
            Err(_) => {
                // Every wait the interrupt reaches is bounded, so a turn still unsettled here is
                // held by something the adapter cannot name. Invalidating the binding fails the
                // stop, and Harness restarts the provider instead of staying `Stopping`.
                bound.invalidate(unanswered_interrupt()).await;
                Err(unanswered_interrupt())
            }
        }
    }
}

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
            bound.events.mark_interrupting(scope).await;
            record_interrupt_intent(bound, scope, follows).await?;
            let interrupted = async {
                if let Err(error) = bound.thread.interrupt().await {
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
    let Some(repair) = bound.repair.as_ref() else { return Ok(false) };
    let Some(mut intent) = repair.load().map_err(|error| stopped_input::failure(OPERATION, error))?
    else { return Ok(false) };
    if end.outcome != forge_provider_api::turn::TurnOutcome::Interrupted || !end.unanswered {
        repair.clear().map_err(|error| stopped_input::failure(OPERATION, error))?;
        return Ok(false);
    }
    intent.unanswered = true;
    if let Some(checkpoint) = end.checkpoint.as_deref() {
        intent.retained = uuid::Uuid::parse_str(checkpoint).ok();
    }
    repair.save(&intent).map_err(|error| stopped_input::failure(OPERATION, error))?;
    if let Err(error) = reconcile_or_release_stopped_input(&bound.thread, repair, OPERATION).await {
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
    let Some(repair) = bound.repair.as_ref() else { return Ok(()) };
    let _steering = bound.steering.write().await;
    let commands = bound.events.interrupt_commands(scope).await;
    if commands.is_empty() {
        return Ok(());
    }
    let inputs = commands
        .iter()
        .map(|command| uuid::Uuid::parse_str(command))
        .collect::<Result<_, _>>()
        .map_err(|error| stopped_input::failure(OPERATION, error.into()))?;
    repair.save(&RepairIntent {
        scope: scope.clone(),
        unanswered: false,
        inputs,
        retained: follows.and_then(|id| uuid::Uuid::parse_str(id).ok()),
    }).map_err(|error| stopped_input::failure(OPERATION, error))
}

/// How long an interrupted turn may take to end before its process is treated as wedged.
pub(super) const INTERRUPT_GRACE: std::time::Duration = std::time::Duration::from_secs(10);

/// How long an interrupt waits for its turn to settle before it reports the stop failed.
///
/// The CLI gets `INTERRUPT_GRACE` to end the turn and each written input the same to be
/// acknowledged, so a healthy settlement fits well inside twice that. The bound stays under the
/// 30-second response deadline Harness gives a stop, so a wedged turn surfaces as a failed stop,
/// which restarts the provider, rather than as a stop that never ends.
const INTERRUPT_SETTLEMENT_GRACE: std::time::Duration = std::time::Duration::from_secs(20);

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
    if let Some(journal) = bound.repair.as_ref() {
        reconcile_or_release_stopped_input(&bound.thread, journal, operation).await?;
    }
    let mut ledger = bound.ledger.lock().await;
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
    let session_id = bound.thread.id().to_owned();
    if let Some((kept, resume_at)) = resume {
        let resumed = bound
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
                *bound.fork_point.lock_unpoisoned() = ledger[kept]
                    .checkpoint
                    .clone()
                    .map(super::HistoryTip::Rewound);
                return Ok(());
            }
            Err(error) => {
                // A refused or unpersisted resume leaves the transcript unchanged.
                let restored = bound
                    .thread
                    .restart(
                        ThreadLaunch::Resume {
                            session_id,
                            resume_at: None,
                            drops_turn: None,
                        },
                        &bound.cleanup,
                    )
                    .await;
                if let Err(restore) = restored {
                    let cause = with_cleanup(
                        operation_failure(
                            operation,
                            &error,
                            ProviderPhase::Observation,
                            FailureDisposition::Invalidated,
                        ),
                        vec![restore],
                    );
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
