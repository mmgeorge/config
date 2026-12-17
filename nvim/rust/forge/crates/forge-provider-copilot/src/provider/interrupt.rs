//! Interrupt the addressed invocation and collect native work.

use super::callbacks::NativeCallbackRouter;
use super::{BindingState, CopilotProvider};
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    CancelRequest, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    TurnInterruptResult,
};
use forge_provider_runtime::error::failure;

impl CopilotProvider {
    /// Interrupt and collect exactly the addressed turn without reclassifying its native outcome.
    pub(super) async fn interrupt_invocation(
        &self,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        self.pending_inputs.cancel(binding, &request.scope).await;
        let state = self
            .binding(binding, ProviderOperation::TurnInterrupt)
            .await?;
        let operation = crate::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let receipt = |withdrawn| -> Result<TurnInterruptResult, ProviderError> {
            Ok(TurnInterruptResult {
                withdrawn,
                operation_id: operation.context.id().clone(),
                thread_id: request.scope.thread_id.clone(),
                turn_id: request.scope.turn_id().map_err(|_| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::WrongInvocation,
                    )
                })?,
                watermark: state.sink.watermark(),
            })
        };
        if let Some(result) = state
            .cancellations
            .lock()
            .await
            .get(&request.scope)
            .cloned()
        {
            return receipt(result?);
        }
        if let Some(completed) = state.settlements.lock().await.get(&request.scope).cloned() {
            completed?;
            return receipt(None);
        }
        if !state
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| active.scope == request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let _admission = state.admission.lock().await;
        if let Some(completed) = state.settlements.lock().await.get(&request.scope).cloned() {
            completed?;
            return receipt(None);
        }
        // Revalidate under admission; an old interruption cannot select a successor.
        if !state
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| active.scope == request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        crate::operation::dispatch_for(ProviderOperation::TurnInterrupt)?;
        let stop = state.interrupt_with_policy(request.input).await;
        let collected = match state.collect_execution().await {
            Ok(None | Some(Ok(()))) => Ok(()),
            Ok(Some(Err(error))) | Err(error) => Err(error),
        };
        let result = match (stop, collected) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        };
        let result = result.map(|()| state.turn.withdrawal());
        state
            .cancellations
            .lock()
            .await
            .insert(request.scope.clone(), result.clone());
        receipt(result?)
    }
}

impl BindingState {
    /// Fence native handoff and stop this already selected execution without consuming settlement.
    pub(super) async fn interrupt(&self) -> Result<(), ProviderError> {
        self.interrupt_with_policy(forge_provider_api::operations::InterruptInput::Retain)
            .await
    }

    /// Use atomic withdrawal before the native-start wait when the caller can restore the draft.
    pub(super) async fn interrupt_with_policy(
        &self,
        input: forge_provider_api::operations::InterruptInput,
    ) -> Result<(), ProviderError> {
        /// Bound how long a stop waits for Copilot to start a turn it accepted.
        ///
        /// Copilot usually starts an accepted message within a few hundred milliseconds; a start
        /// held back longer, as by a slow MCP load, is aborted while still queued.
        const NATIVE_START_GRACE: std::time::Duration = std::time::Duration::from_secs(2);
        if let Some(shell) = self.callbacks.shell() {
            shell.cancel_waits();
        }
        self.turn.request_stop().map_err(|_| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Runtime,
            )
        })?;
        if !self.turn.is_active() {
            return Ok(());
        }
        let session = self.session.read().await.clone();
        // Stop and writer admission share one state lock; every admitted frame
        // precedes abort, while handoffs attempted after stop are rejected.
        let interrupt = async {
            crate::operation::wait(self.turn.finish_pending_sends())
                .await
                .unwrap_or_else(Err)?;
            let mut awaiting_start = Vec::new();
            for (message, prompt) in self.turn.queued_steers() {
                if let Some(prompt) = prompt {
                    match session.withdraw_unanswered(message.clone(), prompt).await? {
                        crate::handle::Withdrawal::Removed | crate::handle::Withdrawal::Interrupted => continue,
                        crate::handle::Withdrawal::Refused => {}
                    }
                }
                awaiting_start.push(message);
            }
            for message in awaiting_start {
                self.turn.wait_steer_start(&message).await;
            }
            if input == forge_provider_api::operations::InterruptInput::WithdrawUnanswered
                && let Some((message, prompt, attempt)) =
                    self.turn.withdrawal_candidate().map_err(|_| {
                        failure(
                            ProviderOperation::TurnInterrupt,
                            ProviderFailureKind::Runtime,
                        )
                    })?
            {
                match session.withdraw_unanswered(message, prompt).await? {
                    crate::handle::Withdrawal::Removed => {
                        self.turn.confirm_withdrawal(attempt);
                        self.turn.wait_inactive().await;
                        return Ok(());
                    }
                    crate::handle::Withdrawal::Interrupted => {
                        self.turn.wait_inactive().await;
                        return Ok(());
                    }
                    crate::handle::Withdrawal::Refused => {}
                }
            }
            // An abort before Copilot starts the accepted input's turn does not prevent that turn,
            // so the abort waits for the start. A turn that has not started within the grace is
            // aborted anyway, as Copilot then discards input it still queues.
            let _ = tokio::time::timeout(NATIVE_START_GRACE, self.turn.wait_native_start()).await;
            if self.turn.is_active() {
                crate::operation::wait(session.abort()).await.unwrap_or_else(Err)?;
            }
            self.turn.wait_inactive().await;
            Ok(())
        };
        // Bound native settlement, not host callbacks: an abort receipt alone proves no terminal state.
        let result = match tokio::time::timeout(std::time::Duration::from_secs(10), interrupt).await
        {
            Ok(result) => result,
            Err(error) => Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Timeout,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            )
            .with_source(error)),
        };
        if result.is_err() && self.turn.is_active() {
            session
                .generation
                .fail(forge_provider_api::ObservationFailure::LifecycleUnavailable);
        }
        result
    }
}
