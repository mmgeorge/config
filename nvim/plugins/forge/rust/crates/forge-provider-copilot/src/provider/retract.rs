//! Reconcile an input with the native queue before withdrawing it.

use super::{CopilotProvider, RetainedRetraction};
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    InputRetractOutcome, InputRetractRequest, ProviderError, ProviderFailureKind, ProviderOperation,
};
use forge_provider_runtime::error::failure;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn retract_input(
        &self,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let operation = crate::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        let state = self
            .binding(binding, ProviderOperation::InputRetract)
            .await?;
        let weak_state = Arc::downgrade(&state);
        crate::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if let Some(retained) = state.retractions.lock().await.get(&operation_id) {
            return retained.replay(&context, &request);
        }

        if !state
            .inputs
            .lock()
            .await
            .get(&request.submission_id)
            .is_some_and(|(scope, attempt)| {
                *scope == request.scope && *attempt == request.attempt_id
            })
        {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::WrongInvocation,
            ));
        }
        if let Some(previous) = state
            .retracted_inputs
            .lock()
            .await
            .get(&request.submission_id)
        {
            let outcome = state
                .retractions
                .lock()
                .await
                .get(previous)
                .map(|retained| retained.outcome.clone())
                .unwrap_or(InputRetractOutcome::Unknown);
            return Ok(if outcome == InputRetractOutcome::Unknown {
                outcome
            } else {
                InputRetractOutcome::Unavailable(
                    forge_provider_api::InputRetractUnavailable::HistoryBoundaryChanged,
                )
            });
        }
        if state
            .unconsumed
            .lock()
            .await
            .contains(&request.submission_id)
        {
            state.retractions.lock().await.insert(
                operation_id.clone(),
                RetainedRetraction {
                    context: context.clone(),
                    request: request.clone(),
                    outcome: InputRetractOutcome::NeverConsumed,
                },
            );
            return Ok(InputRetractOutcome::NeverConsumed);
        }
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::InputRetract)
            .await?;
        if !state
            .settlements
            .lock()
            .await
            .get(&request.scope)
            .is_some_and(|result| {
                result.as_ref().is_ok_and(|settlement| {
                    matches!(
                        settlement.result().outcome(),
                        forge_provider_api::turn::TurnOutcome::Interrupted
                    )
                })
            })
        {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::NotCancelled,
            ));
        }
        let target = state
            .turn
            .checked_retraction(&request.submission_id, request.boundary.as_str())
            .map_err(|error| {
                failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::Protocol,
                )
                .with_source(error)
            })?;
        let Some(target) = target else {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::HistoryBoundaryChanged,
            ));
        };
        // Record uncertainty before polling a destructive RPC; a dropped awaiter cannot replay it.
        state.retractions.lock().await.insert(
            operation_id.clone(),
            RetainedRetraction {
                context: context.clone(),
                request: request.clone(),
                outcome: InputRetractOutcome::Unknown,
            },
        );
        state
            .retracted_inputs
            .lock()
            .await
            .insert(request.submission_id.clone(), operation_id.clone());
        state.unsafe_history.store(true, Ordering::Release);
        state.callbacks.revoke();
        let session = state.session.read().await.clone();
        match session.rewind(target).await {
            Ok(()) => {
                let outcome = InputRetractOutcome::Retracted {
                    boundary: request.boundary,
                };
                state
                    .retractions
                    .lock()
                    .await
                    .get_mut(&operation_id)
                    .expect("retraction retains its admitted operation")
                    .outcome = outcome.clone();
                state.unsafe_history.store(false, Ordering::Release);
                Ok(outcome)
            }
            Err(error) => {
                if !operation.dispatched() {
                    state
                        .retracted_inputs
                        .lock()
                        .await
                        .remove(&request.submission_id);
                    state.unsafe_history.store(false, Ordering::Release);
                    return Err(error);
                }
                state.closing.store(true, Ordering::Release);
                state.callbacks.retire_all(binding).await?;
                Ok(InputRetractOutcome::Unknown)
            }
        }
    }
}
