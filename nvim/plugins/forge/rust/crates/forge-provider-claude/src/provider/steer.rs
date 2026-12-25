//! Submit steering to the active Claude invocation.

use super::ClaudeProvider;
use super::input::{InputSendContext, send_input, user_text};
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperationError, ProviderErrorKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};

impl ClaudeProvider {
    pub(super) async fn steer_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::SteeringAcceptance, ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let payload = (binding.clone(), request.identity());
        let worker_context = context.clone();
        self.operations
            .steer
            .observe(
                context,
                ProviderOperation::TurnSteer,
                payload,
                async move {
                    provider
                        .send_steering(worker_context, &binding, request)
                        .await
                },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::TurnSteer,
                        interruption,
                        ProviderPhase::ReadingResult,
                    )
                },
            )
            .await
    }

    /// Send steering to the exact running invocation.
    async fn send_steering(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::session::SteeringAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let bound = self.binding(binding, ProviderOperation::TurnSteer)?;
        let _steering = bound.steering.read().await;
        bound
            .events
            .ensure_admission(ProviderOperation::TurnSteer)?;
        // The turn's interrupt also bounds the wait for a steer acknowledgement.
        let cancellation = bound
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| {
                request.scope.thread_id == bound.binding.thread_id && active.scope == request.scope
            })
            .map(|active| active.cancellation.clone())
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnSteer,
                    ProviderErrorKind::WrongInvocation,
                )
            })?;
        let receipt = request.source.receipt().cloned();
        let submission_id = request.source.submission_id().cloned();
        let covered_input = receipt
            .as_ref()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        if let Some(send) = &request.send
            && !covered_input.as_ref().is_some_and(|input| {
                send.matches(binding, &request.scope, input.submission_id(), input.attempt_id())
            })
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        bound.sink.check()?;
        let uuid = uuid::Uuid::new_v4().to_string();
        let mut command_state = match bound.events.track_command(&uuid, true).await {
            Ok(state) => state,
            Err(_) => {
                // The turn already ended; Harness delivers the input as a new turn instead.
                let cause = ProviderError::InputNotConsumed(Some(Box::new(
                    ProviderOperationError::new(
                        ProviderOperation::TurnSteer,
                        ProviderErrorKind::Rejected,
                    )
                    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged)
                    .into(),
                )));
                if let Some(receipt) = &receipt
                    && let Err(record) = receipt.clone().record_rejected(cause.clone()).await
                {
                    return Err(ProviderError::Combined {
                        primary: Box::new(cause),
                        secondary: vec![record],
                    });
                }
                return Err(cause);
            }
        };
        // Context-only steering has no submission for Harness to match, so only tracked
        // steering waits for the CLI's `started` report.
        if let Some(submission_id) = &submission_id {
            bound.events.record_steering(
                &uuid,
                submission_id.clone(),
                request.scope.clone(),
                user_text(&request.input),
            );
        }
        // Steering carries its own elements, such as a question response, without standing context.
        let content = crate::transport::wire::content::input_blocks(
            [
                forge_provider_api::forge::input_block(&request.input),
                user_text(&request.input),
            ]
            .into_iter()
            .filter(|text| !text.is_empty())
            .collect(),
            &request.attachments,
        );
        let acknowledged = send_input(
            &bound,
            ProviderOperation::TurnSteer,
            UserInput::composed(uuid.clone(), content),
            receipt.as_ref(),
            InputSendContext {
                send: request.send.as_ref(),
                cancellation: &cancellation,
            },
            &mut command_state,
        )
        .await;
        if let Err(error) = acknowledged {
            bound.events.forget_command(&uuid).await;
            // A written steer the CLI never acknowledged leaves its consumption unknown.
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Invalidated)
            {
                bound.invalidate(error.clone()).await;
            }
            return Err(error);
        }
        if let Some(input) = covered_input
            && let Err(error) = bound.settlements.cover(&request.scope, input)
        {
            bound.invalidate(error.clone()).await;
            return Err(error);
        }
        Ok(match submission_id {
            Some(submission_id) => {
                forge_provider_api::session::SteeringAcceptance::Tracked { submission_id }
            }
            None => forge_provider_api::session::SteeringAcceptance::Context,
        })
    }
}
