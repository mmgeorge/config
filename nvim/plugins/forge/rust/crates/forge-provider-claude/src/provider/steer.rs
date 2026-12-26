//! Submit steering to the active Claude invocation.

use super::ClaudeProvider;
use super::input::{InputSendContext, send_input};
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::without_cleanup;
use forge_provider_runtime::prompt::user_text;

impl ClaudeProvider {
    pub(super) async fn steer_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let worker_context = context.clone();
        self.bindings
            .operations
            .run(
                context,
                ProviderOperation::TurnSteer,
                async move {
                    provider
                        .send_steering(worker_context, &binding, request)
                        .await
                },
                without_cleanup(
                    ProviderOperation::TurnSteer,
                    ProviderPhase::ReadingResult,
                    FailureDisposition::Uncertain,
                ),
            )
            .await
    }

    /// Send steering to the exact running invocation.
    async fn send_steering(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let bound = self.bindings.get(binding, ProviderOperation::TurnSteer)?;
        let _steering = bound.steering.read().await;
        bound
            .gate()
            .ensure_admission(ProviderOperation::TurnSteer)?;
        // The turn's interrupt also bounds the wait for a steer acknowledgement.
        let cancellation = bound.prompt(&request.scope).ok_or_else(|| {
            failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            )
        })?;
        let receipt = &request.receipt;
        let submission_id = receipt.id().clone();
        let covered_input = request.covered_input(binding)?;
        bound.sink.check()?;
        let uuid = uuid::Uuid::new_v4().to_string();
        let mut command_state = match bound.native.events.track_command(&uuid, true).await {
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
                if let Err(record) = receipt.clone().record_rejected(cause.clone()).await {
                    return Err(cause.with_secondary(record));
                }
                return Err(cause);
            }
        };
        bound.native.events.record_steering(
            &uuid,
            submission_id,
            request.scope.clone(),
            user_text(&request.input),
        );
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
            receipt,
            InputSendContext {
                send: request.send.as_ref(),
                cancellation: &cancellation,
            },
            &mut command_state,
        )
        .await;
        if let Err(error) = acknowledged {
            bound.native.events.forget_command(&uuid).await;
            // A written steer the CLI never acknowledged leaves its consumption unknown.
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Invalidated)
            {
                bound.invalidate(error.clone()).await;
            }
            return Err(error);
        }
        if let Err(error) = bound.settlements.cover(&request.scope, covered_input) {
            bound.invalidate(error.clone()).await;
            return Err(error);
        }
        Ok(())
    }
}
