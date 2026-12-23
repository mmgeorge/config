//! Submit steering to the active Claude invocation.

use super::ClaudeProvider;
use super::input::{DeliveryTurn, deliver_input, user_text};
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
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
                        .steer_session(worker_context, &binding, request)
                        .await
                },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::TurnSteer,
                        interruption,
                        ProviderPhase::Observation,
                    )
                },
            )
            .await
    }

    /// Deliver steering into the exact running invocation.
    async fn steer_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::session::SteeringAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let session = self.binding(binding, ProviderOperation::TurnSteer)?;
        let _steering = session.steering.read().await;
        session
            .state
            .ensure_admission(ProviderOperation::TurnSteer)?;
        // The steered turn's interrupt bounds the steer's delivery as it bounds the prompt's.
        let cancellation = session
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| {
                request.scope.thread_id == session.owner && active.scope == request.scope
            })
            .map(|active| active.cancellation.clone())
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        // A steered input carries its own elements, such as a question response, and no
        // standing context.
        let content = crate::transport::conversation::input_blocks(
            [
                forge_provider_api::forge::input_block(&request.input),
                user_text(&request.input),
            ]
            .into_iter()
            .filter(|text| !text.is_empty())
            .collect(),
            &request.attachments,
        );
        let receipt = request.delivery.receipt().cloned();
        let submission_id = request.delivery.submission_id().cloned();
        let covered_input = receipt
            .as_ref()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        session.sink.check()?;
        let uuid = uuid::Uuid::new_v4().to_string();
        let mut observer = match session.state.track_command(&uuid, true).await {
            Ok(observer) => observer,
            Err(_) => {
                // The turn already ended; Harness delivers the input as a new turn instead.
                let cause = ProviderError::InputNotConsumed(Some(Box::new(
                    ProviderFailure::new(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::Rejected,
                    )
                    .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged)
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
            session.state.record_steering(
                &uuid,
                submission_id.clone(),
                request.scope.clone(),
                user_text(&request.input),
            );
        }
        let session_id = session.conversation.id().to_owned();
        let delivered = deliver_input(
            &session,
            ProviderOperation::TurnSteer,
            UserInput::composed(uuid.clone(), content),
            &session_id,
            receipt.as_ref(),
            DeliveryTurn {
                dispatch: None,
                cancellation: &cancellation,
            },
            &mut observer,
        )
        .await;
        if let Err(error) = delivered {
            session.state.forget_command(&uuid).await;
            // A written steer the CLI never acknowledged leaves its consumption unknown.
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Invalidated)
            {
                session.invalidate(error.clone()).await;
            }
            return Err(error);
        }
        if let Some(input) = covered_input
            && let Err(error) = session.cover_input(&request.scope, input)
        {
            session.invalidate(error.clone()).await;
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
