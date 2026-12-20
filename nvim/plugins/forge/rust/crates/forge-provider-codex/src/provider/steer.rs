//! Admit input into an existing turn and correlate its native acknowledgement.

use super::CodexProvider;
use super::input::{
    fence_unobserved_acceptance, joined, native_input_id, record_receipt_failure, user_text,
};
use super::recovery::delivery_token;
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::{BindingId, SteeringAcceptance, SteeringRequest};

impl CodexProvider {
    pub(super) async fn steer_input(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let session = self.binding(binding).await?;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        if request.scope.thread_id != session.owner {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if session.stream.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        let _admission = session.admission.lock().await;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        let (initial_turn, submissions, prompt_request) = {
            let active = session.active.lock().await;
            let Some(execution) = active.as_ref() else {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            };
            if execution.scope != request.scope
                || execution.turn_updates.borrow().is_none()
                || execution
                    .task
                    .as_ref()
                    .is_some_and(|task| task.is_finished())
            {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            }
            (
                execution.native_turn_id.clone(),
                execution.submissions.clone(),
                execution.request.clone(),
            )
        };
        let submission_id = request.delivery.submission_id().cloned();
        let receipt = request.delivery.receipt().cloned();
        let covered_input = receipt
            .as_ref()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        if let (Some(receipt), Some(submission_id)) = (&receipt, &submission_id) {
            let token = delivery_token(
                &session,
                submission_id,
                covered_input
                    .as_ref()
                    .expect("tracked steering retained its checked attempt")
                    .attempt_id(),
                ProviderOperation::TurnSteer,
            )?;
            if let Err(error) = receipt.clone().record_sending(Some(token)).await {
                return Err(record_receipt_failure(receipt.clone(), error).await);
            }
        }
        // A steered input carries its own elements, such as a question response, and no
        // standing context; they precede the user's words in the same user message.
        let prompt = joined([
            forge_provider_api::forge::input_block(&request.input),
            user_text(&request.input),
        ]);
        let expected_turn_id = session
            .active
            .lock()
            .await
            .as_ref()
            .map(|execution| execution.native_turn_id.clone())
            .unwrap_or_else(|| initial_turn.clone());
        let thread_id = session.history_id();
        let params = requests::Steer {
            thread_id: thread_id.as_str(),
            expected_turn_id: &expected_turn_id,
            input: crate::attachments::input(prompt, request.attachments.iter()),
            client_user_message_id: submission_id.as_ref().map(|id| {
                native_input_id(
                    id,
                    covered_input
                        .as_ref()
                        .expect("tracked steering retained its checked attempt")
                        .attempt_id(),
                )
            }),
        };
        let result = session
            .rpc
            .lock()
            .await
            .acknowledge("turn/steer", params, ProviderOperation::TurnSteer)
            .await;
        if let Err(error) = result {
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged && (failure.kind() == ProviderFailureKind::Rejected || failure.phase() == forge_provider_api::ProviderPhase::Admission))
            {
                if let Some(receipt) = receipt {
                    receipt.record_rejected(error.clone()).await?;
                }
                return Err(ProviderError::PreparationFailed(Box::new(error)));
            }
            let primary = if let Some(receipt) = receipt {
                record_receipt_failure(receipt, error).await
            } else {
                error
            };
            return Err(fence_unobserved_acceptance(
                &session,
                &prompt_request,
                Some(&expected_turn_id),
                primary,
            )
            .await);
        }
        if let (Some(receipt), Some(submission_id)) = (receipt, submission_id) {
            let accepted_token = match delivery_token(
                &session,
                &submission_id,
                covered_input
                    .as_ref()
                    .expect("tracked steering retained its checked attempt")
                    .attempt_id(),
                ProviderOperation::TurnSteer,
            ) {
                Ok(token) => token,
                Err(error) => {
                    return Err(fence_unobserved_acceptance(
                        &session,
                        &prompt_request,
                        Some(&expected_turn_id),
                        error,
                    )
                    .await);
                }
            };
            if let Err(error) = receipt.clone().record_accepted(Some(accepted_token)).await {
                let primary = record_receipt_failure(receipt, error).await;
                return Err(fence_unobserved_acceptance(
                    &session,
                    &prompt_request,
                    Some(expected_turn_id.as_str()),
                    primary,
                )
                .await);
            }
            let input = covered_input
                .expect("tracked steering retained its checked receipt identity before dispatch");
            submissions.lock().await.push(input);
            Ok(SteeringAcceptance::Tracked { submission_id })
        } else {
            Ok(SteeringAcceptance::Context)
        }
    }
}
