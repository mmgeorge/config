//! Admit input into an existing turn and correlate its native acknowledgement.

use super::CodexProvider;
use super::input::{
    interrupt_and_fence, joined, native_input_id, record_receipt_failure, user_text,
};
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::session::{BindingId, SteeringRequest};

impl CodexProvider {
    pub(super) async fn steer_input(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let session = self.binding(binding).await?;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        if request.scope.thread_id != session.owner {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        if session.stream.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::ResourceConflict,
            ));
        }
        let _admission = session.admission.lock().await;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        let initial_turn = {
            let active = session.active.lock().await;
            let Some(execution) = active.as_ref() else {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderErrorKind::WrongInvocation,
                ));
            };
            if execution.scope != request.scope || execution.has_ended() {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderErrorKind::WrongInvocation,
                ));
            }
            execution.native_turn_id.clone()
        };
        let receipt = request.receipt;
        let submission_id = receipt.id().clone();
        let attempt_id = receipt.attempt_id()?;
        if let Err(error) = receipt.clone().record_sending().await {
            return Err(record_receipt_failure(receipt, error).await);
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
            client_user_message_id: native_input_id(&submission_id, &attempt_id),
        };
        let result = session
            .rpc
            .lock()
            .await
            .acknowledge("turn/steer", params, ProviderOperation::TurnSteer)
            .await;
        if let Err(error) = result {
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged && (failure.kind() == ProviderErrorKind::Rejected || failure.phase() == forge_provider_api::ProviderPhase::Admission))
            {
                receipt.record_rejected(error.clone()).await?;
                return Err(ProviderError::InputNotConsumed(Some(Box::new(error))));
            }
            let primary = record_receipt_failure(receipt, error).await;
            return Err(interrupt_and_fence(&session, &expected_turn_id, primary).await);
        }
        if let Err(error) = receipt.clone().record_accepted().await {
            let primary = record_receipt_failure(receipt, error).await;
            return Err(interrupt_and_fence(&session, &expected_turn_id, primary).await);
        }
        let covered = forge_provider_api::CoveredInput::new(submission_id, attempt_id);
        if let Err(error) = session.settlements.cover(&request.scope, covered) {
            return Err(interrupt_and_fence(&session, &expected_turn_id, error).await);
        }
        Ok(())
    }
}
