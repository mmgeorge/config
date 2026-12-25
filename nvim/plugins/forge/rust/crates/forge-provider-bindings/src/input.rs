//! Send prepared input and check each native acknowledgement against the request.
use crate::binding::BindingCollection;
use forge_provider_api::{
    BindingId, OperationContext, PromptRequest, ProviderError, ProviderOperation, SteeringRequest,
    submission::SendConfirmationReceiver,
};
use std::sync::Arc;
use tokio::sync::Notify;

/// Distinguish a valid receipt from a successful native response naming another input.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SendReceipt {
    Confirmed,
    Mismatched,
}

impl BindingCollection {
    /// Send the prepared prompt and validate the exact submission before committing context.
    pub async fn send_prompt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<SendReceipt, ProviderError> {
        let expected = request.submission_id.clone();
        let accepted = self.session(binding).turn_start(context, request).await?;
        Ok(if accepted.submission_id == expected {
            SendReceipt::Confirmed
        } else {
            SendReceipt::Mismatched
        })
    }

    /// Send to the original active invocation and match tracked and contextual receipts separately.
    pub async fn send_steering(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SendReceipt, ProviderError> {
        let expected = request.source.submission_id().cloned();
        let accepted = self.session(binding).turn_steer(context, request).await?;
        let actual = match accepted {
            forge_provider_api::SteeringAcceptance::Tracked { submission_id } => {
                Some(submission_id)
            }
            forge_provider_api::SteeringAcceptance::Context => None,
        };
        Ok(if actual == expected {
            SendReceipt::Confirmed
        } else {
            SendReceipt::Mismatched
        })
    }
}

/// Retain the send signal for a steered input whose native dispatch can precede acceptance.
pub struct SteeringHandoff {
    send: Option<(Arc<Notify>, SendConfirmationReceiver)>,
}

impl SteeringHandoff {
    /// Associate the send confirmation receiver with the original binding, invocation and attempt.
    pub fn attach(
        binding: &BindingId,
        request: &mut SteeringRequest,
        send_ready: Option<Arc<Notify>>,
    ) -> Result<Self, ProviderError> {
        let send = if let (Some(send_ready), Some(receipt)) =
            (send_ready, request.source.receipt())
        {
            let (reporter, confirmation) = forge_provider_api::submission::SendReporter::channel(
                binding.clone(),
                request.scope.clone(),
                receipt.id().clone(),
                receipt.attempt_id()?,
            );
            request.send = Some(reporter);
            Some((send_ready, confirmation))
        } else {
            None
        };
        Ok(Self { send })
    }

    /// Signal the caller on confirmed send while still waiting for the acceptance result.
    pub async fn observe(
        self,
        work: impl Future<Output = Result<SendReceipt, ProviderError>>,
    ) -> Result<SendReceipt, ProviderError> {
        if let Some((send_ready, mut confirmation)) = self.send {
            tokio::pin!(work);
            tokio::select! {
                biased;
                handoff = confirmation.wait() => {
                    if handoff.is_ok() {
                        send_ready.notify_one();
                    }
                    work.await
                }
                accepted = &mut work => accepted,
            }
        } else {
            work.await
        }
        .map_err(|error| input_rejection(ProviderOperation::TurnSteer, error))
    }
}

/// Report that the provider did not consume the input when admission failed before a send.
pub fn input_rejection(operation: ProviderOperation, error: ProviderError) -> ProviderError {
    if matches!(&error, ProviderError::Failure { failure, .. }
        if failure.operation() == operation
            && matches!(failure.phase(), forge_provider_api::ProviderPhase::Admission | forge_provider_api::ProviderPhase::TransportSetup)
            && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
    {
        return ProviderError::InputNotConsumed(Some(Box::new(error)));
    }
    error
}
