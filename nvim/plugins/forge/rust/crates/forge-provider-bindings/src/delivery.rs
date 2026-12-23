//! Deliver prepared input and check native acknowledgements against its original identity.
use crate::binding::BindingCollection;
use forge_provider_api::{
    BindingId, OperationContext, PromptRequest, ProviderError, ProviderOperation, SteeringRequest,
    submission::DispatchObserver,
};
use std::sync::Arc;
use tokio::sync::Notify;

/// Distinguish a valid receipt from a successful native response naming another input.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DeliveryReceipt {
    Confirmed,
    Mismatched,
}

impl BindingCollection {
    /// Send the prepared prompt and validate the exact submission before committing context.
    pub async fn deliver_prompt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<DeliveryReceipt, ProviderError> {
        let expected = request.submission_id.clone();
        let accepted = self.session(binding).turn_start(context, request).await?;
        Ok(if accepted.submission_id == expected {
            DeliveryReceipt::Confirmed
        } else {
            DeliveryReceipt::Mismatched
        })
    }

    /// Send to the original active invocation and match tracked and contextual receipts separately.
    pub async fn deliver_steering(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<DeliveryReceipt, ProviderError> {
        let expected = request.delivery.submission_id().cloned();
        let accepted = self.session(binding).turn_steer(context, request).await?;
        let actual = match accepted {
            forge_provider_api::SteeringAcceptance::Tracked { submission_id } => {
                Some(submission_id)
            }
            forge_provider_api::SteeringAcceptance::Context => None,
        };
        Ok(if actual == expected {
            DeliveryReceipt::Confirmed
        } else {
            DeliveryReceipt::Mismatched
        })
    }
}

/// Retain the publication signal for a steered input whose native dispatch can precede acceptance.
pub struct SteeringHandoff {
    dispatch: Option<(Arc<Notify>, DispatchObserver)>,
}

impl SteeringHandoff {
    /// Associate the dispatch observer with the original binding, invocation and attempt.
    pub fn attach(
        binding: &BindingId,
        request: &mut SteeringRequest,
        publication: Option<Arc<Notify>>,
    ) -> Result<Self, ProviderError> {
        let dispatch = if let (Some(publication), Some(receipt)) =
            (publication, request.delivery.receipt())
        {
            let (reporter, observer) = forge_provider_api::submission::DispatchReporter::channel(
                binding.clone(),
                request.scope.clone(),
                receipt.id().clone(),
                receipt.attempt_id()?,
            );
            request.dispatch = Some(reporter);
            Some((publication, observer))
        } else {
            None
        };
        Ok(Self { dispatch })
    }

    /// Wake publication after confirmed dispatch while still waiting for the acceptance result.
    pub async fn observe(
        self,
        work: impl Future<Output = Result<DeliveryReceipt, ProviderError>>,
    ) -> Result<DeliveryReceipt, ProviderError> {
        if let Some((publication, mut observer)) = self.dispatch {
            tokio::pin!(work);
            tokio::select! {
                biased;
                handoff = observer.wait() => {
                    if handoff.is_ok() {
                        publication.notify_one();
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

/// Preserve positive native admission evidence in the owner's input-delivery result vocabulary.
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
