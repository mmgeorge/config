//! Decide whether a failed send proves that the provider never consumed its input.

use forge_provider_api::{ProviderError, ProviderOperation};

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
