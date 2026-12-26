//! Reject options that neither dedicated provider can express natively.

use forge_provider_api::{
    ProviderError, ServiceTier,
    access::AccessPolicy,
    capability::{ProviderFeature, UnsupportedCapabilityError},
    session::ModelSelection,
};

/// Reject unsupported model and access options before anything native starts.
pub fn validate_configuration(
    model: &ModelSelection,
    access: &AccessPolicy,
) -> Result<(), ProviderError> {
    if access.sandbox {
        return Err(UnsupportedCapabilityError(ProviderFeature::OsSandbox).into());
    }
    if access.isolation_mode.is_some() {
        return Err(UnsupportedCapabilityError(ProviderFeature::IsolationMode).into());
    }
    validate_model(model)
}

/// Reject service tiers and context windows, which have no native setting.
pub fn validate_model(model: &ModelSelection) -> Result<(), ProviderError> {
    if model.service_tier != ServiceTier::Standard {
        return Err(UnsupportedCapabilityError(ProviderFeature::ServiceTier).into());
    }
    if model.context_window.is_some() {
        return Err(UnsupportedCapabilityError(ProviderFeature::ContextWindowSelection).into());
    }
    Ok(())
}
