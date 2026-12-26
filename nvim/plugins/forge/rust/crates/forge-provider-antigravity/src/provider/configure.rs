use super::{AcpBinding, AntigravityProvider};
use crate::thread::AcpThread;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
};
use forge_provider_runtime::dedicated::{validate_configuration, validate_model};
use forge_provider_runtime::error::{failure, operation_failure};

impl AntigravityProvider {
    pub(super) async fn configure_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::ThreadConfigure;
        let provider = self.clone();
        let target = binding.clone();
        let worker_context = context.clone();
        self.bindings
            .change(context, OPERATION, binding, async move {
                provider
                    .apply_configuration(worker_context, &target, configuration)
                    .await
            })
            .await
    }

    /// Apply complete defaults to settled history while preserving its public binding.
    async fn apply_configuration(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let thread = self
            .bindings
            .get(binding, ProviderOperation::ThreadConfigure)?;
        let _operation = thread
            .lock_idle(&context, ProviderOperation::ThreadConfigure)
            .await?;
        validate_configuration(&configuration.model, &configuration.access)?;
        let resources_changed = !same_resources(&thread.native.selection, &configuration.resources);
        if resources_changed {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ResourceSelection,
            )
            .into());
        }
        let stored_model = thread.native.model.lock().await.clone();
        if let Err(error) = configure_model(
            &thread,
            &configuration.model,
            &stored_model,
            forge_provider_api::ExecutionMode::Default,
            None,
        )
        .await
        {
            if matches!(&error, ProviderError::Unsupported(_))
                || matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
            {
                return Err(error);
            }
            let error = operation_failure(
                ProviderOperation::ThreadConfigure,
                &error,
                forge_provider_api::ProviderPhase::TransportSetup,
                forge_provider_api::FailureDisposition::Invalidated,
            );
            thread.invalidate(error.clone()).await;
            return Err(error);
        }
        *thread.native.model.lock().await = configuration.model.clone();
        let capabilities = capabilities(&thread.native).await;
        thread
            .finish_configuration(&context, configuration, capabilities)
            .await
    }
}

/// Resolve provider-default resets from the native snapshot captured before task overrides.
pub(super) fn resolve_native_model(
    initial: &forge_provider_api::ModelSelection,
    requested: &forge_provider_api::ModelSelection,
    retained: &forge_provider_api::ModelSelection,
    models: &[forge_provider_api::ProviderModel],
) -> Result<forge_provider_api::ModelSelection, ProviderError> {
    use forge_provider_api::ReasoningSelection;
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
    let mut resolved = requested.clone();
    let resetting_effort = requested.reasoning == ReasoningSelection::Default
        && retained.reasoning != ReasoningSelection::Default;
    if requested.model.is_none() && (retained.model.is_some() || resetting_effort) {
        let feature = if retained.model.is_some() {
            ProviderFeature::ModelDefaultReset
        } else {
            ProviderFeature::ReasoningDefaultReset
        };
        resolved.model = Some(
            initial
                .model
                .clone()
                .ok_or(UnsupportedCapabilityError(feature))?,
        );
    }
    if resetting_effort
        && (requested.model.is_none()
            || resolved.model.as_ref() == retained.model.as_ref().or(initial.model.as_ref()))
        && let Some(model) = models
            .iter()
            .find(|model| resolved.model.as_deref() == Some(model.id.as_str()))
        && !model.reasoning.is_empty()
    {
        // Only the opening model has a known effort to restore on an explicit reset.
        if initial.model.as_deref() != Some(model.id.as_str())
            || !matches!(&initial.reasoning, ReasoningSelection::Level(level) if model.reasoning.contains(level))
        {
            return Err(UnsupportedCapabilityError(ProviderFeature::ReasoningDefaultReset).into());
        }
        resolved.reasoning = initial.reasoning.clone();
    }
    Ok(resolved)
}

/// Derive current support from the native handshake and retained catalog.
pub(super) async fn capabilities(
    native: &AcpThread,
) -> forge_provider_api::capability::CapabilityManifest {
    if let Some(manifest) = native.callbacks().effective_capabilities().await {
        return manifest;
    }
    let mut descriptor = crate::REGISTRATION.registration().descriptor();
    descriptor.capability = native.capabilities(descriptor.capability).await;
    let mut manifest =
        forge_provider_api::capability::CapabilityManifest::from_descriptor(descriptor);
    manifest.provider_version = native.version();
    manifest
}

/// Apply one invocation's supported ACP model and reasoning choices before prompt dispatch.
pub(super) async fn configure_model(
    thread: &AcpBinding,
    requested: &forge_provider_api::session::ModelSelection,
    retained: &forge_provider_api::session::ModelSelection,
    mode: forge_provider_api::ExecutionMode,
    cancellation: Option<&crate::transport::PromptCancellation>,
) -> Result<(), ProviderError> {
    use forge_provider_api::ReasoningSelection;

    validate_model(requested)?;
    let models = thread.native.models().await;
    let resolved =
        resolve_native_model(thread.native.initial_model(), requested, retained, &models)?;
    let selected_model = match resolved.model.as_deref() {
        Some(model) => {
            if !models.iter().any(|candidate| candidate.id == model) {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::Rejected,
                ));
            }
            Some(model)
        }
        None => models
            .iter()
            .find(|model| model.is_default)
            .map(|model| model.id.as_str()),
    };
    if let ReasoningSelection::Level(level) = &resolved.reasoning
        && !selected_model
            .and_then(|id| models.iter().find(|model| model.id == id))
            .is_some_and(|model| model.reasoning.contains(level))
    {
        return Err(forge_provider_api::capability::UnsupportedCapabilityError(
            forge_provider_api::capability::ProviderFeature::EffortSelection,
        )
        .into());
    }
    let effort = match &resolved.reasoning {
        ReasoningSelection::Default => None,
        ReasoningSelection::Level(level) => Some(level.as_str()),
        ReasoningSelection::Lowest => {
            let reasoning = selected_model
                .and_then(|id| models.iter().find(|model| model.id == id))
                .and_then(|model| model.reasoning.first())
                .ok_or({
                    forge_provider_api::capability::UnsupportedCapabilityError(
                        forge_provider_api::capability::ProviderFeature::EffortSelection,
                    )
                })?;
            Some(reasoning.as_str())
        }
    };
    let outcome = thread
        .native
        .configure(resolved.model.as_deref(), effort, mode, cancellation)
        .await
        .map_err(|error| match error {
            crate::thread::ConfigureError::Connection(source) => {
                crate::error::acp(source, ProviderOperation::ThreadConfigure)
            }
            crate::thread::ConfigureError::Provider(source) => source,
            crate::thread::ConfigureError::Unsupported(source) => source.into(),
            crate::thread::ConfigureError::Json(source) => ProviderError::failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Protocol,
            )
            .with_source(source),
            crate::thread::ConfigureError::Protocol(message) => ProviderError::from_failure(
                ProviderOperationError::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::Protocol,
                )
                .at_phase(
                    ProviderPhase::TransportSetup,
                    FailureDisposition::Invalidated,
                ),
                Some(message.to_owned()),
            ),
        })?;
    match outcome {
        crate::thread::ConfigurationOutcome::Configured => Ok(()),
        crate::thread::ConfigurationOutcome::Cancelled => Err(ProviderError::Cancelled),
        crate::thread::ConfigurationOutcome::ModelOnly => {
            // Record the confirmed model so a successor can restore its own defaults.
            thread.native.model.lock().await.model = requested.model.clone();
            Err(ProviderError::Cancelled)
        }
    }
}

/// Only native overrides affect ACP after discovery.
fn same_resources(
    current: &forge_provider_api::session::ResourceOverrides,
    desired: &forge_provider_api::session::ResourceOverrides,
) -> bool {
    current.native_agents == desired.native_agents
        && current.skill_overrides == desired.skill_overrides
        && current.mcp_overrides == desired.mcp_overrides
}
