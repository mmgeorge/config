use super::{AcpBinding, AcpProvider};
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperationError, ProviderErrorKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{failure, operation_failure};

impl AcpProvider {
    /// Apply complete defaults to settled history while preserving its public binding.
    async fn configure_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        let thread = self.binding(binding, ProviderOperation::ThreadConfigure)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        if thread.has_active_prompt() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let _operation = thread.operation.lock().await;
        thread.sink.check()?;
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        if thread.has_active_prompt() || thread.native.callbacks().has_active_turn().await {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        validate_configuration(&configuration.model, &configuration.access)?;
        let resources_changed = !same_resources(&thread.selection, &configuration.resources);
        if resources_changed {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ResourceSelection,
            )
            .into());
        }
        let stored_model = thread.native_model.lock().await.clone();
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
        *thread.native_model.lock().await = configuration.model.clone();
        if let Err(cause) =
            thread.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            thread.invalidate(cause.clone()).await;
            return Err(cause);
        }
        let capabilities = thread.capabilities().await;
        if let Err(cause) =
            thread.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            thread.invalidate(cause.clone()).await;
            return Err(cause);
        }
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities,
            watermark: thread.sink.watermark(),
        })
    }
}

/// Resolve provider-default resets from the native snapshot captured before task overrides.
pub(super) fn resolve_native_model(
    initial: &forge_provider_api::ModelSelection,
    requested: &forge_provider_api::ModelSelection,
    retained: &forge_provider_api::ModelSelection,
    models: &[forge_provider_api::ProviderModel],
) -> Result<forge_provider_api::ModelSelection, ProviderError> {
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
    use forge_provider_api::ReasoningSelection;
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

/// Reject unsupported native controls before allocating profiles or changing history ownership.
pub(super) fn validate_configuration(
    model: &forge_provider_api::session::ModelSelection,
    access: &forge_provider_api::access::AccessPolicy,
) -> Result<(), ProviderError> {
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
    if access.sandbox {
        return Err(UnsupportedCapabilityError(ProviderFeature::OsSandbox).into());
    }
    if access.isolation_mode.is_some() {
        return Err(UnsupportedCapabilityError(ProviderFeature::IsolationMode).into());
    }
    validate_model_selection(model)
}

/// Reject model shapes that ACP cannot encode without contacting the peer.
fn validate_model_selection(
    requested: &forge_provider_api::session::ModelSelection,
) -> Result<(), ProviderError> {
    use forge_provider_api::ServiceTier;
    if requested.service_tier != ServiceTier::Standard {
        return Err(forge_provider_api::capability::UnsupportedCapabilityError(
            forge_provider_api::capability::ProviderFeature::ServiceTier,
        )
        .into());
    }
    if requested.context_window.is_some() {
        return Err(forge_provider_api::capability::UnsupportedCapabilityError(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok(())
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

    validate_model_selection(requested)?;
    let models = thread.native.models().await;
    let resolved = resolve_native_model(
        thread.native.initial_model(),
        requested,
        retained,
        &models,
    )?;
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
            crate::thread::ConfigureError::InvalidSelection(message) => {
                ProviderError::from_failure(
                    ProviderOperationError::new(
                        ProviderOperation::ThreadConfigure,
                        ProviderErrorKind::Protocol,
                    )
                    .at_phase(
                        ProviderPhase::TransportSetup,
                        FailureDisposition::Invalidated,
                    ),
                    Some(message.to_owned()),
                )
            }
            crate::thread::ConfigureError::Protocol(message) => ProviderError::from_failure(
                ProviderOperationError::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::Protocol,
                )
                .at_phase(
                    ProviderPhase::TransportSetup,
                    FailureDisposition::Invalidated,
                ),
                Some(message),
            ),
        })?;
    match outcome {
        crate::thread::ConfigurationOutcome::Configured => Ok(()),
        crate::thread::ConfigurationOutcome::Cancelled => Err(ProviderError::Cancelled),
        crate::thread::ConfigurationOutcome::ModelOnly => {
            // Record the confirmed model so a successor can restore its own defaults.
            thread.native_model.lock().await.model = requested.model.clone();
            Err(ProviderError::Cancelled)
        }
    }
}

/// Only native overrides and explicit launches affect ACP after discovery.
fn same_resources(
    current: &forge_provider_api::session::ResourceOverrides,
    desired: &forge_provider_api::session::ResourceOverrides,
) -> bool {
    current.native_agents == desired.native_agents
        && current.skill_overrides == desired.skill_overrides
        && current.mcp_overrides == desired.mcp_overrides
        && current.mcp == desired.mcp
}

pub(super) async fn thread_configure(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    configuration: forge_provider_api::SessionConfiguration,
) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let payload = (binding.clone(), configuration.clone());
    let worker_context = context.clone();
    adapter
        .operations
        .configure
        .observe(
            context,
            ProviderOperation::ThreadConfigure,
            payload,
            async move {
                provider
                    .configure_session(worker_context, &binding, configuration)
                    .await
            },
            move |interruption| {
                cleanup_provider.interrupt_binding(
                    cleanup_binding,
                    ProviderOperation::ThreadConfigure,
                    interruption,
                    ProviderPhase::TransportSetup,
                )
            },
        )
        .await
}
