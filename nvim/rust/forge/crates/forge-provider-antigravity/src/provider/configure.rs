use super::{AcpBinding, AcpProvider};
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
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
        let session = self.binding(binding, ProviderOperation::ThreadConfigure)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        if session.has_active_prompt() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let _operation = session.operation.lock().await;
        session.sink.check()?;
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        if session.has_active_prompt() || session.state.has_active_work().await {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        validate_configuration(&configuration.model, &configuration.access)?;
        let resources_changed =
            !same_resources(&*session.selection.lock().await, &configuration.resources);
        if resources_changed {
            return Err(forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::ResourceSelection,
            )
            .into());
        }
        let stored_model = session.native_model.lock().await.clone();
        if let Err(error) = configure_model(
            &session,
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
                forge_provider_api::ProviderPhase::Preparation,
                forge_provider_api::FailureDisposition::Invalidated,
            );
            session.invalidate(error.clone()).await;
            return Err(error);
        }
        *session.native_model.lock().await = configuration.model.clone();
        if let Err(cause) =
            session.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            session.invalidate(cause.clone()).await;
            return Err(cause);
        }
        let capabilities = session.capabilities().await;
        if let Err(cause) =
            session.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            session.invalidate(cause.clone()).await;
            return Err(cause);
        }
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities,
            watermark: session.sink.watermark(),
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
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
    use forge_provider_api::generation::ReasoningSelection;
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
                .ok_or(UnsupportedCapability(feature))?,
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
            return Err(UnsupportedCapability(ProviderFeature::ReasoningDefaultReset).into());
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
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
    if access.sandbox {
        return Err(UnsupportedCapability(ProviderFeature::OsSandbox).into());
    }
    if access.isolation_mode.is_some() {
        return Err(UnsupportedCapability(ProviderFeature::IsolationMode).into());
    }
    validate_model_selection(model)
}

/// Reject model shapes that ACP cannot encode without contacting the peer.
fn validate_model_selection(
    requested: &forge_provider_api::session::ModelSelection,
) -> Result<(), ProviderError> {
    use forge_provider_api::ServiceTier;
    if requested.service_tier != ServiceTier::Standard {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ServiceTier,
        )
        .into());
    }
    if requested.context_window.is_some() {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok(())
}

/// Apply one invocation's supported ACP model and reasoning choices before prompt dispatch.
pub(super) async fn configure_model(
    session: &AcpBinding,
    requested: &forge_provider_api::session::ModelSelection,
    retained: &forge_provider_api::session::ModelSelection,
    mode: forge_provider_api::ExecutionMode,
    cancellation: Option<&crate::transport::PromptCancellation>,
) -> Result<(), ProviderError> {
    use forge_provider_api::generation::ReasoningSelection;

    validate_model_selection(requested)?;
    let models = session.conversation.models().await?;
    let resolved = resolve_native_model(
        session.conversation.initial_model(),
        requested,
        retained,
        &models,
    )?;
    let selected_model = match resolved.model.as_deref() {
        Some(model) => {
            if !models.iter().any(|candidate| candidate.id == model) {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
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
        return Err(forge_provider_api::capability::UnsupportedCapability(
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
                    forge_provider_api::capability::UnsupportedCapability(
                        forge_provider_api::capability::ProviderFeature::EffortSelection,
                    )
                })?;
            Some(reasoning.as_str())
        }
    };
    let outcome = session
        .conversation
        .configure(resolved.model.as_deref(), effort, mode, cancellation)
        .await
        .map_err(|error| match error {
            crate::conversation::ConfigureError::Connection(source) => {
                crate::error::acp(source, ProviderOperation::ThreadConfigure)
            }
            crate::conversation::ConfigureError::Provider(source) => source,
            crate::conversation::ConfigureError::Unsupported(source) => source.into(),
            crate::conversation::ConfigureError::Json(source) => {
                ProviderError::failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
                .with_source(source)
            }
            crate::conversation::ConfigureError::InvalidSelection(message) => {
                ProviderError::from_failure(
                    ProviderFailure::new(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Protocol,
                    )
                    .at_phase(ProviderPhase::Preparation, FailureDisposition::Invalidated),
                    Some(message.to_owned()),
                )
            }
            crate::conversation::ConfigureError::Protocol(message) => ProviderError::from_failure(
                ProviderFailure::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
                .at_phase(ProviderPhase::Preparation, FailureDisposition::Invalidated),
                Some(message),
            ),
        })?;
    match outcome {
        crate::conversation::ConfigurationOutcome::Configured => Ok(()),
        crate::conversation::ConfigurationOutcome::Cancelled => Err(ProviderError::Cancelled),
        crate::conversation::ConfigurationOutcome::ModelOnly => {
            // Record the confirmed model so a successor can restore its own defaults.
            session.native_model.lock().await.model = requested.model.clone();
            Err(ProviderError::Cancelled)
        }
    }
}

fn same_resources(
    current: &forge_provider_api::session::ResourceSelection,
    desired: &forge_provider_api::session::ResourceSelection,
) -> bool {
    current.skills == desired.skills
        && current.mcp.len() == desired.mcp.len()
        && current
            .mcp
            .iter()
            .zip(&desired.mcp)
            .all(|(current, desired)| {
                if current.name != desired.name
                    || current.timeout != desired.timeout
                    || current.working_directory != desired.working_directory
                    || current.tools != desired.tools
                {
                    return false;
                }
                match (&current.transport, &desired.transport) {
                    (
                        forge_provider_api::session::McpTransport::Stdio {
                            command: left_command,
                            arguments: left_arguments,
                            environment: left_environment,
                        },
                        forge_provider_api::session::McpTransport::Stdio {
                            command: right_command,
                            arguments: right_arguments,
                            environment: right_environment,
                        },
                    ) => {
                        left_command == right_command
                            && left_arguments == right_arguments
                            && left_environment == right_environment
                    }
                    (
                        forge_provider_api::session::McpTransport::Http {
                            url: left_url,
                            headers: left_headers,
                        },
                        forge_provider_api::session::McpTransport::Http {
                            url: right_url,
                            headers: right_headers,
                        },
                    ) => left_url == right_url && left_headers == right_headers,
                    (
                        forge_provider_api::session::McpTransport::Sse {
                            url: left_url,
                            headers: left_headers,
                        },
                        forge_provider_api::session::McpTransport::Sse {
                            url: right_url,
                            headers: right_headers,
                        },
                    ) => left_url == right_url && left_headers == right_headers,
                    _ => false,
                }
            })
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
    adapter.operations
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
                    ProviderPhase::Preparation,
                )
            },
        )
        .await
}
