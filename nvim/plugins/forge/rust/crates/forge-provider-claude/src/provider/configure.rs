//! Apply model, resource, access and thread name changes.

use super::{ClaudeBinding, ClaudeProvider};
use crate::process::McpServer;
use crate::transport::wire::control::OutboundControl;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{failure, operation_failure};
use std::collections::BTreeMap;
use std::sync::Arc;

impl ClaudeProvider {
    pub(super) fn queue_thread_name(&self, binding: &BindingId, name: &str) {
        let Ok(bound) = self.binding(binding, ProviderOperation::ThreadConfigure) else {
            return;
        };
        let target = Arc::downgrade(&bound);
        bound.name.request(name, move |title| async move {
            if let Some(bound) = target.upgrade()
                && bound.events.is_admitting()
            {
                let request = OutboundControl::RenameSession {
                    title,
                    source: "host",
                };
                let _ = bound
                    .thread
                    .acknowledge(ProviderOperation::ThreadConfigure, request)
                    .await;
            }
        });
    }

    pub(super) async fn configure_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let payload = (binding.clone(), configuration.clone());
        let worker_context = context.clone();
        self.operations
            .configure
            .observe(
                context,
                ProviderOperation::ThreadConfigure,
                payload,
                async move {
                    provider
                        .apply_thread_configuration(worker_context, &binding, configuration)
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

    /// Apply complete defaults to settled history while preserving its public binding.
    async fn apply_thread_configuration(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        let bound = self.binding(binding, ProviderOperation::ThreadConfigure)?;
        let mut configuration = configuration;
        configuration.resources.native_agents &= bound.interactive;
        bound
            .events
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        bound
            .require_idle(ProviderOperation::ThreadConfigure)
            .await?;
        let _operation = bound.operation.lock().await;
        bound.sink.check()?;
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        bound
            .events
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        bound
            .require_idle(ProviderOperation::ThreadConfigure)
            .await?;
        validate_configuration(&configuration.model, &configuration.access)?;
        if bound.binding.provider_session_id.is_none()
            && configuration.resources != Default::default()
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Policy,
            ));
        }
        let servers = mcp_servers(
            ProviderOperation::ThreadConfigure,
            &configuration.resources.mcp,
        )?;
        let resources = &configuration.resources;
        let selection = bound.selection.lock().await;
        let restart = selection.native_agents != resources.native_agents
            || selection.skill_overrides != resources.skill_overrides
            || selection.mcp_overrides != resources.mcp_overrides;
        let mcp_changed = selection.mcp != resources.mcp;
        drop(selection);
        let model = configuration.model.model.as_deref().unwrap_or("default");
        let effort = resolve_effort(&bound, &configuration.model).await?;
        let result = if restart {
            bound
                .thread
                .reconfigure(
                    model,
                    effort,
                    servers,
                    crate::process::ResourceSettings::new(resources),
                    &bound.cleanup,
                )
                .await
        } else {
            configure_in_place(
                &bound,
                model,
                effort.as_deref(),
                mcp_changed.then_some(servers),
            )
            .await
        };
        if let Err(error) = result {
            let error = operation_failure(
                ProviderOperation::ThreadConfigure,
                &error,
                ProviderPhase::TransportSetup,
                FailureDisposition::Invalidated,
            );
            bound.invalidate(error.clone()).await;
            return Err(error);
        }
        *bound.selection.lock().await = configuration.resources.clone();
        if let Err(cause) =
            bound.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            bound.invalidate(cause.clone()).await;
            return Err(cause);
        }
        let capabilities = bound.capabilities().await;
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities,
            watermark: bound.sink.watermark(),
        })
    }
}

async fn configure_in_place(
    bound: &ClaudeBinding,
    model: &str,
    effort: Option<&str>,
    servers: Option<BTreeMap<String, McpServer>>,
) -> Result<(), ProviderError> {
    bound
        .thread
        .configure(Some(model), effort, false)
        .await?;
    if let Some(servers) = servers {
        bound.thread.configure_mcp(servers).await?;
    }
    Ok(())
}

/// Reject unsupported native controls before launching a thread.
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

fn validate_model_selection(
    requested: &forge_provider_api::session::ModelSelection,
) -> Result<(), ProviderError> {
    if requested.service_tier != forge_provider_api::ServiceTier::Standard {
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

/// Get the CLI effort level for a reasoning selection.
pub(super) fn effort_level(
    reasoning: &forge_provider_api::ReasoningSelection,
) -> Option<String> {
    match reasoning {
        forge_provider_api::ReasoningSelection::Default => None,
        forge_provider_api::ReasoningSelection::Level(level) => Some(level.clone()),
        forge_provider_api::ReasoningSelection::Lowest => Some("low".into()),
    }
}

/// Apply one invocation's model, effort, and permission mode before its prompt is written.
pub(super) async fn configure_model(
    bound: &ClaudeBinding,
    requested: &forge_provider_api::session::ModelSelection,
    mode: forge_provider_api::ExecutionMode,
) -> Result<(), ProviderError> {
    let effort = resolve_effort(bound, requested).await?;
    bound
        .thread
        .configure(
            Some(requested.model.as_deref().unwrap_or("default")),
            effort.as_deref(),
            mode == forge_provider_api::ExecutionMode::Planning,
        )
        .await
}

async fn resolve_effort(
    bound: &ClaudeBinding,
    requested: &forge_provider_api::session::ModelSelection,
) -> Result<Option<String>, ProviderError> {
    use forge_provider_api::ReasoningSelection;
    validate_model_selection(requested)?;
    let models = bound.thread.models().await;
    let model = requested.model.as_deref().unwrap_or("default");
    let Some(selected) = models.iter().find(|candidate| candidate.id == model) else {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
        ));
    };
    let effort = match &requested.reasoning {
        ReasoningSelection::Default => None,
        ReasoningSelection::Level(level) => {
            if !selected.reasoning.contains(level) {
                return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                    forge_provider_api::capability::ProviderFeature::EffortSelection,
                )
                .into());
            }
            Some(level.clone())
        }
        ReasoningSelection::Lowest => Some(selected.reasoning.first().cloned().ok_or(
            forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::EffortSelection,
            ),
        )?),
    };
    Ok(effort)
}

/// Encode admitted MCP launches in the CLI wire format.
pub(super) fn mcp_servers(
    operation: ProviderOperation,
    launches: &[forge_provider_api::session::McpLaunch],
) -> Result<BTreeMap<String, McpServer>, ProviderError> {
    use forge_provider_api::session::McpTransport;
    let mut servers = BTreeMap::new();
    for launch in launches {
        if launch.name == crate::tools::targets::HOST_TOOL_SERVER
            || servers.contains_key(&launch.name)
        {
            return Err(failure(operation, ProviderErrorKind::Rejected));
        }
        if launch.timeout.is_some()
            || launch.working_directory.is_some()
            || matches!(
                launch.tools,
                Some(forge_provider_api::session::McpToolSelection::Only(_))
            )
        {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::McpLaunchRequirements,
            )
            .into());
        }
        let config = match &launch.transport {
            McpTransport::Stdio {
                command,
                arguments,
                environment,
            } => McpServer::Stdio {
                command: command.clone(),
                args: arguments.clone(),
                env: environment.clone(),
            },
            McpTransport::Http { url, headers } => McpServer::Http {
                url: url.clone(),
                headers: headers.clone(),
            },
            McpTransport::Sse { url, headers } => McpServer::Sse {
                url: url.clone(),
                headers: headers.clone(),
            },
        };
        servers.insert(launch.name.clone(), config);
    }
    Ok(servers)
}
