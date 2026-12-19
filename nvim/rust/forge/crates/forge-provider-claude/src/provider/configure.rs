//! Apply model, resource, access and session name changes.

use super::{ClaudeBinding, ClaudeProvider};
use crate::process::McpServer;
use crate::transport::wire::control::OutboundControl;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{failure, operation_failure};
use std::collections::BTreeMap;
use std::sync::Arc;

impl ClaudeProvider {
    pub(super) fn rename_session(&self, binding: &BindingId, name: &str) {
        let Ok(session) = self.binding(binding, ProviderOperation::ThreadConfigure) else {
            return;
        };
        let target = Arc::downgrade(&session);
        session.name.request(name, move |title| async move {
            if let Some(session) = target.upgrade()
                && session.state.is_admitting()
            {
                let request = OutboundControl::RenameSession {
                    title,
                    source: "host",
                };
                let _ = session
                    .conversation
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

    /// Apply complete defaults to settled history while preserving its public binding.
    async fn configure_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        let session = self.binding(binding, ProviderOperation::ThreadConfigure)?;
        let mut configuration = configuration;
        configuration.resources.native_agents &= session.interactive;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        session
            .require_idle(ProviderOperation::ThreadConfigure)
            .await?;
        let _operation = session.operation.lock().await;
        session.sink.check()?;
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadConfigure)?;
        session
            .require_idle(ProviderOperation::ThreadConfigure)
            .await?;
        validate_configuration(&configuration.model, &configuration.access)?;
        if session.binding.provider_session_id.is_none()
            && configuration.resources != Default::default()
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        let servers = mcp_servers(
            ProviderOperation::ThreadConfigure,
            &configuration.resources.mcp,
        )?;
        let resources_changed =
            !same_resources(&*session.selection.lock().await, &configuration.resources);
        if let Err(error) = configure_model(
            &session,
            &configuration.model,
            forge_provider_api::ExecutionMode::Default,
        )
        .await
        {
            if matches!(&error, ProviderError::Unsupported(_))
                || matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Unchanged)
            {
                return Err(error);
            }
            let error = operation_failure(
                ProviderOperation::ThreadConfigure,
                &error,
                ProviderPhase::Preparation,
                FailureDisposition::Invalidated,
            );
            session.invalidate(error.clone()).await;
            return Err(error);
        }
        if resources_changed {
            let profile = crate::profile::create(
                &self.runtime_root,
                &session.cleanup,
                &configuration.resources,
                ProviderOperation::ThreadConfigure,
            )?;
            if let Err(error) = session
                .conversation
                .reconfigure(
                    servers,
                    profile.as_ref().map(|profile| profile.path().to_owned()),
                    crate::process::ResourceSettings::new(&configuration.resources),
                    &session.cleanup,
                )
                .await
            {
                let error = operation_failure(
                    ProviderOperation::ThreadConfigure,
                    &error,
                    ProviderPhase::Preparation,
                    FailureDisposition::Invalidated,
                );
                session.invalidate(error.clone()).await;
                return Err(error);
            }
            let previous = std::mem::replace(&mut *session.profile.lock().await, profile);
            if let Some(previous) = previous
                && let Err(error) = previous.close(ProviderOperation::ThreadConfigure).await
            {
                let cause = operation_failure(
                    ProviderOperation::ThreadConfigure,
                    &error,
                    ProviderPhase::Collection,
                    FailureDisposition::Invalidated,
                );
                session.invalidate(cause.clone()).await;
                return Err(cause);
            }
        }
        *session.selection.lock().await = configuration.resources.clone();
        *session.native_model.lock().await = configuration.model.clone();
        if let Err(cause) =
            session.ensure_current_result(&context, ProviderOperation::ThreadConfigure)
        {
            session.invalidate(cause.clone()).await;
            return Err(cause);
        }
        let capabilities = session.capabilities().await;
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities,
            watermark: session.sink.watermark(),
        })
    }
}

/// Reject native controls this adapter cannot apply before allocating profiles or history.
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

fn validate_model_selection(
    requested: &forge_provider_api::session::ModelSelection,
) -> Result<(), ProviderError> {
    if requested.service_tier != forge_provider_api::ServiceTier::Standard {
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

/// Get the CLI effort level for a reasoning selection.
pub(super) fn effort_level(
    reasoning: &forge_provider_api::generation::ReasoningSelection,
) -> Option<String> {
    match reasoning {
        forge_provider_api::generation::ReasoningSelection::Default => None,
        forge_provider_api::generation::ReasoningSelection::Level(level) => Some(level.clone()),
        forge_provider_api::generation::ReasoningSelection::Lowest => Some("low".into()),
    }
}

/// Apply one invocation's model, effort, and permission mode before its prompt is written.
pub(super) async fn configure_model(
    session: &ClaudeBinding,
    requested: &forge_provider_api::session::ModelSelection,
    mode: forge_provider_api::ExecutionMode,
) -> Result<(), ProviderError> {
    use forge_provider_api::generation::ReasoningSelection;
    validate_model_selection(requested)?;
    let models = session.conversation.models().await;
    let model = requested.model.as_deref().unwrap_or("default");
    let Some(selected) = models.iter().find(|candidate| candidate.id == model) else {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        ));
    };
    let effort = match &requested.reasoning {
        ReasoningSelection::Default => None,
        ReasoningSelection::Level(level) => {
            if !selected.reasoning.contains(level) {
                return Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::EffortSelection,
                )
                .into());
            }
            Some(level.as_str())
        }
        ReasoningSelection::Lowest => Some(selected.reasoning.first().map(String::as_str).ok_or(
            forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::EffortSelection,
            ),
        )?),
    };
    session
        .conversation
        .configure(
            Some(model),
            effort,
            mode == forge_provider_api::ExecutionMode::Planning,
        )
        .await
}

/// Encode admitted MCP launches in the CLI's `--mcp-config` format.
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
            return Err(failure(operation, ProviderFailureKind::Rejected));
        }
        if launch.timeout.is_some()
            || launch.working_directory.is_some()
            || matches!(
                launch.tools,
                Some(forge_provider_api::session::McpToolSelection::Only(_))
            )
        {
            return Err(forge_provider_api::capability::UnsupportedCapability(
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

fn same_resources(
    current: &forge_provider_api::session::ResourceOverrides,
    desired: &forge_provider_api::session::ResourceOverrides,
) -> bool {
    current.native_agents == desired.native_agents
        && current.skill_overrides == desired.skill_overrides
        && current.mcp_overrides == desired.mcp_overrides
        && current.mcp == desired.mcp
}
