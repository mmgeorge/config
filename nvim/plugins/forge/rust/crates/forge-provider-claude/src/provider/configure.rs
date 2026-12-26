//! Apply model, resource, access and thread name changes.

use super::{ClaudeBinding, ClaudeProvider};
use crate::transport::wire::control::OutboundControl;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::dedicated::{validate_configuration, validate_model};
use forge_provider_runtime::error::{failure, operation_failure};
use std::sync::Arc;

impl ClaudeProvider {
    pub(super) fn queue_thread_name(&self, binding: &BindingId, name: &str) {
        let Ok(bound) = self
            .bindings
            .get(binding, ProviderOperation::ThreadConfigure)
        else {
            return;
        };
        let target = Arc::downgrade(&bound);
        bound.name.request(name, move |title| async move {
            if let Some(bound) = target.upgrade()
                && bound.gate().is_admitting()
            {
                let request = OutboundControl::RenameSession {
                    title,
                    source: "host",
                };
                let _ = bound
                    .native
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
        let target = binding.clone();
        let worker_context = context.clone();
        self.bindings
            .change(
                context,
                ProviderOperation::ThreadConfigure,
                binding,
                async move {
                    provider
                        .apply_thread_configuration(worker_context, &target, configuration)
                        .await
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
        let bound = self
            .bindings
            .get(binding, ProviderOperation::ThreadConfigure)?;
        let mut configuration = configuration;
        configuration.resources.native_agents &= bound.native.interactive;
        let _operation = bound
            .lock_idle(&context, ProviderOperation::ThreadConfigure)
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
        let resources = &configuration.resources;
        let selection = bound.native.selection.lock().await;
        let restart = selection.native_agents != resources.native_agents
            || selection.skill_overrides != resources.skill_overrides
            || selection.mcp_overrides != resources.mcp_overrides;
        drop(selection);
        let model = configuration.model.model.as_deref().unwrap_or("default");
        let effort = resolve_effort(&bound, &configuration.model).await?;
        let result = if restart {
            bound
                .native
                .thread
                .reconfigure(
                    model,
                    effort,
                    crate::process::ResourceSettings::new(resources),
                    &bound.cleanup,
                )
                .await
        } else {
            bound
                .native
                .thread
                .configure(model, effort.as_deref(), false)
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
        *bound.native.selection.lock().await = configuration.resources.clone();
        let capabilities = bound.native.capabilities().await;
        bound
            .finish_configuration(&context, configuration, capabilities)
            .await
    }
}

/// Get the CLI effort level for a reasoning selection.
pub(super) fn effort_level(reasoning: &forge_provider_api::ReasoningSelection) -> Option<String> {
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
        .native
        .thread
        .configure(
            requested.model.as_deref().unwrap_or("default"),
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
    validate_model(requested)?;
    let models = bound.native.thread.models().await;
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
