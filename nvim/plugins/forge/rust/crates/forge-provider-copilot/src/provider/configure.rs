//! Apply model and resource changes to an idle binding.

use super::binding::CopilotBinding;
use super::{CopilotProvider, capabilities};
use crate::error::{configuration_failure, trace_failure_kind};
use crate::thread::CopilotThread;
use forge_provider_api::ReasoningSelection;
use forge_provider_api::session::{BindingId, ModelSelection, SessionRequest};
use forge_provider_api::{
    AdapterActivity, ConfiguredSession, FailureDisposition, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderOperationError, ProviderPhase, ProviderSessionId,
    SessionConfiguration, SessionHistory, ThreadEvent,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::running_operation;
use std::sync::atomic::Ordering;

const OPERATION: ProviderOperation = ProviderOperation::ThreadConfigure;

impl CopilotProvider {
    pub(super) async fn configure_binding(
        &self,
        id: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        running_operation::check()?;
        let binding = self.binding(id, OPERATION)?;
        binding.fence_on_interrupt();
        let _admission = binding.admission.lock().await;
        binding.require_open(OPERATION)?;
        binding.require_idle(OPERATION)?;
        let mut request = binding.request.lock_unpoisoned().clone();
        // Harness updates approval and write scope through callbacks. They can differ
        // from the last SDK request without requiring a native session refresh.
        request.configuration.approval = configuration.approval;
        request.configuration.access.write_access = configuration.access.write_access;
        if matches!(request.history, SessionHistory::Temporary)
            && configuration != request.configuration
        {
            return Err(failure(OPERATION, ProviderErrorKind::Policy));
        }
        self.descriptor()
            .capability
            .validate_access(&configuration.access)
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Rejected))?;
        let previous = std::mem::replace(&mut request.configuration, configuration.clone());
        let thread = binding.thread(OPERATION)?;
        if requires_session_refresh(&previous, &configuration) {
            self.refresh_session(&binding, &thread, &mut request)
                .await?;
        } else {
            self.configure_live(&binding, &thread, &request, &previous)
                .await?;
        }
        *binding.request.lock_unpoisoned() = request;
        Ok(ConfiguredSession {
            configuration,
            capabilities: capabilities(),
            watermark: binding.sink.watermark(),
        })
    }

    /// Resume the SDK session with the updated MCP launch definitions.
    async fn refresh_session(
        &self,
        binding: &CopilotBinding,
        thread: &CopilotThread,
        request: &mut SessionRequest,
    ) -> Result<(), ProviderError> {
        require_no_terminals(binding, thread).await?;
        binding
            .turn
            .reset()
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Protocol))?;
        let (client, (_, reasoning)) = self
            .resolve_model(&request.workspace, &request.configuration.model)
            .await?;
        let previous_id = thread.native_session_id();
        let resume = binding
            .resumable
            .load(Ordering::Acquire)
            .then(|| previous_id.clone());
        let replaced = async {
            running_operation::start_mutation_for(OPERATION)?;
            binding.detach().await?;
            binding.clear_thread();
            binding.callbacks.retire_all().await;
            binding.attach(&client, request, reasoning, resume).await
        }
        .await;
        let replacement = replaced.map_err(|cause| {
            if running_operation::unchanged() {
                return cause;
            }
            binding.fence();
            let invalidated = ProviderOperationError::new(OPERATION, trace_failure_kind(&cause))
                .at_phase(
                    ProviderPhase::TransportSetup,
                    FailureDisposition::Invalidated,
                );
            configuration_failure(invalidated.into(), cause)
        })?;
        let native_id = ProviderSessionId::try_from(replacement.native_session_id())
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Protocol))?;
        if matches!(request.history, SessionHistory::Durable { .. }) {
            request.history = SessionHistory::Durable {
                resume: Some(native_id.clone()),
            };
        }
        confirm_configuration(binding)?;
        let published = async {
            if previous_id != native_id.as_str() {
                binding
                    .sink
                    .activity_writer()
                    .send_wait(AdapterActivity::Thread {
                        thread_id: binding.owner.clone(),
                        event: ThreadEvent::IdentityResolved(native_id),
                    })
                    .await?;
            }
            binding.sink.capabilities_changed(capabilities()).await
        }
        .await;
        published.map_err(|error| {
            invalidate_configuration(binding, ProviderErrorKind::Transport)
                .with_secondary(error.into())
        })?;
        confirm_configuration(binding)
    }

    /// Apply changes to an idle binding while keeping its native session and terminals.
    async fn configure_live(
        &self,
        binding: &CopilotBinding,
        thread: &CopilotThread,
        request: &SessionRequest,
        previous: &SessionConfiguration,
    ) -> Result<(), ProviderError> {
        let configuration = &request.configuration;
        let model = if previous.model != configuration.model {
            let (_, model) = self
                .resolve_model(&request.workspace, &configuration.model)
                .await?;
            binding
                .turn
                .reset()
                .map_err(|_| failure(OPERATION, ProviderErrorKind::Protocol))?;
            Some(model)
        } else {
            None
        };
        let applied = async {
            if let Some((model, reasoning)) = model {
                running_operation::start_mutation_for(OPERATION)?;
                thread
                    .set_model_confirmed(
                        model.as_deref().unwrap_or("auto"),
                        reasoning,
                        configuration.model.context_window.as_deref(),
                    )
                    .await?;
            }
            apply_live_resources(thread, binding, request, previous).await
        }
        .await;
        applied.map_err(|cause| {
            if running_operation::unchanged() {
                return cause;
            }
            let primary = invalidate_configuration(binding, trace_failure_kind(&cause));
            configuration_failure(primary, cause)
        })?;
        if (previous.model != configuration.model || previous.resources != configuration.resources)
            && let Err(error) = binding.sink.capabilities_changed(capabilities()).await
        {
            return Err(
                invalidate_configuration(binding, ProviderErrorKind::Transport)
                    .with_secondary(error.into()),
            );
        }
        confirm_configuration(binding)
    }
}

/// Reject a refresh that would end background terminals or strand the shell helper.
async fn require_no_terminals(
    binding: &CopilotBinding,
    thread: &CopilotThread,
) -> Result<(), ProviderError> {
    let conflict = || failure(OPERATION, ProviderErrorKind::ResourceConflict);
    let terminals = thread.terminal_snapshot().await.map_err(|cause| {
        let unchanged = ProviderOperationError::new(OPERATION, trace_failure_kind(&cause))
            .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged);
        configuration_failure(unchanged.into(), cause)
    })?;
    if !terminals.terminal.is_empty() {
        return Err(conflict());
    }
    let Some(shell) = binding.callbacks.shell() else {
        return Ok(());
    };
    // The helper belongs to the native session ID, which only a resumed session keeps.
    if !shell.snapshot().await?.terminal.is_empty()
        || shell.started().await && !binding.resumable.load(Ordering::Acquire)
    {
        return Err(conflict());
    }
    Ok(())
}

/// Fence a committed configuration whose confirmation or original operation authority was lost.
fn invalidate_configuration(
    binding: &CopilotBinding,
    fallback: ProviderErrorKind,
) -> ProviderError {
    binding.fence();
    let kind = running_operation::check()
        .err()
        .map_or(fallback, |cause| trace_failure_kind(&cause));
    ProviderOperationError::new(OPERATION, kind)
        .at_phase(
            ProviderPhase::ReadingResult,
            FailureDisposition::Invalidated,
        )
        .into()
}

/// Recheck after each final await without reporting committed native writes as unchanged.
fn confirm_configuration(binding: &CopilotBinding) -> Result<(), ProviderError> {
    if binding.require_open(OPERATION).is_err() || running_operation::check().is_err() {
        return Err(invalidate_configuration(
            binding,
            ProviderErrorKind::BindingClosed,
        ));
    }
    Ok(())
}

fn requires_session_refresh(before: &SessionConfiguration, after: &SessionConfiguration) -> bool {
    let before = &before.resources;
    let after = &after.resources;
    // Resume re-applies inherited defaults after a saved override is removed.
    before
        .mcp_overrides
        .keys()
        .any(|name| !after.mcp_overrides.contains_key(name))
}

async fn apply_live_resources(
    session: &CopilotThread,
    binding: &CopilotBinding,
    request: &SessionRequest,
    previous: &SessionConfiguration,
) -> Result<(), ProviderError> {
    let before = &previous.resources;
    let after = &request.configuration.resources;
    let prior_delegation = super::profile::delegation_enabled(&binding.request.lock_unpoisoned());
    let delegation = super::profile::delegation_enabled(request);
    if prior_delegation != delegation || before.skill_overrides != after.skill_overrides {
        running_operation::start_mutation_for(ProviderOperation::ThreadConfigure)?;
        let tools = (prior_delegation != delegation)
            .then(|| crate::thread_open::excluded_tools(delegation));
        let skills =
            (before.skill_overrides != after.skill_overrides).then_some(&after.skill_overrides);
        update_options(session, tools, skills).await?;
    }
    if delegation && (!prior_delegation || before.agent_overrides != after.agent_overrides) {
        running_operation::start_mutation_for(ProviderOperation::ThreadConfigure)?;
        session
            .apply_agents(&after.agent_overrides, ProviderOperation::ThreadConfigure)
            .await?;
    } else if prior_delegation && !delegation {
        session
            .apply_agents(&Default::default(), ProviderOperation::ThreadConfigure)
            .await?;
    }
    if before.mcp_overrides != after.mcp_overrides {
        let overrides = after
            .mcp_overrides
            .iter()
            .filter(|(name, enabled)| before.mcp_overrides.get(*name) != Some(*enabled))
            .map(|(name, enabled)| (name.clone(), *enabled))
            .collect::<std::collections::BTreeMap<_, _>>();
        if !overrides.is_empty() {
            running_operation::start_mutation_for(ProviderOperation::ThreadConfigure)?;
            crate::mcp::apply_overrides(session, &overrides, false)
                .await
                .map_err(resource_error)?;
            binding.callbacks.register_mcp_tools(session).await;
        }
    }
    if before.copilot_instruction_exclusions != after.copilot_instruction_exclusions {
        running_operation::start_mutation_for(ProviderOperation::ThreadConfigure)?;
        session
            .change_instruction_exclusions(
                request.workspace.as_ref(),
                &after.copilot_instruction_exclusions,
            )
            .await?;
    }
    Ok(())
}

async fn update_options(
    session: &CopilotThread,
    exclude_tools: Option<Vec<String>>,
    skills: Option<&std::collections::BTreeMap<String, bool>>,
) -> Result<(), ProviderError> {
    use copilot_sdk::rpc::{
        SessionUpdateOptionsParams, SessionUpdateSkillOptions, SessionUpdateToolOptions,
    };
    let patch = SessionUpdateOptionsParams {
        tools: exclude_tools.map(|excluded_tools| SessionUpdateToolOptions {
            excluded_tools: Some(excluded_tools),
            ..Default::default()
        }),
        skills: skills.map(|skills| SessionUpdateSkillOptions {
            disabled_skills: Some(crate::thread_open::excluded(skills).unwrap_or_default()),
            ..Default::default()
        }),
        ..Default::default()
    };
    let rpc = session.sdk_session.rpc();
    let confirmed = running_operation::wait(rpc.options().update(patch))
        .await?
        .map_err(|cause| {
            crate::error::sdk_failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Transport,
                cause,
            )
        })?;
    if !confirmed.success {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
        ));
    }
    if let Some(skills) = skills {
        session
            .reconcile_skills(skills)
            .await
            .map_err(|error| error.for_operation(ProviderOperation::ThreadConfigure))?;
    }
    Ok(())
}

fn resource_error(error: crate::CopilotError) -> ProviderError {
    error.into_provider().unwrap_or_else(|cause| {
        crate::error::contextual_failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Runtime,
            cause,
        )
    })
}

pub(super) fn resolve_model_selection(
    selection: &ModelSelection,
    models: &[forge_provider_api::ProviderModel],
    capability: &forge_provider_api::ProviderCapability,
) -> Result<(Option<String>, Option<String>), ProviderError> {
    selection.service_tier.validate(capability).map_err(|_| {
        failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
        )
    })?;
    let model = match selection.model.as_deref() {
        Some(selected) => models
            .iter()
            .find(|model| model.id == selected)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::Rejected,
                )
            })?,
        None => models.iter().find(|model| model.is_default).ok_or(
            forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ModelDefaultReset,
            ),
        )?,
    };
    if selection.service_tier != forge_provider_api::ServiceTier::Standard
        && !model.service_tiers.contains(&selection.service_tier)
    {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
        ));
    }
    let reasoning = match &selection.reasoning {
        ReasoningSelection::Default => None,
        ReasoningSelection::Lowest => model.reasoning.first().cloned(),
        ReasoningSelection::Level(level)
            if model.reasoning.iter().any(|choice| choice == level) =>
        {
            Some(level.clone())
        }
        ReasoningSelection::Level(_) => {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Rejected,
            ));
        }
    };
    if selection.context_window.as_ref().is_some_and(|selected| {
        !model
            .context_window
            .iter()
            .any(|window| window.id == *selected)
    }) {
        return Err(forge_provider_api::capability::UnsupportedCapabilityError(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok((selection.model.clone(), reasoning))
}
