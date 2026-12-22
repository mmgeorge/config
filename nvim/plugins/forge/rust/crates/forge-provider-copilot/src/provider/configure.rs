//! Apply model and resource changes to an idle binding.

use super::callbacks::NativeCallbackRouter;
use super::{BindingState, CopilotProvider};
use crate::sessions::{PreparedSession, SessionReuse, SessionSelection};
use forge_provider_api::control::ProviderTools;
use forge_provider_api::generation::ReasoningSelection;
use forge_provider_api::permissions::ProviderPermissions;
use forge_provider_api::session::{BindingId, ModelSelection};
use forge_provider_api::{
    ConfiguredSession, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    SessionConfiguration, SessionHistory,
};
use forge_provider_runtime::error::failure;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn configure_binding(
        &self,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        crate::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::ThreadConfigure)
            .await?;
        let weak_state = Arc::downgrade(&state);
        crate::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadConfigure)
            .await?;
        let mut next_request = state.request.lock().await.clone();
        // Harness updates approval and write scope through callbacks. They can differ
        // from the last SDK request without requiring a native session refresh.
        next_request.configuration.approval = configuration.approval;
        next_request.configuration.access.write_access = configuration.access.write_access;
        if matches!(next_request.history, SessionHistory::Temporary)
            && configuration != next_request.configuration
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&configuration.access)
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?;
        let session = state.session.read().await.clone();
        if !requires_session_refresh(&next_request.configuration, &configuration) {
            return self
                .configure_live(&state, &session, next_request, configuration)
                .await;
        }
        self.refresh_session(&state, &session, next_request, configuration)
            .await
    }

    /// Resume the SDK session with the updated MCP launch definitions.
    async fn refresh_session(
        &self,
        state: &BindingState,
        session: &crate::handle::CopilotSession,
        mut next_request: forge_provider_api::SessionRequest,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let terminals = session.terminal_snapshot().await.map_err(|cause| {
            crate::error::configuration_failure(
                ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadConfigure,
                        crate::error::trace_failure_kind(&cause),
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Unchanged,
                    ),
                ),
                cause,
            )
        })?;
        let helper_has_terminals = match state.callbacks.shell() {
            Some(shell) => !shell.snapshot().await?.terminal.is_empty(),
            None => false,
        };
        if !terminals.terminal.is_empty() || helper_has_terminals {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if let Some(shell) = state.callbacks.shell()
            && shell.started().await
            && !self
                .sessions
                .retains_identity_on_refresh(&state.owner)
                .await
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        state.turn.reset().map_err(|_| {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Protocol,
            )
        })?;

        if matches!(next_request.history, SessionHistory::Durable { .. }) {
            next_request.history = SessionHistory::Durable {
                resume: Some(
                    state
                        .session
                        .read()
                        .await
                        .id()
                        .to_owned()
                        .try_into()
                        .map_err(|_| {
                            failure(
                                ProviderOperation::ThreadConfigure,
                                ProviderFailureKind::Protocol,
                            )
                        })?,
                ),
            };
        }
        next_request.configuration = configuration.clone();

        let lease = next_request.resource_lease.clone();
        let client_runtime = state.runtime.clone();
        let workspace = next_request.workspace.clone();
        let model_selection = next_request.configuration.model.clone();
        let capability = self.descriptor().capability;
        let model_catalog = self.model_catalog.clone();
        let client = async move {
            let client = client_runtime.client(&workspace).await?;
            let models = model_catalog.get_or_load(client.models()).await?;
            let (_, reasoning) = resolve_model_selection(&model_selection, &models, &capability)?;
            Ok((client, reasoning))
        };
        let options = super::profile::options(&next_request, state.callbacks.clone());
        let permissions: Arc<dyn ProviderPermissions> = state.callbacks.clone();
        let provider_tools: Arc<dyn ProviderTools> = state.callbacks.clone();
        let selection = SessionSelection {
            execution_owner: next_request.thread_id.clone(),
            correlation_id: next_request.thread_id.to_string(),
            session_id: next_request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: next_request.configuration.model.model.clone(),
            context_tier: next_request.configuration.model.context_window.clone(),
            tools: Some(options.tools.clone()),
            reuse: SessionReuse::Refresh,
        };
        let acquired = self
            .sessions
            .acquire(
                client,
                selection,
                permissions,
                provider_tools,
                move || async move { Ok(PreparedSession { options, lease }) },
                |_| Ok(()),
            )
            .await;
        let session = match acquired {
            Ok(session) => session,
            Err(error) => {
                let cause = error.into_provider().unwrap_or_else(|error| {
                    crate::error::contextual_failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Runtime,
                        error,
                    )
                });
                if crate::operation::current().is_some_and(|operation| !operation.dispatched()) {
                    return Err(cause);
                }
                state.closing.store(true, Ordering::Release);
                state.callbacks.revoke();
                let mut close_failure = state.close_failure.lock().await;
                *close_failure = Some(match close_failure.take() {
                    Some(previous) => crate::error::combine(previous, cause.clone()),
                    None => cause.clone(),
                });
                drop(close_failure);
                return Err(crate::error::configuration_failure(
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadConfigure,
                            crate::error::trace_failure_kind(&cause),
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Preparation,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    ),
                    cause,
                ));
            }
        };
        state.callbacks.retire_all(&state.binding.id).await?;
        state.callbacks.register_mcp_tools(&session).await;
        let native_id = forge_provider_api::ProviderSessionId::try_from(session.id().to_owned())
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
            })?;
        let identity_changed = state.session.read().await.id() != native_id.as_str();
        *state.session.write().await = session;
        *state.terminals.lock().await = crate::terminal::TerminalRegistry::default();
        if matches!(next_request.history, SessionHistory::Durable { .. }) {
            next_request.history = SessionHistory::Durable {
                resume: Some(native_id.clone()),
            };
        }
        self.sessions
            .observe_terminals(crate::terminal::TerminalPublication {
                owner: state.owner.clone(),
                sink: state.sink.clone(),
                registry: state.terminals.clone(),
                publisher: state.callbacks.shell().map(|shell| shell.publisher()),
            })
            .await
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Runtime,
                )
            })?;
        *state.request.lock().await = next_request;
        state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
        if identity_changed
            && let Err(error) = state
                .sink
                .activity_writer()
                .send_wait(forge_provider_api::AdapterActivity::Thread {
                    thread_id: state.owner.clone(),
                    event: forge_provider_api::ThreadEvent::IdentityResolved(native_id),
                })
                .await
        {
            let cause = ProviderError::from(error);
            let primary = state.invalidate_configuration(ProviderFailureKind::Transport);
            return Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cause],
            });
        }
        if let Err(error) = state
            .sink
            .capabilities_changed(
                forge_provider_api::capability::CapabilityManifest::from_descriptor(
                    self.descriptor(),
                ),
            )
            .await
        {
            let cause = ProviderError::from(error);
            let primary = state.invalidate_configuration(ProviderFailureKind::Transport);
            return Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cause],
            });
        }
        state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
        Ok(ConfiguredSession {
            configuration,
            capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            watermark: state.sink.watermark(),
        })
    }

    /// Apply changes to an idle binding while keeping its native session and terminal registry.
    async fn configure_live(
        &self,
        state: &BindingState,
        session: &crate::handle::CopilotSession,
        mut request: forge_provider_api::SessionRequest,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let previous = &request.configuration;
        let model = if previous.model != configuration.model {
            let client = state.runtime.client(&request.workspace).await?;
            let models = self.model_catalog.get_or_load(client.models()).await?;
            let model = resolve_model_selection(
                &configuration.model,
                &models,
                &self.descriptor().capability,
            )?;
            state.turn.reset().map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
            })?;
            Some(model)
        } else {
            None
        };
        let prior_delegation = super::profile::delegation_enabled(&request);
        let previous = std::mem::replace(&mut request.configuration, configuration.clone());
        let delegation = super::profile::delegation_enabled(&request);
        let applied = async {
            if let Some((model, reasoning)) = model {
                crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
                session
                    .set_model_confirmed(
                        model.as_deref().unwrap_or("auto"),
                        reasoning,
                        configuration.model.context_window.as_deref(),
                    )
                    .await?;
            }
            apply_live_resources(
                session,
                state,
                &request,
                &previous,
                prior_delegation,
                delegation,
            )
            .await
        }
        .await;
        if let Err(cause) = applied {
            if crate::operation::current().is_some_and(|operation| !operation.dispatched()) {
                return Err(cause);
            }
            let primary = state.invalidate_configuration(crate::error::trace_failure_kind(&cause));
            return Err(crate::error::configuration_failure(primary, cause));
        }
        let capabilities = self.configuration_capabilities();
        if (previous.model != configuration.model || previous.resources != configuration.resources)
            && let Err(error) = state.sink.capabilities_changed(capabilities.clone()).await
        {
            return Err(ProviderError::Combined {
                primary: Box::new(state.invalidate_configuration(ProviderFailureKind::Transport)),
                secondary: vec![ProviderError::from(error)],
            });
        }
        state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
        *state.request.lock().await = request;
        Ok(ConfiguredSession {
            configuration,
            capabilities,
            watermark: state.sink.watermark(),
        })
    }

    fn configuration_capabilities(&self) -> forge_provider_api::capability::CapabilityManifest {
        forge_provider_api::capability::CapabilityManifest::from_descriptor(self.descriptor())
    }
}

fn requires_session_refresh(before: &SessionConfiguration, after: &SessionConfiguration) -> bool {
    let before = &before.resources;
    let after = &after.resources;
    // Resume re-applies inherited defaults after a saved override is removed.
    before.mcp != after.mcp
        || before
            .mcp_overrides
            .keys()
            .any(|name| !after.mcp_overrides.contains_key(name))
        || before.mcp.iter().any(|server| {
            (before.mcp_overrides.get(&server.name) == Some(&false))
                != (after.mcp_overrides.get(&server.name) == Some(&false))
        })
}

async fn apply_live_resources(
    session: &crate::handle::CopilotSession,
    state: &BindingState,
    request: &forge_provider_api::SessionRequest,
    previous: &SessionConfiguration,
    prior_delegation: bool,
    delegation: bool,
) -> Result<(), ProviderError> {
    let before = &previous.resources;
    let after = &request.configuration.resources;
    if prior_delegation != delegation || before.skill_overrides != after.skill_overrides {
        crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
        let tools =
            (prior_delegation != delegation).then(|| crate::session::excluded_tools(delegation));
        let skills =
            (before.skill_overrides != after.skill_overrides).then_some(&after.skill_overrides);
        update_options(session, tools, skills).await?;
    }
    if delegation && (!prior_delegation || before.agent_overrides != after.agent_overrides) {
        crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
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
            .filter(|(name, enabled)| {
                before.mcp_overrides.get(*name) != Some(*enabled)
                    && !after.mcp.iter().any(|server| &server.name == *name)
            })
            .map(|(name, enabled)| (name.clone(), *enabled))
            .collect::<std::collections::BTreeMap<_, _>>();
        if !overrides.is_empty() {
            crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
            crate::mcp::apply_overrides(session, &overrides, false)
                .await
                .map_err(resource_error)?;
            state.callbacks.register_mcp_tools(session).await;
        }
    }
    if before.copilot_instruction_exclusions != after.copilot_instruction_exclusions {
        crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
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
    session: &crate::handle::CopilotSession,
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
            disabled_skills: Some(crate::session::excluded(skills).unwrap_or_default()),
            ..Default::default()
        }),
        ..Default::default()
    };
    let rpc = session.inner.rpc();
    let confirmed = crate::operation::wait(rpc.options().update(patch))
        .await?
        .map_err(|cause| {
            crate::error::sdk_failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Transport,
                cause,
            )
        })?;
    if !confirmed.success {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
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
            ProviderFailureKind::Runtime,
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
            ProviderFailureKind::Rejected,
        )
    })?;
    let model = match selection.model.as_deref() {
        Some(selected) => models
            .iter()
            .find(|model| model.id == selected)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?,
        None => models.iter().find(|model| model.is_default).ok_or(
            forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::ModelDefaultReset,
            ),
        )?,
    };
    if selection.service_tier != forge_provider_api::ServiceTier::Standard
        && !model.service_tiers.contains(&selection.service_tier)
    {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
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
                ProviderFailureKind::Rejected,
            ));
        }
    };
    if selection.context_window.as_ref().is_some_and(|selected| {
        !model
            .context_window
            .iter()
            .any(|window| window.id == *selected)
    }) {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok((selection.model.clone(), reasoning))
}
