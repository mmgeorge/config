//! Apply model and resource changes to an idle binding.

use super::CopilotProvider;
use super::callbacks::NativeCallbackRouter;
use super::profile::make_profile;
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
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::Mutex;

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
        if configuration == next_request.configuration {
            return Ok(ConfiguredSession {
                configuration,
                capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                    self.descriptor(),
                ),
                watermark: state.sink.watermark(),
            });
        }
        if matches!(next_request.history, SessionHistory::Temporary) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        let session = state.session.read().await.clone();
        if configuration.access == next_request.configuration.access
            && configuration.approval == next_request.configuration.approval
            && configuration.resources == next_request.configuration.resources
        {
            // Model selection changes neither native resource ownership nor the
            // permission scope of independently running helper terminals.
            let client = state.runtime.client(&next_request.workspace).await?;
            let models = client.models().await?;
            let (model, reasoning) = resolve_model_selection(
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
            crate::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
            if let Err(cause) = session
                .set_model_confirmed(
                    model.as_deref().unwrap_or("auto"),
                    reasoning,
                    configuration.model.context_window.as_deref(),
                )
                .await
            {
                let primary =
                    state.invalidate_configuration(crate::error::trace_failure_kind(&cause));
                return Err(crate::error::configuration_failure(primary, cause));
            }
            next_request.configuration = configuration.clone();
            *state.request.lock().await = next_request;
            state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
            let capabilities = forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            );
            if let Err(error) = state.sink.capabilities_changed(capabilities.clone()).await {
                return Err(ProviderError::Combined {
                    primary: Box::new(
                        state.invalidate_configuration(ProviderFailureKind::Transport),
                    ),
                    secondary: vec![ProviderError::from(error)],
                });
            }
            state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
            return Ok(ConfiguredSession {
                configuration,
                capabilities,
                watermark: state.sink.watermark(),
            });
        }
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
        self.descriptor()
            .capability
            .validate_access(&next_request.configuration.access)
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?;

        let profile = Arc::new(Mutex::new(Some(make_profile(
            &self.profiles,
            &self.runtime_root,
            &next_request,
        )?)));
        let profile_path = profile
            .lock()
            .await
            .as_ref()
            .expect("profile initialized")
            .path()
            .to_owned();
        let worker_profile = profile.clone();
        let client_runtime = state.runtime.clone();
        let workspace = next_request.workspace.clone();
        let model_selection = next_request.configuration.model.clone();
        let capability = self.descriptor().capability;
        let client = async move {
            let client = client_runtime.client(&workspace).await?;
            let models = client.models().await?;
            let (_, reasoning) = resolve_model_selection(&model_selection, &models, &capability)?;
            Ok((client, reasoning))
        };
        let skills = next_request.configuration.resources.skills.clone();
        let mcp = next_request.configuration.resources.mcp.clone();
        let selected_mcp = next_request
            .configuration
            .resources
            .mcp
            .iter()
            .map(|resource| resource.name.clone())
            .collect::<Vec<_>>();
        let tools = next_request.tools.clone();
        let options = crate::session::SessionOptions {
            isolated_text: matches!(next_request.history, SessionHistory::Temporary),
            session_id: next_request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: next_request.configuration.model.model.clone(),
            reasoning_effort: None,
            context_tier: next_request.configuration.model.context_window.clone(),
            workspace: PathBuf::from(&next_request.workspace),
            system_message: next_request.system_instructions.clone(),
            resources: crate::session::SessionResources {
                skill_directories: vec![profile_path.join("skills")],
                selected_mcp,
                excluded_instructions: next_request
                    .configuration
                    .resources
                    .copilot_instruction_exclusions
                    .clone(),
            },
            tools: tools.clone(),
            native_callbacks: Some(state.callbacks.clone()),
        };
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
            tools: Some(tools),
            reuse: SessionReuse::Refresh,
        };
        let acquired = self
            .sessions
            .acquire(
                client,
                selection,
                permissions,
                provider_tools,
                move || async move {
                    let retained = worker_profile
                        .lock()
                        .await
                        .take()
                        .expect("resource profile prepared once");
                    Ok(PreparedSession {
                        options,
                        skills: Some(
                            skills
                                .iter()
                                .map(|skill| crate::handle::SkillSelection {
                                    name: skill.name.clone(),
                                    enabled: skill.enabled,
                                })
                                .collect(),
                        ),
                        mcp: Some(mcp),
                        profile: Some(retained),
                    })
                },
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
        state
            .callbacks
            .register_mcp_tools(&session, &next_request.configuration.resources)
            .await;
        let resources = self.sessions.resources(&state.owner).await;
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
        let replaced = std::mem::replace(&mut *state.retained_resources.lock().await, resources);
        if let Some(replaced) = replaced {
            state.retired_resources.lock().await.push(replaced);
        }
        *state.request.lock().await = next_request;
        if let Err(cause) = state
            .collect_retired_profiles(ProviderOperation::ThreadConfigure)
            .await
        {
            state.closing.store(true, Ordering::Release);
            state.callbacks.close_admission();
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
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ),
                cause,
            ));
        }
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
