use std::{collections::HashMap, path::PathBuf, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::registry::ProviderCatalog;

use super::{AgentProfileAccess, AgentSelection, SpawnAccess, SpawnAgentRequest};
use crate::provider::{
    PromptMode, Provider, ProviderForkRequest, ProviderId, ProviderInput, ProviderLaunch,
    ProviderRequest, ThreadOwner,
};

/// Distinguish a pinned copy from a text transfer throughout admission.
pub(crate) enum AgentHistory<Native> {
    Fresh,
    Native(Native),
    Handoff(Box<ManagedSpawnHistory>),
}

/// Hold the resolved profile until asynchronous model validation.
pub(crate) struct SpawnSelection {
    pub(crate) selection: AgentSelection,
    inherit_model: bool,
    pub(crate) history: super::profile::ProfileHistory,
}

pub(crate) use forge_exchange::ManagedSpawnHistory;

/// Pin the source conversation and the owner that will receive its copy.
pub(crate) struct AgentForkPoint {
    pub(crate) target: ThreadOwner,
    pub(crate) agent_id: String,
    pub(crate) provider_session_id: forge_provider_api::ProviderSessionId,
    pub(crate) checkpoint_id: String,
}

/// Holds a selected child and any native history prepared for its admission.
pub(crate) struct PreparedAgentSpawn {
    pub(crate) selection: AgentSelection,
    pub(crate) history: AgentHistory<PreparedAgentFork>,
}

/// Bind the reserved child identity to its copied provider conversation.
pub(crate) struct PreparedAgentFork {
    pub(crate) agent_id: String,
    pub(crate) provider_thread_id: forge_provider_api::ProviderSessionId,
}

impl PreparedAgentSpawn {
    /// Prepare an admission that starts with an empty conversation.
    pub(crate) fn fresh(selection: AgentSelection) -> Self {
        Self {
            selection,
            history: AgentHistory::Fresh,
        }
    }
}

/// Resolves configured adapters while retaining the root's portable preference scope.
#[derive(Clone)]
pub struct AgentProviderFactory {
    providers: ProviderCatalog,
    source: forge_provider_api::registry::ProviderSource,
    launch_by_provider: HashMap<ProviderId, ProviderLaunch>,
    permission: Arc<crate::provider::approval::PermissionCoordinator>,
    trace: Arc<forge_trace::TraceStore>,
    settings_root: PathBuf,
    pub profiles: Arc<super::AgentProfileStore>,
}

impl AgentProviderFactory {
    /// Get the provider that will receive a newly spawned child's prompt.
    pub(crate) fn profile_provider(&self, profile: Option<&str>) -> Result<ProviderId> {
        Ok(self.profiles.resolve(profile)?.1.provider)
    }

    /// Resolve manual controls against the destination child's catalog.
    pub(crate) async fn resolve_prompt_selection(
        &self,
        root: ProviderRequest,
        mut selection: AgentSelection,
        prompt: Option<&super::AgentPromptSelection>,
    ) -> Result<AgentSelection> {
        let Some(prompt) = prompt else {
            return Ok(selection);
        };
        let catalog = self.catalog(selection.provider.clone(), root).await?;
        fn explicit(value: Option<&String>) -> Option<&String> {
            value.filter(|value| value.as_str() != "inherit")
        }
        let model = explicit(prompt.model.as_ref()).unwrap_or(&selection.model);
        let model = if model == "default" {
            catalog.models.iter().find(|candidate| candidate.is_default)
        } else {
            ensure!(
                catalog.capability.model_selection || *model == selection.model,
                "this child provider does not support model selection"
            );
            catalog
                .models
                .iter()
                .find(|candidate| candidate.id == *model)
        }
        .context("the selected child model is unavailable")?;
        let changed = model.id != selection.model;
        let effort = explicit(prompt.effort.as_ref())
            .map(String::as_str)
            .or_else(|| (!changed).then_some(selection.reasoning_effort.as_str()))
            .unwrap_or("default");
        let context = explicit(prompt.context_window.as_ref())
            .or_else(|| {
                (!changed)
                    .then_some(selection.context_window.as_ref())
                    .flatten()
            })
            .filter(|value| value.as_str() != "default");
        let tier = explicit(prompt.service_tier.as_ref())
            .map(|tier| serde_json::from_value(serde_json::json!(tier)))
            .transpose()?
            .unwrap_or(selection.service_tier);
        tier.validate(&catalog.capability)?;
        tier.validate_model(model)?;
        ensure!(
            effort == "default" || model.reasoning.iter().any(|candidate| candidate == effort),
            "the selected thinking level is unavailable for this child model"
        );
        ensure!(
            context
                .is_none_or(|context| model.context_window.iter().any(|tier| &tier.id == context)),
            "the selected context window is unavailable for this child model"
        );
        selection.reasoning_effort = if effort == "default" {
            model
                .default_reasoning
                .clone()
                .unwrap_or_else(|| effort.to_owned())
        } else {
            effort.to_owned()
        };
        selection.context_window = context
            .cloned()
            .or_else(|| model.default_context_window.clone());
        selection.model.clone_from(&model.id);
        selection.service_tier = tier;
        Ok(selection)
    }

    pub fn new(
        source: forge_provider_api::registry::ProviderSource,
        root: ProviderLaunch,
        configured: HashMap<ProviderId, ProviderLaunch>,
        permission: Arc<crate::provider::approval::PermissionCoordinator>,
        trace: Arc<forge_trace::TraceStore>,
        settings_root: PathBuf,
        profiles: Arc<super::AgentProfileStore>,
    ) -> Self {
        let mut launch_by_provider = configured;
        launch_by_provider.insert(root.kind.clone(), root);
        Self {
            providers: source.catalog(),
            source,
            launch_by_provider,
            permission,
            trace,
            settings_root,
            profiles,
        }
    }

    pub fn build(&self, provider: ProviderId) -> Result<Arc<Provider>> {
        let launch = self
            .launch_by_provider
            .get(&provider)
            .cloned()
            .unwrap_or_else(|| ProviderLaunch {
                kind: provider.clone(),
                command: Vec::new(),
            });
        ensure!(
            launch.kind == provider,
            "configured child adapter has a different provider kind"
        );
        crate::provider::build(
            &self.source,
            forge_provider_api::registry::ProviderPurpose::Child,
            launch,
            self.permission.clone(),
            self.trace.clone(),
            self.settings_root.clone(),
        )
    }

    /// Loads selectable models and capability constraints from the same child adapter.
    pub async fn catalog(
        &self,
        provider: ProviderId,
        mut request: ProviderRequest,
    ) -> Result<AgentModelCatalog> {
        ensure!(
            request.owner()?.is_root(),
            "child model catalogs require root session ownership"
        );
        request.input = ProviderInput::from_user_text(String::new());
        request.model = "default".into();
        request.effort = "default".into();
        request.provider_session_id = None;
        request.control_context = None;
        request.access = self
            .providers
            .resolve(&provider)?
            .capability
            .resolve_access(request.access);
        let provider = self.build(provider)?;
        let capability = provider.descriptor().capability.clone();
        let model = tokio::time::timeout(
            std::time::Duration::from_secs(30),
            provider.model_list(forge_provider_api::QueryContext::Workspace(
                forge_provider_api::WorkspaceContext {
                    workspace: request.workspace.clone(),
                },
            )),
        )
        .await
        .context("child model catalog exceeded 30 seconds");
        let cleanup = tokio::time::timeout(std::time::Duration::from_secs(30), provider.shutdown())
            .await
            .context("child model catalog cleanup exceeded 30 seconds");
        let model = model??;
        cleanup??;
        Ok(AgentModelCatalog {
            models: model,
            capability,
        })
    }

    /// Resolve the configured model for a standalone selection.
    pub async fn resolve(
        &self,
        root: &ProviderRequest,
        root_provider: ProviderId,
        spawn: &SpawnAgentRequest,
    ) -> Result<AgentSelection> {
        let selected = self.select_spawn(root, root_provider, spawn)?;
        self.resolve_model(root, selected).await
    }

    /// Pin the effective provider, profile and authority before taking a history snapshot.
    pub(crate) fn select_spawn(
        &self,
        root: &ProviderRequest,
        root_provider: ProviderId,
        spawn: &SpawnAgentRequest,
    ) -> Result<SpawnSelection> {
        ensure!(
            !spawn.text.trim().is_empty(),
            "child message must not be empty"
        );
        let (profile_name, profile) = self.profiles.resolve(spawn.profile.as_deref())?;
        let mut access = root.access.clone();
        access.write_access = resolve_spawn_write_scope(
            access.write_access,
            profile.write_access,
            spawn.access,
            &profile_name,
        )?;
        let provider = profile.provider;
        let same_provider = provider == root_provider;
        ensure!(
            self.providers.resolve(&provider)?.selectable || same_provider,
            "This provider is not available for manual selection"
        );
        ensure!(
            !profile.inherit_model || same_provider,
            "profile {profile_name} inherits the parent's model but resolved provider {provider}"
        );
        let (model, effort, context_window, service_tier) = if profile.inherit_model {
            (
                root.model.clone(),
                root.effort.clone(),
                root.context_window.clone(),
                root.service_tier,
            )
        } else {
            (
                profile.model,
                profile.reasoning_effort,
                profile.context_window,
                serde_json::from_value(serde_json::json!(profile.service_tier))?,
            )
        };
        let selection = AgentSelection {
            profile: profile_name,
            instructions: profile.instructions,
            builtin: profile.builtin,
            provider: provider.clone(),
            forked: false,
            model,
            reasoning_effort: effort,
            context_window,
            service_tier,
            access: self
                .providers
                .resolve(&provider)?
                .capability
                .resolve_access(access),
            approval_mode: root.approval_mode,
        };
        Ok(SpawnSelection {
            selection,
            inherit_model: profile.inherit_model,
            history: profile.history,
        })
    }

    /// A provider copy can outlive the permissions that allowed it to start.
    pub(crate) fn validate_spawn_access(
        &self,
        root: &ProviderRequest,
        spawn: &SpawnAgentRequest,
        selection: &AgentSelection,
    ) -> Result<()> {
        let mut access = root.access.clone();
        access.write_access = resolve_spawn_write_scope(
            access.write_access,
            self.profiles.enabled_access(&selection.profile)?,
            spawn.access,
            &selection.profile,
        )?;
        let capability = &self.providers.resolve(&selection.provider)?.capability;
        ensure!(
            capability.resolve_access(access) == selection.access
                && root.approval_mode == selection.approval_mode,
            "access changed while preparing child profile {} on {}",
            selection.profile,
            selection.provider,
        );
        Ok(())
    }

    /// Validate the pinned model without looking up the profile again.
    async fn resolve_model(
        &self,
        root: &ProviderRequest,
        selected: SpawnSelection,
    ) -> Result<AgentSelection> {
        let mut selection = selected.selection;
        if !selected.inherit_model {
            let provider = &selection.provider;
            let model_list = self.catalog(provider.clone(), root.clone()).await?.models;
            let model = if selection.model == "default" {
                model_list
                    .iter()
                    .find(|model| model.is_default)
                    .or_else(|| model_list.first())
            } else {
                model_list.iter().find(|model| model.id == selection.model)
            }
            .with_context(|| {
                format!("model {} is not available on {}", selection.model, provider)
            })?;
            selection.model = model.id.clone();
            selection.service_tier.validate_model(model)?;
            if selection.reasoning_effort == "default" {
                selection.reasoning_effort = model
                    .default_reasoning
                    .clone()
                    .unwrap_or_else(|| "default".into());
            } else {
                ensure!(
                    model
                        .reasoning
                        .iter()
                        .any(|effort| effort == &selection.reasoning_effort),
                    "reasoning effort {} is not supported by model {}",
                    selection.reasoning_effort,
                    selection.model
                );
            }
            let valid_context = selection.context_window.as_ref().is_some_and(|selected| {
                model
                    .context_window
                    .iter()
                    .any(|window| &window.id == selected)
            });
            ensure!(
                selection.context_window.is_none() || valid_context,
                "context tier is not supported by model {}",
                selection.model
            );
            if !valid_context {
                selection.context_window = model.default_context_window.clone();
            }
        }
        Ok(selection)
    }

    /// Resolve a spawn and copy native history before committing an assignment.
    pub(crate) async fn prepare_spawn(
        &self,
        mut root: ProviderRequest,
        selected: SpawnSelection,
        provider: &Provider,
        history: AgentHistory<AgentForkPoint>,
        prompt: Option<&super::AgentPromptSelection>,
    ) -> Result<PreparedAgentSpawn> {
        let selection = self.resolve_model(&root, selected).await?;
        let selection = self
            .resolve_prompt_selection(root.clone(), selection, prompt)
            .await?;
        let point = match history {
            AgentHistory::Fresh => return Ok(PreparedAgentSpawn::fresh(selection)),
            AgentHistory::Handoff(record) => {
                return Ok(PreparedAgentSpawn {
                    selection,
                    history: AgentHistory::Handoff(record),
                });
            }
            AgentHistory::Native(point) => point,
        };
        root.provider_session_id = Some(point.provider_session_id);
        root.execution_owner = None;
        root.control_context = None;
        root.model.clone_from(&selection.model);
        root.effort.clone_from(&selection.reasoning_effort);
        root.context_window.clone_from(&selection.context_window);
        root.service_tier = selection.service_tier;
        root.access = selection.access.clone();
        root.approval_mode = selection.approval_mode;
        let result = provider
            .thread_fork(ProviderForkRequest {
                source: root,
                target: point.target,
                checkpoint_id: Some(point.checkpoint_id),
                attempt_id: uuid::Uuid::new_v4().to_string(),
            })
            .await
            .context("fork the parent's provider conversation")?;
        Ok(PreparedAgentSpawn {
            selection,
            history: AgentHistory::Native(PreparedAgentFork {
                agent_id: point.agent_id,
                provider_thread_id: result.provider_session_id,
            }),
        })
    }

    /// Build the child's request for one task.
    ///
    /// The parent's request travels as an `<agent_message type="assignment">`, never as user text, and
    /// the profile instructions travel in the standing `<agent>` section, so compaction cannot
    /// summarize them away.
    pub fn request(
        &self,
        root: &ProviderRequest,
        work: &super::AgentWork,
        task: forge_provider_api::forge::AgentTask,
    ) -> Result<ProviderRequest> {
        let agent = &work.agent;
        let selection = agent
            .selection
            .as_ref()
            .context("child has no resolved provider selection")?;
        ensure!(
            *work.owner().session_id()
                == crate::provider::SessionId::from(root.harness_session_id.as_str())
                && !work.owner().is_root(),
            "child request crosses root ownership"
        );
        Ok(ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: Some(work.owner().clone()),
            harness_session_id: root.harness_session_id.clone(),
            workspace: root.workspace.clone(),
            input: ProviderInput::kind(forge_provider_api::forge::TurnKind::AgentTask { task }),
            mode: PromptMode::Chat,
            model: selection.model.clone(),
            effort: selection.reasoning_effort.clone(),
            context_window: selection.context_window.clone(),
            service_tier: selection.service_tier,
            // The child runs on the access and approval mode captured at spawn: the live root's
            // settings never reach an existing child. The active task's workflow roots are not a
            // setting, so a Plan task keeps its children inside the plan's authoring directory.
            access: self
                .providers
                .resolve(&selection.provider)?
                .capability
                .resolve_access(crate::session::AccessPolicy {
                    effective_write_roots: root.access.effective_write_roots.clone(),
                    effective_read_roots: root.access.effective_read_roots.clone(),
                    ..selection.access.clone()
                }),
            approval_mode: selection.approval_mode,
            provider_session_id: agent
                .provider_thread_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: Some(forge_provider_api::forge::ChildAgent {
                path: agent.task_path.clone(),
                parent: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
                profile_instructions: selection.instructions.clone(),
                forked: selection.forked,
            }),
        })
    }
}

#[derive(serde::Serialize)]
/// Couples a provider's model list with the constraints used by profile editors.
pub struct AgentModelCatalog {
    /// Preserves the order advertised by the provider.
    pub models: Vec<crate::provider::ProviderModel>,
    /// Controls which tuning options the provider accepts.
    pub capability: crate::provider::ProviderCapability,
}

/// Resolve explicit access against both the profile and the parent's write scope.
fn resolve_spawn_write_scope(
    parent: crate::session::WriteScope,
    profile: AgentProfileAccess,
    requested: Option<SpawnAccess>,
    profile_name: &str,
) -> Result<crate::session::WriteScope> {
    use crate::session::WriteScope;
    match (requested, profile) {
        (Some(SpawnAccess::Read), _) | (None, AgentProfileAccess::Read) => Ok(WriteScope::Off),
        (None, AgentProfileAccess::Inherit) => Ok(parent),
        (Some(SpawnAccess::Write), AgentProfileAccess::Read) => {
            anyhow::bail!("subagent profile {profile_name} is read-only")
        }
        (Some(SpawnAccess::Write), AgentProfileAccess::Inherit | AgentProfileAccess::Write)
        | (None, AgentProfileAccess::Write) => {
            ensure!(
                parent != WriteScope::Off,
                "parent session has write access turned off"
            );
            Ok(parent)
        }
    }
}
