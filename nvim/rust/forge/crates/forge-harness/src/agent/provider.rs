use std::{collections::HashMap, path::PathBuf, sync::Arc};

use anyhow::{Context, Result, ensure};

use super::{AgentProfileAccess, AgentSelection, SpawnAccess, SpawnAgentRequest};
use crate::provider::{
    PromptMode, Provider, ProviderForkRequest, ProviderId, ProviderInput, ProviderLaunch,
    ProviderRequest, ThreadOwner,
};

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
    pub(crate) fork: Option<PreparedAgentFork>,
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
            fork: None,
        }
    }
}

/// Resolves configured adapters while retaining the root's portable preference scope.
#[derive(Clone)]
pub struct AgentProviderFactory {
    launch_by_provider: HashMap<ProviderId, ProviderLaunch>,
    permission: Arc<crate::provider::approval::PermissionCoordinator>,
    trace: Arc<crate::trace::TraceStore>,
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
        root: ProviderLaunch,
        configured: HashMap<ProviderId, ProviderLaunch>,
        permission: Arc<crate::provider::approval::PermissionCoordinator>,
        trace: Arc<crate::trace::TraceStore>,
        settings_root: PathBuf,
        profiles: Arc<super::AgentProfileStore>,
    ) -> Self {
        let mut launch_by_provider = configured;
        launch_by_provider.insert(root.kind.clone(), root);
        Self {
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
        request.access = forge_providers::registry::resolve(&provider)?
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

    pub async fn resolve(
        &self,
        root: &ProviderRequest,
        root_provider: ProviderId,
        spawn: &SpawnAgentRequest,
    ) -> Result<AgentSelection> {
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
            !spawn.fork || same_provider,
            "agent_spawn fork requires the parent's provider ({root_provider}), but profile {profile_name} uses {provider}"
        );
        ensure!(
            forge_providers::registry::resolve(&provider)?.selectable || same_provider,
            "This provider is not available for manual selection"
        );
        let model = if profile.model == "inherit" {
            if same_provider {
                root.model.clone()
            } else {
                "default".into()
            }
        } else {
            profile.model.clone()
        };
        let inherits_model = same_provider && model == root.model;
        let effort = if profile.reasoning_effort == "inherit" && inherits_model {
            root.effort.clone()
        } else if profile.reasoning_effort == "inherit" {
            "default".into()
        } else {
            profile.reasoning_effort.clone()
        };
        let service_tier = if profile.service_tier == "inherit" && inherits_model {
            root.service_tier
        } else if profile.service_tier == "inherit" {
            Default::default()
        } else {
            serde_json::from_value(serde_json::json!(profile.service_tier))?
        };
        let explicit_context = profile.context_window;
        let mut selection = AgentSelection {
            profile: profile_name,
            instructions: profile.instructions,
            builtin: profile.builtin,
            provider: provider.clone(),
            forked: false,
            model,
            reasoning_effort: effort,
            context_window: if explicit_context.is_some() {
                explicit_context.clone()
            } else if inherits_model && profile.inherit_context {
                root.context_window.clone()
            } else {
                None
            },
            service_tier,
            access: forge_providers::registry::resolve(&provider)?
                .capability
                .resolve_access(access),
            approval_mode: root.approval_mode,
        };
        if profile.model != "inherit"
            || profile.reasoning_effort != "inherit"
            || explicit_context.is_some()
            || profile.service_tier != "inherit"
            || !same_provider
        {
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
                explicit_context.is_none() || valid_context,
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
        root_provider: ProviderId,
        spawn: &SpawnAgentRequest,
        provider: &Provider,
        point: Option<AgentForkPoint>,
        prompt: Option<&super::AgentPromptSelection>,
    ) -> Result<PreparedAgentSpawn> {
        let selection = self.resolve(&root, root_provider, spawn).await?;
        let selection = self
            .resolve_prompt_selection(root.clone(), selection, prompt)
            .await?;
        if !spawn.fork {
            return Ok(PreparedAgentSpawn::fresh(selection));
        }
        ensure!(
            !spawn.text.trim().is_empty(),
            "child message must not be empty"
        );
        ensure!(
            provider.descriptor().capability.native_fork,
            "the parent's provider does not support conversation forks"
        );
        let point = point.context(
            "agent_spawn fork requires a provider checkpoint from a finished parent exchange",
        )?;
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
            fork: Some(PreparedAgentFork {
                agent_id: point.agent_id,
                provider_thread_id: result.provider_session_id,
            }),
        })
    }

    /// Build the child's request for one task.
    ///
    /// The parent's task travels as an `<agent_message type="new_task">`, never as user text, and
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
            // Capability resolution runs after narrowing the captured write scope.
            access: forge_providers::registry::resolve(&selection.provider)?
                .capability
                .resolve_access(super::effective_access(&root.access, &selection.access)),
            approval_mode: narrow_permission(root.approval_mode, selection.approval_mode),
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

fn narrow_permission(
    root: crate::session::ApprovalMode,
    selected: crate::session::ApprovalMode,
) -> crate::session::ApprovalMode {
    use crate::session::ApprovalMode;
    match (root, selected) {
        (ApprovalMode::Deny, _) | (_, ApprovalMode::Deny) => ApprovalMode::Deny,
        (ApprovalMode::Ask, _) | (_, ApprovalMode::Ask) => ApprovalMode::Ask,
        _ => ApprovalMode::Allow,
    }
}
