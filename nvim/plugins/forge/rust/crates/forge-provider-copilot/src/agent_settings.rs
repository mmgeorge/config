//! Own SDK agent settings for one live Copilot thread.

use crate::thread::CopilotThread;
use crate::transport::request::typed;
use copilot_sdk::rpc::{
    AgentInfo, AgentInfoSource, AgentListRequest, AgentModelPolicy, SubagentSettingsConfig,
    UpdateSubagentSettingsRequest,
};
use forge_provider_api::catalog::{AgentControls, AgentDefinition};
use forge_provider_api::{AgentOverride, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::{Arc, Mutex};

type Overrides = BTreeMap<String, AgentOverride>;

/// Retain native defaults separately from the last verified live block.
#[derive(Default)]
pub(crate) struct AgentSettings {
    baseline: Option<SubagentSettingsConfig>,
    applied: Overrides,
    hidden: Vec<AgentDefinition>,
    pending: Option<Overrides>,
    child_models: ChildModelEvidence,
}

/// Retain the model and effort Copilot actually ran under one settings revision.
#[derive(Clone, Default)]
pub(crate) struct ChildModelEvidence(Arc<Mutex<BTreeMap<String, (String, Option<String>)>>>);

impl ChildModelEvidence {
    /// Record the dispatched model and effort separately from settings readback.
    pub(crate) fn record(&self, name: &str, model: String, effort: Option<String>) {
        if !model.is_empty() {
            self.0
                .lock()
                .unwrap_or_else(|error| error.into_inner())
                .insert(name.to_owned(), (model, effort));
        }
    }

    /// Confirm only fields actually reported by the native child.
    fn confirms(&self, name: &str, choice: &AgentOverride) -> bool {
        if choice.model.is_none() && choice.effort.is_none() {
            return true;
        }
        self.0
            .lock()
            .unwrap_or_else(|error| error.into_inner())
            .get(name)
            .is_some_and(|(model, effort)| {
                choice
                    .model
                    .as_ref()
                    .is_none_or(|requested| requested == model)
                    && (choice.effort.is_none() || choice.effort == *effort)
            })
    }
}

/// Expose controls only for native agent names Copilot can select unambiguously.
pub(crate) fn definitions(agents: Vec<AgentInfo>) -> Vec<AgentDefinition> {
    let mut counts = BTreeMap::new();
    for agent in &agents {
        *counts.entry(agent.name.clone()).or_insert(0usize) += 1;
    }
    agents
        .into_iter()
        .map(|agent| {
            let path = agent.path.map(PathBuf::from);
            let stable = !agent.name.trim().is_empty()
                && counts[&agent.name] == 1
                && agent.plugin_id.is_none()
                && (matches!(agent.source, Some(AgentInfoSource::Builtin))
                    || path.as_ref().is_some_and(|path| path.is_absolute())
                        && agent.id == agent.name);
            AgentDefinition {
                controls: AgentControls {
                    model_ids: None,
                    enablement: stable && agent.disable_model_invocation != Some(true),
                    model: stable,
                    effort: stable,
                },
                name: agent.name,
                description: Some(agent.description),
                model: agent.model,
                effort: agent.reasoning_effort,
                path,
                enabled: agent.disable_model_invocation.map(|disabled| !disabled),
                applied: None,
            }
        })
        .collect()
}

impl CopilotThread {
    /// Include built-ins visible to this session, without loading prompts.
    pub(crate) async fn agent_list(&self) -> copilot_sdk::Result<Vec<AgentInfo>> {
        typed(
            "session.agent.list",
            self.sdk_session
                .rpc()
                .agent()
                .list_with_params(AgentListRequest {
                    include_built_in_agents: Some(true),
                    include_prompt: None,
                }),
        )
        .await
        .map(|reply| reply.agents)
    }

    /// Read live settings or, when no live override exists, persisted user defaults.
    async fn read_agents(
        &self,
        operation: ProviderOperation,
    ) -> Result<Option<SubagentSettingsConfig>, ProviderError> {
        typed(
            "session.tools.getSubagentSettings",
            self.sdk_session.rpc().tools().get_subagent_settings(),
        )
        .await
        .map(|reply| reply.subagents)
        .map_err(|error| crate::error::sdk_failure(operation, ProviderErrorKind::Transport, error))
    }

    /// Replace the session override only after matching preferences to fresh provider definitions.
    pub(crate) async fn apply_agents(
        &self,
        requested: &Overrides,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        let mut state = self.agent_settings.lock().await;
        if state.pending.is_none() && requested.is_empty() && state.applied.is_empty() {
            return Ok(());
        }
        let mut roles = definitions(self.agent_list().await.map_err(|error| {
            crate::error::sdk_failure(operation, ProviderErrorKind::Transport, error)
        })?);
        state.include_hidden(&mut roles);
        let mut selected = Overrides::new();
        let mut hidden = Vec::new();
        for role in roles {
            let Some(choice) = requested.get(&role.name) else {
                continue;
            };
            if !role.controls.model
                || choice.source != role.path
                || choice.enabled.is_some() && !role.controls.enablement
            {
                continue;
            }
            selected.insert(role.name.clone(), choice.clone());
            if choice.enabled == Some(false) {
                hidden.push(role);
            }
        }
        if selected.is_empty() && state.applied.is_empty() && state.pending.is_none() {
            return Ok(());
        }
        let current = self.read_agents(operation).await?;
        if state.pending.is_none() && state.applied.is_empty() {
            state.baseline = current.clone();
        }
        let previous = merge(state.baseline.clone(), &state.applied);
        if !matches_settings(&previous, &current)
            && !state.pending.as_ref().is_some_and(|pending| {
                matches_settings(&merge(state.baseline.clone(), pending), &current)
            })
        {
            // The SDK replaces the entire block. Never overwrite another client's changes.
            return Err(failure(operation, ProviderErrorKind::ResourceConflict));
        }
        if state.pending.is_none() && selected == state.applied {
            return Ok(());
        }
        let expected = merge(state.baseline.clone(), &selected);
        let subagents = if selected.is_empty() {
            None
        } else {
            expected.clone()
        };
        state.pending = Some(selected.clone());
        // If the transport loses the acknowledgement, keep the role addressable
        // for a reset even when the native list already hides it.
        for role in &hidden {
            if !state.hidden.iter().any(|prior| prior.name == role.name) {
                state.hidden.push(role.clone());
            }
        }
        typed(
            "session.tools.updateSubagentSettings",
            self.sdk_session
                .rpc()
                .tools()
                .update_subagent_settings(UpdateSubagentSettingsRequest { subagents }),
        )
        .await
        .map_err(|error| {
            crate::error::sdk_failure(operation, ProviderErrorKind::Rejected, error)
        })?;
        let actual_settings = self.read_agents(operation).await?;
        if !matches_settings(&expected, &actual_settings) {
            return Err(failure(operation, ProviderErrorKind::Rejected));
        }
        state.hidden = hidden;
        state.applied = selected;
        state.child_models = ChildModelEvidence::default();
        state.pending = None;
        Ok(())
    }
}

impl AgentSettings {
    /// Share the current revision only with turns admitted under it.
    pub(crate) fn child_models(&self) -> ChildModelEvidence {
        self.child_models.clone()
    }

    /// Copilot may omit a disabled built-in. Keep its reset action until it reappears.
    fn include_hidden(&self, roles: &mut Vec<AgentDefinition>) {
        for hidden in &self.hidden {
            if !roles.iter().any(|role| role.name == hidden.name) {
                roles.push(hidden.clone());
            }
        }
    }

    /// Display only confirmed settings for the same definition.
    pub(crate) fn describe(&self, roles: &mut Vec<AgentDefinition>) {
        self.include_hidden(roles);
        for role in roles {
            if self.pending.is_none() && role.controls.model {
                role.applied = self
                    .applied
                    .get(&role.name)
                    .filter(|choice| {
                        choice.source == role.path && self.child_models.confirms(&role.name, choice)
                    })
                    .cloned();
            }
        }
    }
}

/// Rebuild from the pre-Forge block so a field reset restores its native value.
fn merge(
    mut baseline: Option<SubagentSettingsConfig>,
    selected: &Overrides,
) -> Option<SubagentSettingsConfig> {
    for (name, choice) in selected {
        let settings = baseline.get_or_insert_default();
        if let Some(enabled) = choice.enabled {
            let disabled = settings.disabled_subagents.get_or_insert_default();
            disabled.retain(|entry| entry != name);
            if !enabled {
                disabled.push(name.clone());
            }
        }
        if choice.model.is_some() || choice.effort.is_some() {
            let entry = settings
                .agents
                .get_or_insert_default()
                .entry(name.clone())
                .or_default();
            if let Some(model) = &choice.model {
                entry.model = Some(model.clone());
                entry.model_policy = Some(AgentModelPolicy::Required);
                entry.provider_id = None;
            }
            if let Some(effort) = &choice.effort {
                entry.effort_level = Some(effort.clone());
            }
        }
    }
    baseline
}

/// Compare the typed SDK records, which do not implement PartialEq.
fn matches_settings(
    expected: &Option<SubagentSettingsConfig>,
    actual: &Option<SubagentSettingsConfig>,
) -> bool {
    let (Some(left), Some(right)) = (expected, actual) else {
        return expected.is_none() && actual.is_none();
    };
    left.max_depth == right.max_depth
        && left.max_concurrency == right.max_concurrency
        && left.context_management_tools == right.context_management_tools
        && left.disabled_subagents == right.disabled_subagents
        && match (&left.agents, &right.agents) {
            (None, None) => true,
            (Some(left), Some(right)) => {
                left.len() == right.len()
                    && left.iter().all(|(name, a)| {
                        right.get(name).is_some_and(|b| {
                            a.model == b.model
                                && a.model_policy == b.model_policy
                                && a.effort_level == b.effort_level
                                && a.provider_id == b.provider_id
                                && a.auto_invoke == b.auto_invoke
                                && a.context_tier == b.context_tier
                        })
                    })
            }
            _ => false,
        }
}
