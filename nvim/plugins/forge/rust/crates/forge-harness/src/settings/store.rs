use crate::error::{Context, Result, ensure};
use forge_history::{
    config_file::{self, Paths},
    preferences::{Editor, Records},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use super::SessionPermissions;
use super::resolution::{
    FileDefaults, SessionOrigin, SessionOverrides, WriteRestriction, write_restricted,
};
use crate::history;

/// Distinguish a missing preference from an explicit request to clear it.
fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<Option<T>>, D::Error> {
    Option::<T>::deserialize(input).map(Some)
}

/// A saved choice for one provider in utility text generation.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct UtilityModel {
    pub(crate) model: String,
    pub(crate) thinking: Option<String>,
    #[serde(default)]
    pub(crate) service_tier: crate::session::provider::ServiceTier,
}

/// Provider and model choices for titles, commit messages and other utility text.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct UtilityPreferences {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) provider: Option<String>,
    pub(crate) models: BTreeMap<String, UtilityModel>,
}

/// Explicit provider settings. A missing patch field leaves its current setting unchanged.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct ProviderPreferences {
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    model: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    effort: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    service_tier: Option<Option<crate::session::provider::ServiceTier>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    context_window: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    plan_executor: Option<Option<crate::session::PlanExecutor>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub(super) ask_model: Option<Option<super::AskModel>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub(super) features: Option<Option<BTreeMap<String, bool>>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) model_context_window: Option<crate::protocol::settings::ContextWindow>,
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    models: Option<BTreeMap<String, UtilityModel>>,
    // Preserve provider extensions that the current host does not interpret.
    #[serde(flatten)]
    extensions: BTreeMap<String, Value>,
}

impl From<&crate::protocol::settings::ProviderDefaults> for ProviderPreferences {
    fn from(defaults: &crate::protocol::settings::ProviderDefaults) -> Self {
        Self {
            model: defaults.model.clone().map(Some),
            effort: defaults.effort.clone().map(Some),
            service_tier: defaults.service_tier.map(Some),
            context_window: defaults.context_window.clone().map(Some),
            ask_model: defaults.ask_model.clone().map(Some),
            features: defaults.features.clone().map(Some),
            ..Self::default()
        }
    }
}

impl ProviderPreferences {
    fn overlay(&mut self, layer: Self) {
        if layer.model.is_some() {
            self.model = layer.model;
        }
        if layer.effort.is_some() {
            self.effort = layer.effort;
        }
        if layer.service_tier.is_some() {
            self.service_tier = layer.service_tier;
        }
        if layer.context_window.is_some() {
            self.context_window = layer.context_window;
        }
        if layer.model_context_window.is_some() {
            self.model_context_window = layer.model_context_window;
        }
        if layer.ask_model.is_some() {
            self.ask_model = layer.ask_model;
        }
        if layer.plan_executor.is_some() {
            self.plan_executor = layer.plan_executor;
        }
        if layer.provider.is_some() {
            self.provider = layer.provider;
        }
        if let Some(models) = layer.models {
            self.models
                .get_or_insert_with(Default::default)
                .extend(models);
        }
        if let Some(features) = layer.features {
            match features {
                Some(map) => self
                    .features
                    .get_or_insert_with(Default::default)
                    .get_or_insert_with(Default::default)
                    .extend(map),
                None => self.features = Some(None),
            }
        }
        self.extensions.extend(layer.extensions);
    }

    pub fn question(ask_model: super::AskModel) -> Self {
        Self {
            ask_model: Some(Some(ask_model)),
            ..Self::default()
        }
    }

    /// Keep inherited utility choices out of the selected layer.
    pub(crate) fn utility(
        mut settings: UtilityPreferences,
        previous: Option<&UtilityPreferences>,
    ) -> Self {
        if let Some(previous) = previous {
            settings
                .models
                .retain(|id, model| previous.models.get(id) != Some(model));
        }
        Self {
            provider: settings
                .provider
                .filter(|id| previous.is_none_or(|old| old.provider.as_ref() != Some(id))),
            models: (!settings.models.is_empty()).then_some(settings.models),
            ..Self::default()
        }
    }

    /// Resolve partial utility preferences against the editor's generation defaults.
    pub(crate) fn apply_utility(self, settings: &mut UtilityPreferences) -> Result<()> {
        ensure!(
            self.extensions.is_empty(),
            "unrecognized utility preference"
        );
        if self.provider.is_some() {
            settings.provider = self.provider;
        }
        if let Some(models) = self.models {
            settings.models.extend(models);
        }
        Ok(())
    }

    /// Merge the explicit fields of an edit.
    fn patch(&mut self, patch: Self) -> Result<()> {
        if let Some(model) = patch.model {
            self.model = model.map(Some);
        }
        if let Some(effort) = patch.effort {
            self.effort = effort.map(Some);
        }
        if let Some(tier) = patch.service_tier {
            self.service_tier = tier.map(Some);
        }
        if let Some(window) = patch.context_window {
            self.context_window = window.map(Some);
        }
        if let Some(executor) = patch.plan_executor {
            self.plan_executor = executor.map(Some);
        }
        if let Some(model) = patch.ask_model {
            self.ask_model = model.map(Some);
        }
        if let Some(features) = patch.features {
            self.features
                .get_or_insert_with(|| Some(BTreeMap::new()))
                .as_mut()
                .context("invalid provider features")?
                .extend(features.context("expected feature map")?);
        }
        if patch.provider.is_some() {
            self.provider = patch.provider;
        }
        if let Some(models) = patch.models {
            self.models
                .get_or_insert_with(Default::default)
                .extend(models);
        }
        for (name, value) in patch.extensions {
            if value.is_null() {
                self.extensions.remove(&name);
            } else {
                self.extensions.insert(name, value);
            }
        }
        Ok(())
    }
}

enum SettingLayerChange<'setting> {
    Replace {
        expected_revision: u64,
        setting: &'setting PortableSettings,
    },
    Patch(&'setting PortableSettings),
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq)]
#[serde(rename_all = "snake_case")]
/// Selects preference inheritance without coupling preferences to conversation formats.
pub enum SettingScope {
    /// Applies to every workspace and provider unless overridden.
    Global,
    User,
    /// Overrides global values for one canonical workspace.
    Workspace,
    /// Overrides inherited values for one Harness conversation.
    Session,
}

/// Identifies the preference layer and its workspace and session boundaries.
#[derive(Clone, Copy)]
pub(crate) struct SettingTarget<'scope> {
    pub(crate) scope: SettingScope,
    pub(crate) workspace: &'scope str,
    pub(crate) session: &'scope str,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
/// Retains portable choices without copying provider authentication or native files.
pub struct PortableSettings {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub branch_prefix: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tree_sitter_diff: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diff_delimiters: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diff_extractions: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hide_rename_references: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub logging: Option<forge_trace::LogLevel>,
    /// Session approval choice or a retained restrictive file default.
    pub approval_mode: Option<crate::session::ApprovalMode>,
    /// Controls reported file authorization and requested OS isolation independently of approval mode.
    pub access: Option<crate::session::AccessPolicy>,
    /// Write restriction preserved across resets of the editable access group.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub write_access: Option<WriteRestriction>,
    /// Explicit sandbox choice for this session.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sandbox_override: Option<bool>,
    /// Restore the file default when committing a session patch.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub clear_sandbox_override: bool,
    /// Selects the check shell used by Harness execution.
    pub shell: Option<crate::session::CheckShell>,
    /// Allows the root agent to edit project checks in this conversation.
    pub check_editing: Option<bool>,
    /// Automatically allows reported tui-test commands unless a saved rule denies them.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tui_test: Option<bool>,
    /// Overrides the duration of future approval requests.
    pub approval_timeout: Option<crate::session::InputTimeout>,
    /// Limits each tool invocation and shell command; defaults to ten minutes.
    pub tool_timeout: Option<crate::session::InputTimeout>,
    /// Enable provider-native delegation for interactive prompts.
    pub subagent_tools: Option<bool>,
    /// Enables editor-backed code queries and permission-checked rename tools.
    pub lsp_tools: Option<bool>,
    /// Exposes read-only session history tools independently of configuration inspection.
    pub session_tools: Option<bool>,
    /// Shows the latest thought beside live status, enabled by default.
    pub status_thoughts: Option<bool>,
    /// Shows token counts and throughput in Thinking and Thought headings, enabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_token_usage: Option<bool>,
    /// Shows context growth as `before → after` in exchange headings, disabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_context_growth: Option<bool>,
    /// Shows top-level transcript gutter guides, enabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_transcript_guides: Option<bool>,
    /// Shows exchange timestamps, enabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_exchange_timestamps: Option<bool>,
    /// Pins the opening prompt while scrolling, enabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_sticky_prompt: Option<bool>,
    /// Automatic following at the bottom of a live transcript, enabled by default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub auto_scroll_timeline: Option<bool>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    /// Records selection by source identity, independent of provider display names.
    pub skill: BTreeMap<String, bool>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    /// Records server selection by catalog identity.
    pub mcp: BTreeMap<String, bool>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub provider_settings: BTreeMap<String, ProviderPreferences>,
}

impl PortableSettings {
    /// Read display and worktree choices before a Harness session exists.
    pub fn editor_preferences(paths: Vec<PathBuf>) -> Result<BTreeMap<String, Value>> {
        let mut settings = Self::default();
        for path in paths {
            settings.inherit(config_file::section(&path, "settings")?);
        }
        let mut fields: BTreeMap<String, Value> =
            serde_json::from_value(serde_json::to_value(settings)?)?;
        fields.retain(|key, _| {
            matches!(
                key.as_str(),
                "branch_prefix"
                    | "tree_sitter_diff"
                    | "diff_delimiters"
                    | "diff_extractions"
                    | "hide_rename_references"
            )
        });
        Ok(fields)
    }

    /// Resolve the exchange heading sections these settings select, applying each default.
    pub(crate) fn heading_display(&self) -> forge_transcript::heading::HeadingDisplay {
        forge_transcript::heading::HeadingDisplay::from_settings(
            self.show_token_usage,
            self.show_context_growth,
        )
    }

    /// Merge explicit choices and named resource selections, preserving inherited values.
    pub(crate) fn inherit(&mut self, overriding: Self) {
        if overriding.approval_mode.is_some() {
            self.approval_mode = overriding.approval_mode;
        }
        if overriding.access.is_some() {
            self.access = overriding.access;
        }
        if overriding.write_access.is_some() {
            self.write_access = overriding.write_access;
        }
        if overriding.sandbox_override.is_some() {
            self.sandbox_override = overriding.sandbox_override;
        }
        if overriding.shell.is_some() {
            self.shell = overriding.shell;
        }
        if overriding.check_editing.is_some() {
            self.check_editing = overriding.check_editing;
        }
        if overriding.tui_test.is_some() {
            self.tui_test = overriding.tui_test;
        }
        if overriding.subagent_tools.is_some() {
            self.subagent_tools = overriding.subagent_tools;
        }
        if overriding.lsp_tools.is_some() {
            self.lsp_tools = overriding.lsp_tools;
        }
        if overriding.session_tools.is_some() {
            self.session_tools = overriding.session_tools;
        }
        if overriding.status_thoughts.is_some() {
            self.status_thoughts = overriding.status_thoughts;
        }
        if overriding.show_token_usage.is_some() {
            self.show_token_usage = overriding.show_token_usage;
        }
        if overriding.show_context_growth.is_some() {
            self.show_context_growth = overriding.show_context_growth;
        }
        if overriding.show_transcript_guides.is_some() {
            self.show_transcript_guides = overriding.show_transcript_guides;
        }
        if overriding.show_exchange_timestamps.is_some() {
            self.show_exchange_timestamps = overriding.show_exchange_timestamps;
        }
        if overriding.show_sticky_prompt.is_some() {
            self.show_sticky_prompt = overriding.show_sticky_prompt;
        }
        if overriding.auto_scroll_timeline.is_some() {
            self.auto_scroll_timeline = overriding.auto_scroll_timeline;
        }
        if overriding.approval_timeout.is_some() {
            self.approval_timeout = overriding.approval_timeout;
        }
        if overriding.tool_timeout.is_some() {
            self.tool_timeout = overriding.tool_timeout;
        }
        for (key, preferences) in overriding.provider_settings {
            self.provider_settings
                .entry(key)
                .or_default()
                .overlay(preferences);
        }
        if overriding.branch_prefix.is_some() {
            self.branch_prefix = overriding.branch_prefix;
        }
        if overriding.tree_sitter_diff.is_some() {
            self.tree_sitter_diff = overriding.tree_sitter_diff;
        }
        if overriding.diff_delimiters.is_some() {
            self.diff_delimiters = overriding.diff_delimiters;
        }
        if overriding.diff_extractions.is_some() {
            self.diff_extractions = overriding.diff_extractions;
        }
        if overriding.hide_rename_references.is_some() {
            self.hide_rename_references = overriding.hide_rename_references;
        }
        if overriding.logging.is_some() {
            self.logging = overriding.logging;
        }
        self.skill.extend(overriding.skill);
        self.mcp.extend(overriding.mcp);
    }

    /// Validate settings before persisting a layer.
    pub(crate) fn validate_layer(&self) -> Result<()> {
        if let Some(timeout) = self.approval_timeout {
            timeout.validate()?;
        }
        if let Some(timeout) = self.tool_timeout {
            timeout.require_expiry()?;
        }
        if let Some(access) = &self.access {
            access.clone().validate()?;
        }
        if let Some(shell) = self.shell {
            crate::session::shell::executable(shell)?;
        }
        Ok(())
    }

    pub(crate) fn initial_permissions(&self) -> SessionPermissions {
        let mut access = self.access.clone().unwrap_or_default();
        if let Some(enabled) = self.sandbox_override {
            access.sandbox = enabled;
        }
        SessionPermissions {
            access,
            approval_mode: self.approval_mode.unwrap_or_default(),
        }
    }

    /// Keep the conversation's scopes while refreshing the workspace's directories and isolation.
    pub(crate) fn session_access(
        &self,
        session: &crate::session::SessionInfo,
    ) -> crate::session::AccessPolicy {
        let mut access = self.initial_permissions().access;
        access.read_access = session.access.read_access;
        access.write_access = session.access.write_access;
        access
    }

    /// Apply the same override resolution on first open, resume and workspace changes.
    pub(crate) fn apply_session(
        &mut self,
        session: &mut crate::session::SessionInfo,
        capability: &crate::session::provider::ProviderCapability,
        overrides: Option<Self>,
        origin: SessionOrigin,
    ) -> Result<()> {
        if let Some(layer) = overrides {
            self.inherit(SessionOverrides::read(layer).into_settings());
        }
        let permissions = match origin {
            SessionOrigin::Fresh => self.initial_permissions(),
            SessionOrigin::Resume => SessionPermissions {
                access: self.session_access(session),
                approval_mode: session.approval_mode,
            },
        };
        session.approval_mode = permissions.approval_mode;
        session.access = capability.resolve_access(permissions.access.validate()?);
        if let Some(shell) = self.shell {
            crate::session::shell::executable(shell)?;
            session.shell = shell;
        }
        session.approval_timeout = self.approval_timeout.unwrap_or_default().validate()?;
        session.tool_timeout = self.tool_timeout.unwrap_or_default().require_expiry()?;
        Ok(())
    }
}

/// Describe the model controls a new conversation inherits before the provider opens.
#[derive(Debug, Deserialize, Serialize)]
pub struct InitialModel {
    pub model: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) model_label: Option<String>,
    pub effort: String,
    pub(crate) service_tier: crate::session::provider::ServiceTier,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) context_window: Option<String>,
}

impl InitialModel {
    /// Start with the host configuration or the workspace's last selection.
    pub(crate) fn inherit(
        model: String,
        effort: String,
        preference: Option<&crate::session::HarnessPreference>,
    ) -> Self {
        let Some(saved) = preference else {
            return Self {
                model,
                model_label: None,
                effort,
                service_tier: Default::default(),
                context_window: None,
            };
        };
        let setting = saved.model_setting.get(&saved.model);
        Self {
            model: saved.model.clone(),
            model_label: setting.and_then(|setting| setting.label.clone()),
            effort: saved.effort.clone(),
            service_tier: saved.service_tier,
            context_window: setting.and_then(|setting| setting.context_window.clone()),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Carries optimistic concurrency across windows, processes, and providers.
pub struct SettingsSnapshot {
    /// Changes on every accepted preference mutation.
    pub revision: u64,
    /// Contains the resolved global, workspace, and session preferences.
    pub desired: PortableSettings,
    /// Contains this provider's model, tuning choices and native feature overrides.
    pub provider: Option<ProviderPreferences>,
}

impl SettingsSnapshot {
    /// Read provider-local Ask settings, defaulting to the planning model.
    pub(crate) fn ask_model(&self) -> Result<super::AskModel> {
        self.provider
            .as_ref()
            .and_then(|provider| provider.ask_model.clone())
            .unwrap_or_else(|| Some(super::AskModel::default()))
            .context("read Ask model settings")
    }

    /// Apply the optional plan executor without changing the remembered main model.
    pub(crate) fn apply_provider_defaults(
        &self,
        session: &mut crate::session::SessionInfo,
    ) -> Result<()> {
        if let Some(executor) = self
            .provider
            .as_ref()
            .and_then(|value| value.plan_executor.clone())
        {
            session.plan_executor = executor.context("saved plan executor cannot be null")?;
        }
        Ok(())
    }
}

/// Retain decoded settings from one compatibility-checked preference snapshot.
pub(crate) struct WorkspaceSettings {
    pub(crate) settings: SettingsSnapshot,
    pub(crate) layers: crate::protocol::settings::Layers,
    pub(crate) choice: Option<crate::session::HarnessPreference>,
    pub(crate) config_root: Option<PathBuf>,
    pub(crate) agent_overrides: BTreeMap<String, forge_provider_api::session::AgentOverride>,
    pub(crate) copilot_instruction_exclusions: std::collections::BTreeSet<String>,
    /// Exact settings rows used at startup, excluding the optional
    /// workspace choice which the owner may seed after opening.
    seed_identity: [u8; 32],
}

impl WorkspaceSettings {
    /// Combine this workspace's agent preferences with one session's skill and server choices.
    pub(crate) fn resource_overrides(
        &self,
        descriptor: &forge_provider_api::ProviderDescriptor,
        settings: &PortableSettings,
    ) -> forge_provider_api::session::ResourceOverrides {
        let prefix = format!("native:{}:", descriptor.kind.as_str());
        let choices = |saved: &BTreeMap<String, bool>| {
            saved
                .iter()
                .filter_map(|(key, enabled)| {
                    key.strip_prefix(&prefix)
                        .map(|name| (name.to_owned(), *enabled))
                })
                .collect()
        };
        // Tool isolation is reported independently of the delegation toggle.
        let native_agents = descriptor.capability.integration.native_delegation
            && settings.subagent_tools.unwrap_or(true);
        forge_provider_api::session::ResourceOverrides {
            native_agents,
            agent_overrides: if native_agents {
                self.agent_overrides.clone()
            } else {
                BTreeMap::new()
            },
            skill_overrides: choices(&settings.skill),
            mcp_overrides: choices(&settings.mcp),
            copilot_instruction_exclusions: self.copilot_instruction_exclusions.clone(),
        }
    }
}

/// Reuse decoded workspace preferences while the configuration and history files are unchanged.
#[derive(Clone)]
pub(crate) struct SettingsCache {
    state: std::sync::Arc<std::sync::Mutex<CachedSettings>>,
}

struct CachedSettings {
    store: SettingsStore,
    version: i64,
    workspaces: BTreeMap<(String, String), std::sync::Arc<WorkspaceSettings>>,
}

impl SettingsCache {
    /// Keep the bootstrap connection and its directory lease for the life of the host.
    #[expect(
        clippy::disallowed_methods,
        reason = "initialize history once and retain the read-only preferences attachment"
    )]
    pub(crate) fn new(root: &Path) -> Result<Self> {
        let connection = crate::history::database::HistoryConnection::open(root)?;
        let cached = CachedSettings {
            store: SettingsStore { connection },
            version: -1,
            workspaces: BTreeMap::new(),
        };
        Ok(Self {
            state: std::sync::Arc::new(std::sync::Mutex::new(cached)),
        })
    }

    /// Read one workspace's committed preferences. A new commit invalidates decoded snapshots.
    pub(crate) fn workspace(
        &self,
        workspace: &str,
        provider: &str,
    ) -> Result<std::sync::Arc<WorkspaceSettings>> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("settings cache poisoned"))?;
        let cached = &mut *state;
        let key = (workspace.to_owned(), provider.to_owned());
        loop {
            let version = cached.data_version(workspace)?;
            if cached.version != version {
                cached.version = version;
                cached.workspaces.clear();
            }
            if let Some(snapshot) = cached.workspaces.get(&key) {
                return Ok(snapshot.clone());
            }
            let snapshot =
                std::sync::Arc::new(cached.store.workspace_settings(workspace, provider, None)?);
            // The read and decoding can overlap an external writer. Only publish a
            // snapshot whose preferences version survived the entire cache miss.
            if cached.data_version(workspace)? == version {
                cached.workspaces.insert(key, snapshot.clone());
                return Ok(snapshot);
            }
        }
    }

    /// Check a captured snapshot before it can authorize opening a binding.
    pub(crate) fn current(
        &self,
        workspace: &str,
        provider: &str,
        snapshot: &std::sync::Arc<WorkspaceSettings>,
    ) -> Result<bool> {
        // A sibling can finish resolving its inherited model while this binding opens.
        // That correction changes the workspace mirror without changing the launch policy.
        let current = self.workspace(workspace, provider)?;
        Ok(std::sync::Arc::ptr_eq(&current, snapshot)
            || (current.seed_identity == snapshot.seed_identity
                && match (&current.choice, &snapshot.choice) {
                    (Some(current), Some(previous)) => {
                        current.access == previous.access
                            && current.shell == previous.shell
                            && current.approval_timeout == previous.approval_timeout
                            && current.tool_timeout == previous.tool_timeout
                            && current.plan_executor == previous.plan_executor
                            && current.service_tier == previous.service_tier
                    }
                    (None, None) => true,
                    _ => false,
                }))
    }

    /// Seed a missing workspace choice and adopt the resulting version only if
    /// every other startup record remains identical.
    pub(crate) fn seed_preference(
        &self,
        root: &Path,
        workspace: &str,
        provider: &str,
        snapshot: &std::sync::Arc<WorkspaceSettings>,
        choice: &crate::session::HarnessPreference,
    ) -> Result<std::sync::Arc<WorkspaceSettings>> {
        ensure!(
            self.current(workspace, provider, snapshot)? && snapshot.choice.is_none(),
            "startup settings changed before seeding the workspace preference"
        );
        crate::history::preferences::seed_preference(root, workspace, provider, choice)?;
        let refreshed = self.workspace(workspace, provider)?;
        ensure!(
            refreshed.seed_identity == snapshot.seed_identity
                && refreshed
                    .choice
                    .as_ref()
                    .is_some_and(|saved| saved.model == choice.model
                        && saved.effort == choice.effort
                        && saved.service_tier == choice.service_tier
                        && saved.model_setting == choice.model_setting),
            "startup settings changed while seeding the workspace preference"
        );
        Ok(refreshed)
    }
}

impl CachedSettings {
    fn data_version(&self, workspace: &str) -> Result<i64> {
        use std::hash::{Hash, Hasher};
        let mut hash = std::collections::hash_map::DefaultHasher::new();
        let connection = &self.store.connection;
        let root = connection.data_root();
        let paths = Paths::load(root)?;
        for path in [
            paths.global,
            paths.user,
            root.join("resources.json"),
            Paths::workspace(&root.join(workspace).to_string_lossy()),
        ] {
            if path.try_exists()? {
                std::fs::read(path)?.hash(&mut hash);
            }
        }
        let history = forge_history::history_file::History::load(connection.data_root())?;
        serde_json::to_vec(&history.providers)?.hash(&mut hash);
        Ok(hash.finish() as i64)
    }
}

#[cfg(test)]
mod startup_settings_tests {
    use super::*;
    use std::sync::Arc;

    #[test]
    fn startup_settings_cache_observes_host_preference_commits() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let _writer = SettingsStore::open(root)?;
        let cache = SettingsCache::new(root)?;
        let workspace = root.to_string_lossy();
        let first = cache.workspace(&workspace, "copilot")?;
        assert!(Arc::ptr_eq(
            &first,
            &cache.workspace(&workspace, "copilot")?
        ));

        let exclusions = crate::history::preferences::WorkspaceExclusion::CopilotInstruction;
        exclusions.set(root, root, "orchard/instructions.md", true)?;
        assert!(!cache.current(&workspace, "copilot", &first)?);
        let refreshed = cache.workspace(&workspace, "copilot")?;
        assert_eq!(first.settings.revision, refreshed.settings.revision);
        assert!(
            refreshed
                .copilot_instruction_exclusions
                .contains("orchard/instructions.md")
        );
        Ok(())
    }
}

/// Owns Forge preference persistence separately from provider configuration files.
///
/// The history connection owns only session overrides.
pub struct SettingsStore {
    connection: crate::history::database::HistoryConnection,
}

fn layer_key<'a>(
    scope: SettingScope,
    workspace: &'a str,
    session: &'a str,
) -> (&'static str, &'a str) {
    match scope {
        SettingScope::Global => ("global", ""),
        SettingScope::User => ("user", ""),
        SettingScope::Workspace => ("workspace", workspace),
        SettingScope::Session => ("session", session),
    }
}

fn layer_path(root: &Path, scope: &str, identity: &str) -> Result<PathBuf> {
    let paths = Paths::load(root)?;
    Ok(match scope {
        "global" => paths.global,
        "user" => paths.user,
        "workspace" => Paths::workspace(&root.join(identity).to_string_lossy()),
        _ => crate::error::bail!("invalid settings scope {scope}"),
    })
}

// A checkout cannot authorize its own tool access. Remember the exact controls
// confirmed locally, separately from the tracked document.
fn unapproved_controls(
    layer: &mut PortableSettings,
    approved: &PortableSettings,
) -> PortableSettings {
    let mut blocked = PortableSettings::default();
    blocked.access = unconfirmed(&mut layer.access, &approved.access);
    blocked.write_access = unconfirmed(&mut layer.write_access, &approved.write_access);
    blocked.approval_mode = unconfirmed(&mut layer.approval_mode, &approved.approval_mode);
    blocked.shell = unconfirmed(&mut layer.shell, &approved.shell);
    blocked.check_editing = unconfirmed_grant(&mut layer.check_editing, approved.check_editing);
    blocked.tui_test = unconfirmed_grant(&mut layer.tui_test, approved.tui_test);
    blocked.session_tools = unconfirmed_grant(&mut layer.session_tools, approved.session_tools);
    blocked.subagent_tools = unconfirmed_grant(&mut layer.subagent_tools, approved.subagent_tools);
    blocked.lsp_tools = unconfirmed_grant(&mut layer.lsp_tools, approved.lsp_tools);
    blocked.skill = unconfirmed_grants(&mut layer.skill, &approved.skill);
    blocked.mcp = unconfirmed_grants(&mut layer.mcp, &approved.mcp);
    for (name, provider) in &mut layer.provider_settings {
        let approved_window = approved
            .provider_settings
            .get(name)
            .and_then(|entry| entry.model_context_window);
        if let Some(window) = unconfirmed(&mut provider.model_context_window, &approved_window) {
            blocked
                .provider_settings
                .entry(name.clone())
                .or_default()
                .model_context_window = Some(window);
        }
        if provider.features.is_some()
            && approved
                .provider_settings
                .get(name)
                .is_none_or(|entry| entry.features != provider.features)
        {
            blocked
                .provider_settings
                .entry(name.clone())
                .or_default()
                .features = provider.features.take();
        }
    }
    blocked
}

fn unconfirmed<T: PartialEq>(requested: &mut Option<T>, approved: &Option<T>) -> Option<T> {
    requested.take_if(|value| Some(&*value) != approved.as_ref())
}

fn unconfirmed_grant(requested: &mut Option<bool>, approved: Option<bool>) -> Option<bool> {
    requested.take_if(|enabled| *enabled && approved != Some(true))
}

fn unconfirmed_grants(
    requested: &mut BTreeMap<String, bool>,
    approved: &BTreeMap<String, bool>,
) -> BTreeMap<String, bool> {
    requested
        .extract_if(.., |id, enabled| {
            *enabled && approved.get(id) != Some(&true)
        })
        .collect()
}

pub(super) fn read_layer(root: &Path, scope: &str, identity: &str) -> Result<PortableSettings> {
    if scope == "workspace" && identity.is_empty() {
        return Ok(PortableSettings::default());
    }
    let path = layer_path(root, scope, identity)?;
    let mut layer = FileDefaults::read(config_file::section(&path, "settings")?).into_settings();
    if scope == "workspace" {
        let approved = Records::load(root)?
            .get(&format!("trusted:{identity}"))?
            .unwrap_or_default();
        unapproved_controls(&mut layer, &FileDefaults::read(approved).into_settings());
    }
    validate_config(&layer)?;
    Ok(layer)
}

fn prepare_file_edit(setting: &mut PortableSettings, previous: &PortableSettings) -> Result<()> {
    use crate::session::{DirectoryScope, WriteScope};
    ensure!(
        setting.approval_mode.is_none() || setting.approval_mode == previous.approval_mode,
        "change approval mode through /permissions"
    );
    ensure!(
        setting.check_editing.is_none()
            && setting.tui_test.is_none()
            && setting.sandbox_override.is_none()
            && !setting.clear_sandbox_override,
        "permission overrides require a session"
    );
    ensure!(
        !write_restricted(setting) || write_restricted(previous),
        "change read and write scope through /permissions"
    );
    if let Some(access) = &setting.access {
        ensure!(
            access.read_access == DirectoryScope::Workspace
                && access.write_access != WriteScope::Full,
            "change read and write scope through /permissions"
        );
    }
    setting.approval_mode = previous.approval_mode;
    setting.write_access = None;
    if write_restricted(previous) {
        if let Some(access) = &mut setting.access {
            access.write_access = WriteScope::Off;
        } else {
            setting.write_access = Some(WriteRestriction::Off);
        }
    }
    Ok(())
}

fn validate_config(layer: &PortableSettings) -> Result<()> {
    for (id, selection) in &layer.provider_settings {
        if let Some(crate::protocol::settings::ContextWindow::Tokens(tokens)) =
            selection.model_context_window
        {
            ensure!(tokens > 0, "context window must be a positive token count");
        }
        if id != "commit" {
            ensure!(
                selection.model.is_none()
                    && selection.effort.is_none()
                    && selection.context_window.is_none()
                    && selection.service_tier.is_none(),
                "select the main model through /model"
            );
        }
    }
    layer.validate_layer()
}

fn write_file(
    root: &Path,
    scope: &str,
    identity: &str,
    setting: &PortableSettings,
    editor: &mut Editor,
) -> Result<()> {
    validate_config(setting)?;
    let path = layer_path(root, scope, identity)?;
    if scope == "workspace" {
        ensure!(!identity.is_empty(), "workspace settings need a workspace");
        let key = format!("trusted:{identity}");
        let approved = FileDefaults::read(editor.get(&key)?.unwrap_or_default()).into_settings();
        let mut document =
            FileDefaults::read(config_file::section(&path, "settings")?).into_settings();
        let mut pending = unapproved_controls(&mut document, &approved);
        pending.inherit(setting.clone());
        let confirmed = unapproved_controls(&mut setting.clone(), &PortableSettings::default());
        editor.set(&key, &confirmed)?;
        return write_settings_section(&path, &pending);
    }
    write_settings_section(&path, setting)
}

fn write_settings_section(path: &Path, settings: &PortableSettings) -> Result<()> {
    let mut document = toml_edit::ser::to_document(settings)
        .map_err(|error| crate::HarnessError::External(Box::new(error)))
        .context("serialize settings")?;
    if let Some(access) = document
        .get_mut("access")
        .and_then(toml_edit::Item::as_table_like_mut)
    {
        access.remove("read_access");
        if settings
            .access
            .as_ref()
            .is_some_and(|access| access.write_access == crate::session::WriteScope::Workspace)
        {
            access.remove("write_access");
        }
    }
    config_file::update_section(path, "settings", document)?;
    Ok(())
}

fn resolve_settings(
    revision: u64,
    layers: &crate::protocol::settings::Layers,
    provider: &str,
) -> SettingsSnapshot {
    let mut desired = FileDefaults::resolve(layers).into_settings();
    desired.inherit(layers.session.clone());
    let provider = desired.provider_settings.get(provider).cloned();
    SettingsSnapshot {
        revision,
        desired,
        provider,
    }
}

fn decode_host_preference<T: Default + serde::de::DeserializeOwned>(
    payload: Option<&Value>,
) -> Result<T> {
    Ok(payload
        .cloned()
        .map(serde_json::from_value)
        .transpose()
        .context("decode launch resource preference")?
        .unwrap_or_default())
}

impl SettingsStore {
    /// Read persistent settings without creating or repairing their schema.
    #[expect(
        clippy::disallowed_methods,
        reason = "the settings store must own its attachment and control its write mode"
    )]
    pub(crate) fn read_only(data_root: &Path) -> Result<Self> {
        crate::history::layout::prepare(data_root)?;
        Ok(Self {
            connection: crate::history::database::HistoryConnection::read_only(data_root)?,
        })
    }

    /// Open persistent settings for writing.
    #[expect(
        clippy::disallowed_methods,
        reason = "the settings store must own its attachment and control its write mode"
    )]
    pub fn open(data_root: &Path) -> Result<Self> {
        Ok(Self {
            connection: crate::history::database::HistoryConnection::open(data_root)?,
        })
    }

    /// Register the physical dotfiles root if its canonical value has changed.
    pub(crate) fn configure_catalog(&self, config_dir: &Path) -> Result<()> {
        let root = dunce::canonicalize(config_dir).context("config_dir does not exist")?;
        let mut editor = Records::edit(self.connection.data_root())?;
        editor.records.catalog = Some(root);
        editor.commit()?;
        Ok(())
    }

    /// Resolve the Forge configuration directory independently of the active workspace.
    pub(crate) fn catalog_root(&self) -> Result<Option<PathBuf>> {
        Ok(Records::load(self.connection.data_root())?.catalog)
    }

    /// Load the settings, native resource preferences and remembered model used at launch.
    pub(crate) fn workspace_settings(
        &self,
        workspace: &str,
        provider: &str,
        session: Option<&str>,
    ) -> Result<WorkspaceSettings> {
        let agent_key = crate::session::agents::preferences::key(workspace, provider);
        let exclusion_key = (provider == "copilot").then(|| {
            crate::history::preferences::WorkspaceExclusion::CopilotInstruction
                .key(Path::new(workspace))
        });
        let root = self.connection.data_root();
        let records = Records::load(root)?;
        let revision = records.revision;
        let layers = self.layers(workspace, session.unwrap_or_default())?;
        let agents = records.host.get(&agent_key);
        let exclusions = exclusion_key.and_then(|key| records.host.get(&key));
        let config_root = records.catalog;
        use sha2::{Digest, Sha256};
        let seed_identity = Sha256::digest(serde_json::to_vec(&(
            workspace,
            provider,
            revision,
            &layers,
            &agents,
            &exclusions,
            &config_root,
        ))?)
        .into();
        Ok(WorkspaceSettings {
            settings: resolve_settings(revision, &layers, provider),
            layers,
            choice: crate::history::preferences::load_preference(
                self.connection.data_root(),
                workspace,
                provider,
            )?,
            config_root,
            agent_overrides: decode_host_preference(agents)?,
            copilot_instruction_exclusions: decode_host_preference(exclusions)?,
            seed_identity,
        })
    }

    /// Resolve current portable layers and provider-local tuning.
    /// Reject unsupported or malformed saved settings without replacing user choices.
    pub fn get(&self, workspace: &str, session: &str, provider: &str) -> Result<SettingsSnapshot> {
        let revision = Records::load(self.connection.data_root())?.revision;
        Ok(resolve_settings(
            revision,
            &self.layers(workspace, session)?,
            provider,
        ))
    }

    /// Resolve the selected configuration tab without higher-priority overrides.
    pub(crate) fn through_scope(
        &self,
        workspace: &str,
        scope: SettingScope,
        provider: &str,
    ) -> Result<SettingsSnapshot> {
        let revision = Records::load(self.connection.data_root())?.revision;
        let mut layers = self.layers(workspace, "")?;
        if scope == SettingScope::Global {
            layers.user = PortableSettings::default();
        }
        if scope != SettingScope::Workspace {
            layers.workspace = PortableSettings::default();
        }
        Ok(resolve_settings(revision, &layers, provider))
    }

    fn layers(&self, workspace: &str, session: &str) -> Result<crate::protocol::settings::Layers> {
        Ok(crate::protocol::settings::Layers {
            global: self.portable_layer("global", "")?,
            user: self.portable_layer("user", "")?,
            workspace: self.portable_layer("workspace", workspace)?,
            session: if session.is_empty() {
                PortableSettings::default()
            } else {
                self.portable_layer("session", session)?
            },
        })
    }

    /// Replace one complete layer atomically, rejecting stale revisions without effects.
    pub fn update(
        &mut self,
        expected_revision: u64,
        scope: SettingScope,
        workspace: &str,
        session: &str,
        setting: &PortableSettings,
    ) -> Result<u64> {
        self.write_layer(
            SettingLayerChange::Replace {
                expected_revision,
                setting,
            },
            SettingTarget {
                scope,
                workspace,
                session,
            },
        )
    }

    /// Merge explicit fields into the latest layer while holding its write transaction.
    pub(crate) fn patch(
        &mut self,
        target: SettingTarget<'_>,
        setting: &PortableSettings,
    ) -> Result<u64> {
        self.write_layer(SettingLayerChange::Patch(setting), target)
    }

    /// Merge explicit defaults and one provider's choices into the global settings.
    ///
    /// The settings revision advances even without a file change, so that a session-only edit
    /// invalidates settings read before it.
    pub(crate) fn patch_global(
        &mut self,
        provider: &str,
        defaults: Option<&PortableSettings>,
        choices: Option<ProviderPreferences>,
    ) -> Result<u64> {
        let root = self.connection.data_root();
        let mut editor = Records::edit(root)?;
        if defaults.is_some() || choices.is_some() {
            let previous = read_layer(root, "global", "")?;
            let mut setting = previous.clone();
            if let Some(defaults) = defaults {
                setting.inherit(defaults.clone());
                setting = FileDefaults::read(setting).into_settings();
                prepare_file_edit(&mut setting, &previous)?;
            }
            if let Some(choices) = choices {
                setting
                    .provider_settings
                    .entry(provider.into())
                    .or_default()
                    .patch(choices)?;
            }
            write_file(root, "global", "", &setting, &mut editor)?;
        }
        editor.records.revision += 1;
        let revision = editor.records.revision;
        editor.commit()?;
        Ok(revision)
    }

    fn write_layer(
        &mut self,
        change: SettingLayerChange<'_>,
        target: SettingTarget<'_>,
    ) -> Result<u64> {
        let (scope, identity) = layer_key(target.scope, target.workspace, target.session);
        let root = self.connection.data_root();
        let mut editor = Records::edit(root)?;
        let revision = editor.records.revision;
        if let SettingLayerChange::Replace {
            expected_revision, ..
        } = change
        {
            ensure!(
                revision == expected_revision,
                "settings revision conflict: expected {expected_revision}, current {revision}"
            );
        }
        let previous = self.portable_layer(scope, identity)?;
        let mut setting = match change {
            SettingLayerChange::Replace { setting, .. } => setting.clone(),
            SettingLayerChange::Patch(patch) if scope == "session" => {
                SessionOverrides::patch(previous.clone(), patch)
            }
            SettingLayerChange::Patch(patch) => {
                let mut setting = previous.clone();
                setting.inherit(patch.clone());
                setting
            }
        };
        if scope == "session" {
            setting = SessionOverrides::read(setting).into_settings();
        } else {
            prepare_file_edit(&mut setting, &previous)?;
        }
        setting.validate_layer()?;
        if scope == "session" {
            let transaction = rusqlite::Transaction::new_unchecked(
                &self.connection,
                rusqlite::TransactionBehavior::Immediate,
            )?;
            history::set_settings_overrides(&transaction, identity, &setting)?;
            transaction.commit()?;
        } else {
            write_file(root, scope, identity, &setting, &mut editor)?;
        }
        editor.records.revision += 1;
        let revision = editor.records.revision;
        editor.commit()?;
        Ok(revision)
    }

    /// Merge explicit directory grants into global settings without replacing concurrent preferences.
    pub(crate) fn grant_directories(
        &mut self,
        grants: &[crate::session::approvals::directory::DirectoryGrant],
    ) -> Result<()> {
        use crate::session::approvals::directory::DirectoryOperation;
        let root = self.connection.data_root();
        let mut editor = Records::edit(root)?;
        let mut settings = read_layer(root, "global", "")?;
        let access = settings.access.get_or_insert_with(Default::default);
        for grant in grants {
            let directories = match grant.operation {
                DirectoryOperation::Read => &mut access.readable_directory,
                DirectoryOperation::Write => &mut access.writable_directory,
            };
            if !directories.contains(&grant.path) {
                directories.push(grant.path.clone());
            }
        }
        *access = access.clone().validate()?;
        write_file(root, "global", "", &settings, &mut editor)?;
        editor.records.revision += 1;
        editor.commit()?;
        Ok(())
    }

    /// Save provider-local tuning without translating model identifiers across providers.
    pub(crate) fn save_scoped_provider(
        &mut self,
        expected_revision: u64,
        scope: SettingScope,
        workspace: &str,
        provider: &str,
        setting: &ProviderPreferences,
    ) -> Result<u64> {
        let mut layer = self.layer_settings(scope, workspace, "")?;
        let preference = layer.provider_settings.entry(provider.into()).or_default();
        preference.patch(setting.clone())?;
        self.update(expected_revision, scope, workspace, "", &layer)
    }

    /// Read one writable layer without copying inherited overrides into its source scope.
    pub fn layer_settings(
        &self,
        scope: SettingScope,
        workspace: &str,
        session: &str,
    ) -> Result<PortableSettings> {
        let (scope, identity) = layer_key(scope, workspace, session);
        self.portable_layer(scope, identity)
    }

    fn portable_layer(&self, scope: &str, identity: &str) -> Result<PortableSettings> {
        if scope == "session" {
            let layer =
                history::settings_overrides(&self.connection, identity)?.unwrap_or_default();
            return Ok(SessionOverrides::read(layer).into_settings());
        }
        read_layer(self.connection.data_root(), scope, identity)
    }
}

#[cfg(test)]
mod provider_preference_tests {
    use super::*;

    /// Patch model selection and effort independently, including explicit clears.
    fn provider_patch(model: Option<&str>, effort: Option<Option<&str>>) -> ProviderPreferences {
        ProviderPreferences {
            model: model.map(|model| Some(model.into())),
            effort: effort.map(|effort| effort.map(str::to_owned)),
            ..Default::default()
        }
    }

    /// Save one global provider patch against the expected revision.
    fn save(store: &mut SettingsStore, revision: u64, patch: &ProviderPreferences) -> Result<u64> {
        store.save_scoped_provider(revision, SettingScope::Global, "", "commit", patch)
    }

    /// Check that concurrent provider patches preserve unmodified preferences.
    #[test]
    fn provider_patch_preserves_other_preferences_and_rejects_stale_writers() {
        let fixture = tempfile::tempdir().unwrap();
        let mut first = SettingsStore::open(fixture.path()).unwrap();
        let mut second = SettingsStore::open(fixture.path()).unwrap();
        save(
            &mut first,
            0,
            &provider_patch(Some("haiku"), Some(Some("low"))),
        )
        .unwrap();
        assert!(save(&mut second, 0, &provider_patch(Some("other"), None)).is_err());
        save(&mut second, 1, &provider_patch(None, Some(Some("high")))).unwrap();
        let snapshot = first.get("workspace", "session", "commit").unwrap();
        assert_eq!(snapshot.revision, 2);
        assert_eq!(
            snapshot.provider.unwrap(),
            provider_patch(Some("haiku"), Some(Some("high")))
        );
        assert!(
            first
                .get("workspace", "session", "fixture-delta")
                .unwrap()
                .provider
                .is_none()
        );
        save(&mut first, 2, &provider_patch(None, Some(None))).unwrap();
        assert_eq!(
            first
                .get("workspace", "session", "commit")
                .unwrap()
                .provider
                .unwrap(),
            provider_patch(Some("haiku"), None)
        );
    }
}
