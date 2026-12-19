use crate::error::{Context, Result, ensure};
use rusqlite::{OptionalExtension, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use super::receipt::SettingsRequest;
use crate::session::ShellCommand;
use crate::storage::configuration::event_settings;

const SETTINGS_FORMAT_VERSION: u32 = 5;

/// Distinguish a missing preference from an explicit request to clear it.
pub(super) fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<Option<T>>, D::Error> {
    Option::<T>::deserialize(input).map(Some)
}

/// A saved choice for one provider in background or commit generation.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct BackgroundModel {
    pub model: String,
    pub thinking: Option<String>,
    #[serde(default)]
    pub service_tier: crate::provider::ServiceTier,
}

/// Preferences for background generation, stored under its purpose key.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct BackgroundPreferences {
    pub auto_compaction: crate::session::AutoCompaction,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    pub models: BTreeMap<String, BackgroundModel>,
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
    service_tier: Option<Option<crate::provider::ServiceTier>>,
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
    features: Option<Option<BTreeMap<String, bool>>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    confirmed_revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    auto_compaction: Option<crate::session::AutoCompaction>,
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    models: Option<BTreeMap<String, BackgroundModel>>,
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
    /// Patch model selection and effort independently, including explicit clears.
    pub fn tuning(model: Option<Option<String>>, effort: Option<Option<String>>) -> Self {
        Self {
            model,
            effort,
            ..Self::default()
        }
    }

    pub(crate) fn question(ask_model: super::AskModel) -> Self {
        Self {
            ask_model: Some(Some(ask_model)),
            ..Self::default()
        }
    }

    /// Background generation stores its purpose-specific fields alongside provider defaults.
    pub fn background(settings: BackgroundPreferences) -> Self {
        Self {
            auto_compaction: Some(settings.auto_compaction),
            provider: settings.provider,
            models: Some(settings.models),
            ..Self::default()
        }
    }

    pub fn background_settings(self) -> Result<BackgroundPreferences> {
        ensure!(
            self.extensions.is_empty(),
            "unrecognized background preference"
        );
        Ok(BackgroundPreferences {
            auto_compaction: self
                .auto_compaction
                .context("missing background auto_compaction")?,
            provider: self.provider,
            models: self.models.context("missing background models")?,
        })
    }

    /// Apply an explicit edit or replay an already accepted configuration patch.
    fn patch(&mut self, patch: Self, revision: Option<u64>) -> Result<()> {
        if let Some(revision) = revision
            && (patch.model.is_some()
                || patch.effort.is_some()
                || patch.service_tier.is_some()
                || patch.context_window.is_some()
                || patch.plan_executor.is_some()
                || patch.auto_compaction.is_some()
                || patch.provider.is_some()
                || patch.models.is_some()
                || !patch.extensions.is_empty())
        {
            self.confirmed_revision = Some(revision);
        }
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
            if revision.is_some() {
                self.features
                    .get_or_insert_with(|| Some(BTreeMap::new()))
                    .as_mut()
                    .context("invalid provider features")?
                    .extend(features.context("expected feature map")?);
            } else {
                self.features = features.map(Some);
            }
        }
        if patch.auto_compaction.is_some() {
            self.auto_compaction = patch.auto_compaction;
        }
        if patch.provider.is_some() {
            self.provider = patch.provider;
        }
        if patch.models.is_some() {
            self.models = patch.models;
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

type SessionLayerWriter = fn(&rusqlite::Transaction<'_>, &str, &PortableSettings) -> Result<()>;

#[derive(Deserialize, Serialize)]
struct SettingsRecord<Payload> {
    format_version: u32,
    payload: Payload,
}

impl<Payload> SettingsRecord<Payload> {
    fn encode(payload: &Payload) -> Result<String>
    where
        Payload: Serialize,
    {
        Ok(serde_json::to_string(&SettingsRecord {
            format_version: SETTINGS_FORMAT_VERSION,
            payload,
        })?)
    }

    fn decode(encoded: &str) -> Result<Option<Payload>>
    where
        Payload: serde::de::DeserializeOwned,
    {
        #[derive(Deserialize)]
        struct Format {
            format_version: u32,
        }
        let record: Format = serde_json::from_str(encoded).context("read saved settings record")?;
        ensure!(
            record.format_version == SETTINGS_FORMAT_VERSION,
            "unsupported saved settings record format"
        );
        let record: Self =
            serde_json::from_str(encoded).context("decode current settings record")?;
        Ok(Some(record.payload))
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq)]
#[serde(rename_all = "snake_case")]
/// Selects preference inheritance without coupling preferences to conversation formats.
pub enum SettingScope {
    /// Applies to every workspace and provider unless overridden.
    Global,
    /// Overrides global values for one canonical workspace.
    Workspace,
    /// Overrides inherited values for one Harness conversation.
    Session,
}

/// Identifies the preference layer and its workspace and session boundaries.
#[derive(Clone, Copy)]
pub(crate) struct SettingTarget<'scope> {
    pub scope: SettingScope,
    pub workspace: &'scope str,
    pub session: &'scope str,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
/// Retains portable choices without copying provider authentication or native files.
pub struct PortableSettings {
    /// Default approval policy for newly created sessions.
    pub approval_mode: Option<crate::session::ApprovalMode>,
    /// Requests native compaction after completed turns reach this token threshold.
    pub auto_compaction: Option<crate::session::AutoCompaction>,
    /// Controls reported file authorization and requested OS isolation independently of approval mode.
    pub access: Option<crate::session::AccessPolicy>,
    /// Selects the check shell used by Harness execution.
    pub shell: Option<crate::session::CheckShell>,
    /// Automatic validation boundary for the editor's work queue.
    pub check_timing: Option<crate::checks::CheckTiming>,
    /// Enables automatic completion checks, defaulting to disabled when omitted.
    pub automatic_checks: Option<bool>,
    /// Allows the root agent to edit project checks in this conversation.
    pub check_editing: Option<bool>,
    /// Automatically allows reported tui-test commands unless a saved rule denies them.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tui_test: Option<bool>,
    /// Selects compaction before accepted plan execution.
    pub plan_compact: Option<bool>,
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
    #[serde(default)]
    /// Records selection by source identity, independent of provider display names.
    pub skill: BTreeMap<String, bool>,
    #[serde(default)]
    /// Records server selection by catalog identity.
    pub mcp: BTreeMap<String, bool>,
}

impl PortableSettings {
    /// Report only fields the replacement layer publishes, in declaration order.
    fn changed_fields(&self, previous: &Self) -> Vec<String> {
        [
            (
                "approval_mode",
                self.approval_mode != previous.approval_mode,
            ),
            (
                "auto_compaction",
                self.auto_compaction != previous.auto_compaction,
            ),
            ("access", self.access != previous.access),
            ("shell", self.shell != previous.shell),
            ("check_timing", self.check_timing != previous.check_timing),
            (
                "automatic_checks",
                self.automatic_checks != previous.automatic_checks,
            ),
            (
                "check_editing",
                self.check_editing != previous.check_editing,
            ),
            (
                "tui_test",
                self.tui_test.is_some() && self.tui_test != previous.tui_test,
            ),
            ("plan_compact", self.plan_compact != previous.plan_compact),
            (
                "approval_timeout",
                self.approval_timeout != previous.approval_timeout,
            ),
            ("tool_timeout", self.tool_timeout != previous.tool_timeout),
            (
                "subagent_tools",
                self.subagent_tools != previous.subagent_tools,
            ),
            ("lsp_tools", self.lsp_tools != previous.lsp_tools),
            (
                "session_tools",
                self.session_tools != previous.session_tools,
            ),
            (
                "status_thoughts",
                self.status_thoughts != previous.status_thoughts,
            ),
            (
                "show_token_usage",
                self.show_token_usage.is_some()
                    && self.show_token_usage != previous.show_token_usage,
            ),
            (
                "show_context_growth",
                self.show_context_growth.is_some()
                    && self.show_context_growth != previous.show_context_growth,
            ),
            (
                "show_transcript_guides",
                self.show_transcript_guides.is_some()
                    && self.show_transcript_guides != previous.show_transcript_guides,
            ),
            (
                "show_exchange_timestamps",
                self.show_exchange_timestamps.is_some()
                    && self.show_exchange_timestamps != previous.show_exchange_timestamps,
            ),
            (
                "show_sticky_prompt",
                self.show_sticky_prompt.is_some()
                    && self.show_sticky_prompt != previous.show_sticky_prompt,
            ),
            ("skill", self.skill != previous.skill),
            ("mcp", self.mcp != previous.mcp),
        ]
        .into_iter()
        .filter(|(_, changed)| *changed)
        .map(|(name, _)| name.to_owned())
        .collect()
    }

    /// Keep legacy settings readable without scheduling completion checks.
    pub fn automatic_checks_enabled(&self) -> bool {
        false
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
        if overriding.auto_compaction.is_some() {
            self.auto_compaction = overriding.auto_compaction;
        }
        if overriding.access.is_some() {
            self.access = overriding.access;
        }
        if overriding.shell.is_some() {
            self.shell = overriding.shell;
        }
        if overriding.check_timing.is_some() {
            self.check_timing = overriding.check_timing;
        }
        if overriding.automatic_checks.is_some() {
            self.automatic_checks = overriding.automatic_checks;
        }
        if overriding.check_editing.is_some() {
            self.check_editing = overriding.check_editing;
        }
        if overriding.tui_test.is_some() {
            self.tui_test = overriding.tui_test;
        }
        if overriding.plan_compact.is_some() {
            self.plan_compact = overriding.plan_compact;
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
        if overriding.approval_timeout.is_some() {
            self.approval_timeout = overriding.approval_timeout;
        }
        if overriding.tool_timeout.is_some() {
            self.tool_timeout = overriding.tool_timeout;
        }
        self.skill.extend(overriding.skill);
        self.mcp.extend(overriding.mcp);
    }

    /// Validate settings before persisting a layer or replaying its mutation.
    pub(crate) fn validate_layer(&self) -> Result<()> {
        if let Some(policy) = &self.auto_compaction {
            policy.validate(None)?;
        }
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
            shell.executable()?;
        }
        Ok(())
    }

    /// Apply validated portable choices while preserving provider-local model identity.
    pub fn apply(
        &self,
        providers: forge_provider_api::registry::ProviderCatalog,
        session: &mut crate::session::HarnessSession,
        native_compact: bool,
    ) -> Result<()> {
        if let Some(mode) = self.approval_mode {
            session.approval_mode = mode;
        }
        if let Some(policy) = &self.auto_compaction {
            policy.validate(session.context_usage.as_ref())?;
            session.auto_compaction = policy.clone();
        }
        if let Some(access) = &self.access {
            session.access = access.clone().validate()?;
        }
        session.access = providers
            .resolve(&providers.select(&session.provider)?)?
            .capability
            .resolve_access(session.access.clone());
        if let Some(shell) = self.shell {
            shell.executable()?;
            session.shell = shell;
        }
        if let Some(enabled) = self.plan_compact {
            session.plan_compact = enabled && native_compact;
        }
        if let Some(timeout) = self.approval_timeout {
            session.approval_timeout = timeout.validate()?;
        }
        if let Some(timeout) = self.tool_timeout {
            session.tool_timeout = timeout.require_expiry()?;
        }
        Ok(())
    }
}

/// Describe the model controls a new conversation inherits before the provider opens.
#[derive(Debug, Deserialize, Serialize)]
pub struct InitialModel {
    pub model: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_label: Option<String>,
    pub effort: String,
    pub service_tier: crate::provider::ServiceTier,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub context_window: Option<String>,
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

    fn apply(&mut self, defaults: &ProviderPreferences) -> Result<()> {
        if let Some(Some(model)) = &defaults.model {
            ensure!(!model.trim().is_empty(), "saved model cannot be empty");
            if self.model != *model {
                self.model_label = None;
                self.model.clone_from(model);
            }
        }
        if let Some(Some(effort)) = &defaults.effort {
            ensure!(!effort.trim().is_empty(), "saved effort cannot be empty");
            self.effort.clone_from(effort);
        }
        if let Some(tier) = defaults.service_tier {
            self.service_tier = tier.context("saved service tier cannot be null")?;
        }
        if let Some(window) = &defaults.context_window {
            self.context_window.clone_from(window);
        }
        Ok(())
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
    /// Identifies the settings revision at which the global provider defaults were last saved
    /// explicitly, or none for defaults saved before saves recorded it.
    #[serde(skip)]
    pub provider_revision: Option<u64>,
}

impl SettingsSnapshot {
    /// Resolve model defaults against the workspace choice from the same read.
    pub(crate) fn initial_model(
        &self,
        saved: Option<&crate::session::HarnessPreference>,
        model: String,
        effort: String,
    ) -> Result<InitialModel> {
        let mut selection = InitialModel::inherit(model, effort, saved);
        if let Some(defaults) = self.applicable_defaults(saved) {
            selection.apply(defaults)?;
        }
        Ok(selection)
    }

    /// Get whether the workspace's last confirmed model choice is newer than the global
    /// provider defaults, so a new session in that workspace starts from the workspace choice.
    ///
    /// A choice confirmed in a session belongs to its workspace and provider. An explicit edit of
    /// the global defaults afterwards is the newer default for every workspace, so the most recent
    /// of the two decides. A workspace record that never confirmed a choice, such as the one a
    /// first session writes, yields to the global defaults.
    pub fn workspace_choice_is_newer(
        &self,
        preference: Option<&crate::session::HarnessPreference>,
    ) -> bool {
        match (
            preference.and_then(|preference| preference.confirmed_revision),
            self.provider_revision,
        ) {
            (Some(workspace), Some(global)) => workspace >= global,
            (Some(_), None) => true,
            (None, _) => false,
        }
    }

    /// Apply provider-local defaults only when creating a conversation, unless the workspace has
    /// confirmed a newer choice of its own (`workspace_choice_is_newer`).
    pub fn apply_provider_defaults(
        &self,
        session: &mut crate::session::HarnessSession,
        preference: Option<&crate::session::HarnessPreference>,
    ) -> Result<()> {
        let Some(defaults) = self.applicable_defaults(preference) else {
            return Ok(());
        };
        let mut selection = InitialModel {
            model: session.model.clone(),
            model_label: session.model_label.clone(),
            effort: session.effort.clone(),
            service_tier: session.service_tier,
            context_window: session.context_window.clone(),
        };
        selection.apply(defaults)?;
        if matches!(defaults.model, Some(Some(_))) {
            session.select_model(selection.model, selection.model_label);
        }
        session.effort = selection.effort;
        session.service_tier = selection.service_tier;
        session.context_window = selection.context_window;
        if let Some(executor) = defaults.plan_executor.clone() {
            session.plan_executor = executor.context("saved plan executor cannot be null")?;
        }
        Ok(())
    }

    fn applicable_defaults(
        &self,
        preference: Option<&crate::session::HarnessPreference>,
    ) -> Option<&ProviderPreferences> {
        self.provider
            .as_ref()
            .filter(|_| !self.workspace_choice_is_newer(preference))
    }
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ApplicationState {
    #[default]
    #[serde(alias = "")]
    Unverified,
    Accepted,
    Applied,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
/// Separates persisted intent from the configuration confirmed for one conversation.
pub struct SettingsApplication {
    /// Identifies the newest configuration operation accepted for this conversation.
    pub operation_id: Option<String>,
    /// Identifies the preferences the operation attempts to apply.
    pub desired_revision: u64,
    /// Identifies the last successfully applied preference revision.
    pub applied_revision: Option<u64>,
    /// Increments after each confirmed configuration application.
    pub generation: u64,
    /// Reports application independently of any subsequent execution resume.
    pub state: ApplicationState,
    /// Retains the last confirmed portable configuration after failed applications.
    pub effective: Option<PortableSettings>,
}

impl SettingsApplication {
    /// Report the application state of a session with no saved evidence.
    pub(crate) fn unverified() -> Self {
        Self::default()
    }

    /// Record an accepted operation while retaining the last confirmed settings.
    pub(crate) fn begin(&mut self, operation: &str, revision: u64) {
        self.operation_id = Some(operation.into());
        self.desired_revision = revision;
        self.state = ApplicationState::Accepted;
    }

    /// Confirm a matching operation and revision, advancing its applied generation.
    pub(crate) fn confirm(
        &mut self,
        operation: &str,
        revision: u64,
        effective: PortableSettings,
    ) -> Result<()> {
        ensure!(
            self.operation_id.as_deref() == Some(operation),
            "configuration operation was superseded"
        );
        ensure!(
            self.desired_revision == revision,
            "configuration revision was superseded"
        );
        let generation = self
            .generation
            .checked_add(1)
            .context("configuration generation exhausted")?;
        self.applied_revision = Some(revision);
        self.generation = generation;
        self.effective = Some(effective);
        self.state = ApplicationState::Applied;
        Ok(())
    }
}

/// Keeps catalog bindings and enablement intent in the same committed database snapshot.
#[derive(Clone)]
pub(crate) struct CatalogSnapshot {
    /// Contains the preference revision governing this catalog.
    pub(crate) settings: SettingsSnapshot,
    /// Contains only explicitly imported skill sources.
    pub(crate) skill: Vec<super::SkillResource>,
    /// Contains only explicitly imported MCP definitions without resolved credentials.
    pub(crate) server: Vec<super::catalog::ServerResource>,
}

/// Retain decoded settings from one compatibility-checked preference snapshot.
pub(crate) struct WorkspaceSettings {
    pub(crate) catalog: CatalogSnapshot,
    pub(crate) layers: crate::protocol::settings::Layers,
    pub(crate) choice: Option<crate::session::HarnessPreference>,
    pub(crate) config_root: Option<PathBuf>,
    pub(crate) agent_overrides: BTreeMap<String, forge_provider_api::session::AgentOverride>,
    pub(crate) copilot_instruction_exclusions: std::collections::BTreeSet<String>,
    /// Exact settings and resource rows used at startup, excluding the optional
    /// workspace choice which the owner may seed after opening.
    seed_identity: [u8; 32],
}

/// Keep a validated read handle and reuse decoded workspace preferences while SQLite reports
/// no commit. Every writer, including settings outside the revision counter, crosses this fence.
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
        let connection = crate::storage::database::HistoryConnection::open(root)?;
        let cached = CachedSettings {
            store: SettingsStore { connection },
            version: -1,
            workspaces: BTreeMap::new(),
        };
        Ok(Self {
            state: std::sync::Arc::new(std::sync::Mutex::new(cached)),
        })
    }

    /// Read the host's initial process switches from the retained bootstrap connection.
    pub(crate) fn provider_features(&self) -> Result<super::ProviderFeatures> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("settings cache poisoned"))?;
        Ok(state.store.provider_features()?.1)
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
            let version = cached.data_version()?;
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
            if cached.data_version()? == version {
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
                            && current.plan_compact == previous.plan_compact
                            && current.service_tier == previous.service_tier
                            && current.confirmed_revision == previous.confirmed_revision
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
        crate::storage::preferences::seed_preference(root, workspace, provider, choice)?;
        let refreshed = self.workspace(workspace, provider)?;
        ensure!(
            refreshed.seed_identity == snapshot.seed_identity
                && refreshed.choice.as_ref() == Some(choice),
            "startup settings changed while seeding the workspace preference"
        );
        Ok(refreshed)
    }
}

impl CachedSettings {
    fn data_version(&self) -> Result<i64> {
        Ok(self
            .store
            .connection
            .query_row("PRAGMA preferences.data_version", [], |row| row.get(0))?)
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

        let exclusions = crate::storage::preferences::WorkspaceExclusion::CopilotInstruction;
        exclusions.set(root, root, "orchard/instructions.md", true)?;
        assert!(!cache.current(&workspace, "copilot", &first)?);
        let refreshed = cache.workspace(&workspace, "copilot")?;
        assert_eq!(
            first.catalog.settings.revision,
            refreshed.catalog.settings.revision
        );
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
/// The connection opens history as its main database and attaches settings as `preferences`,
/// so the session layer and application snapshots it writes beside portable settings commit in
/// one transaction that locks history before settings. The connection also retains the state
/// version lease.
pub struct SettingsStore {
    connection: crate::storage::database::HistoryConnection,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Retains one accepted preference revision and the fields changed by that mutation.
pub(crate) struct SettingsMutation {
    /// Identifies the desired state committed before runtime application begins.
    pub(crate) revision: u64,
    /// Lists changed field names without recording preference values in the timeline.
    pub(crate) field: Vec<String>,
}

/// Carry a configuration's recovery intent and how long its settings half may retry contention.
pub(crate) struct IntentCommit<'intent> {
    pub(crate) intent: &'intent crate::storage::configuration::ConfigurationIntent,
    pub(crate) retry_until: Option<std::time::Instant>,
}

#[derive(Deserialize, Serialize)]
struct SettingsReceipt<Request> {
    request: Request,
    mutation: SettingsMutation,
}

fn decode_settings(
    revision: i64,
    global: Option<String>,
    workspace: Option<String>,
    session: Option<String>,
    provider: Option<String>,
) -> Result<(SettingsSnapshot, crate::protocol::settings::Layers)> {
    let decode_layer = |payload: Option<String>| -> Result<PortableSettings> {
        Ok(payload
            .as_deref()
            .map(SettingsRecord::decode)
            .transpose()?
            .flatten()
            .unwrap_or_default())
    };
    let layers = crate::protocol::settings::Layers {
        global: decode_layer(global)?,
        workspace: decode_layer(workspace)?,
        session: session
            .as_deref()
            .map(serde_json::from_str)
            .transpose()
            .context("decode session settings overrides")?
            .unwrap_or_default(),
    };
    let mut desired = layers.global.clone();
    desired.inherit(layers.workspace.clone());
    desired.inherit(layers.session.clone());
    let mut provider = provider
        .as_deref()
        .map(serde_json::from_str::<Option<ProviderPreferences>>)
        .transpose()?
        .flatten();
    let provider_revision = provider
        .as_mut()
        .and_then(|defaults| defaults.confirmed_revision.take());
    Ok((
        SettingsSnapshot {
            revision: u64::try_from(revision)?,
            desired,
            provider,
            provider_revision,
        },
        layers,
    ))
}

fn decode_resource(
    scope: &str,
    payload: &str,
) -> Result<(crate::provider::ResourceScope, super::ImportedResource)> {
    let scope = match scope {
        "global" => crate::provider::ResourceScope::Global,
        "workspace" => crate::provider::ResourceScope::Workspace,
        _ => crate::error::bail!("unsupported resource scope {scope}"),
    };
    Ok((scope, serde_json::from_str(payload)?))
}

fn decode_host_preference<T: Default + serde::de::DeserializeOwned>(
    payload: Option<String>,
) -> Result<T> {
    Ok(payload
        .as_deref()
        .map(serde_json::from_str)
        .transpose()
        .context("decode launch resource preference")?
        .unwrap_or_default())
}

impl SettingsStore {
    #[cfg(test)]
    pub(crate) fn execute_test_sql(&self, sql: &str) -> Result<()> {
        self.connection.execute_batch(sql)?;
        Ok(())
    }
    /// Read persistent settings without creating or repairing their schema.
    #[expect(
        clippy::disallowed_methods,
        reason = "the settings store must own its attachment and control its write mode"
    )]
    pub(crate) fn read_only(data_root: &Path) -> Result<Self> {
        crate::storage::layout::prepare(data_root)?;
        Ok(Self {
            connection: crate::storage::database::HistoryConnection::read_only(data_root)?,
        })
    }

    /// Open persistent settings writable beside their disposable application state.
    #[expect(
        clippy::disallowed_methods,
        reason = "the settings store must own its attachment and control its write mode"
    )]
    pub fn open(data_root: &Path) -> Result<Self> {
        Self::with_layer_view(
            crate::storage::database::HistoryConnection::open_settings_writer(data_root)?,
        )
    }

    /// Initialize the settings connection for its validated history schema.
    pub(crate) fn with_layer_view(
        connection: crate::storage::database::HistoryConnection,
    ) -> Result<Self> {
        connection.execute_batch(
                "CREATE TEMP VIEW setting_layer AS SELECT * FROM preferences.persistent_setting_layer;
                 CREATE TEMP TRIGGER setting_layer_insert INSTEAD OF INSERT ON setting_layer BEGIN
                    INSERT INTO persistent_setting_layer VALUES (NEW.scope, NEW.identity, NEW.payload)
                    ON CONFLICT(scope,identity) DO UPDATE SET payload=excluded.payload;
                 END;",
            )?;
        Ok(Self { connection })
    }

    /// Read switches and their edit revision together without resolving a session or catalog.
    pub(crate) fn provider_features(&self) -> Result<(u64, super::ProviderFeatures)> {
        super::ProviderFeatures::read(&self.connection)
    }

    /// Register the physical dotfiles root if its canonical value has changed.
    pub fn configure_catalog(&self, config_dir: &Path) -> Result<()> {
        let root = dunce::canonicalize(config_dir).context("config_dir does not exist")?;
        self.connection.execute("INSERT INTO setting_catalog VALUES (1,?1) ON CONFLICT(id) DO UPDATE SET root=excluded.root WHERE setting_catalog.root IS NOT excluded.root",
            [root.to_string_lossy().as_ref()])?;
        Ok(())
    }

    /// Resolve the Forge configuration directory independently of the active workspace.
    pub fn catalog_root(&self) -> Result<Option<PathBuf>> {
        crate::storage::preferences::catalog_root(&self.connection)
            .map_err(crate::HarnessError::from)
    }

    /// Read catalog additions and disabled-by-default selections from one SQLite snapshot.
    pub(crate) fn catalog(
        &self,
        _providers: forge_provider_api::registry::ProviderCatalog,
        workspace: &str,
        session: &str,
        provider: &str,
    ) -> Result<CatalogSnapshot> {
        Ok(self
            .workspace_settings(workspace, provider, Some(session))?
            .catalog)
    }

    /// Read all launch-relevant rows in one statement. Decode portable settings and each resource once.
    pub(crate) fn workspace_settings(
        &self,
        workspace: &str,
        provider: &str,
        session: Option<&str>,
    ) -> Result<WorkspaceSettings> {
        let agent_key = crate::agent::preferences::key(workspace, provider);
        let exclusion_key = (provider == "copilot").then(|| {
            crate::storage::preferences::WorkspaceExclusion::CopilotInstruction
                .key(Path::new(workspace))
        });
        let (revision, global, layer, session, defaults, choice, resources, agents, exclusions, config_root) =
            self.connection.prepare_cached(
                "SELECT revision,
                    (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='global' AND identity=''),
                    (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='workspace' AND identity=?1),
                    (SELECT json_extract(settings, '$.overrides') FROM main.session WHERE id=?3 AND deleted=0),
                    (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='provider' AND identity=?2),
                    (SELECT payload FROM preferences.preference_record WHERE workspace=?1 AND backend=?2),
                    (SELECT json_group_array(json_object('scope',scope,'payload',payload)) FROM
                        (SELECT scope,payload FROM preferences.setting_resource
                         WHERE scope='global' OR (scope='workspace' AND identity=?1) ORDER BY id)),
                    (SELECT payload FROM preferences.host_preference WHERE name=?4),
                    (SELECT payload FROM preferences.host_preference WHERE name=?5),
                    (SELECT root FROM preferences.setting_catalog WHERE id=1)
                 FROM preferences.setting_revision WHERE id=1"
            )?.query_row(params![workspace, provider, session, agent_key, exclusion_key], |row| {
                Ok((row.get::<_, i64>(0)?, row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?, row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?, row.get::<_, Option<String>>(5)?,
                    row.get::<_, String>(6)?, row.get::<_, Option<String>>(7)?,
                    row.get::<_, Option<String>>(8)?, row.get::<_, Option<String>>(9)?))
            })?;
        use sha2::{Digest, Sha256};
        let seed_identity = Sha256::digest(serde_json::to_vec(&(
            workspace,
            provider,
            revision,
            &global,
            &layer,
            &session,
            &defaults,
            &resources,
            &agents,
            &exclusions,
            &config_root,
        ))?)
        .into();
        #[derive(Deserialize)]
        struct Resource {
            scope: String,
            payload: String,
        }
        let (settings, layers) = decode_settings(revision, global, layer, session, defaults)?;
        let mut catalog = CatalogSnapshot {
            settings,
            skill: Vec::new(),
            server: Vec::new(),
        };
        for Resource { scope, payload } in serde_json::from_str::<Vec<Resource>>(&resources)? {
            let (scope, resource) = decode_resource(&scope, &payload)?;
            match resource {
                super::ImportedResource::Skill { mut resource } => {
                    resource.scope = Some(scope);
                    catalog.skill.push(resource);
                }
                resource => {
                    if let Some(mut resource) = resource.server()? {
                        resource.scope = Some(scope);
                        catalog.server.push(resource);
                    }
                }
            }
        }
        Ok(WorkspaceSettings {
            catalog,
            layers,
            choice: crate::storage::preferences::decode_preference(choice.as_deref())?,
            config_root: config_root.map(PathBuf::from),
            agent_overrides: decode_host_preference(agents)?,
            copilot_instruction_exclusions: decode_host_preference(exclusions)?,
            seed_identity,
        })
    }

    /// Resolve explicitly imported skills for one workspace.
    pub(crate) fn skills(
        &self,
        _providers: forge_provider_api::registry::ProviderCatalog,
        workspace: &str,
        _provider: &str,
    ) -> Result<Vec<super::SkillResource>> {
        let mut skill = Vec::new();
        for (scope, resource) in self.imported(workspace)? {
            if let super::ImportedResource::Skill { mut resource } = resource {
                resource.scope = Some(scope);
                skill.push(resource);
            }
        }
        Ok(skill)
    }

    /// Resolve explicitly imported MCP definitions without credential values.
    pub(crate) fn servers(
        &self,
        _providers: forge_provider_api::registry::ProviderCatalog,
        workspace: &str,
        _provider: &str,
    ) -> Result<Vec<super::catalog::ServerResource>> {
        let mut server = Vec::new();
        for (scope, resource) in self.imported(workspace)? {
            if let Some(mut resource) = resource.server()? {
                resource.scope = Some(scope);
                server.push(resource);
            }
        }
        Ok(server)
    }

    fn imported(
        &self,
        workspace: &str,
    ) -> Result<Vec<(crate::provider::ResourceScope, super::ImportedResource)>> {
        let mut statement = self.connection.prepare(
            "SELECT scope, payload FROM setting_resource
            WHERE scope='global' OR (scope='workspace' AND identity=?1) ORDER BY id",
        )?;
        statement
            .query_map([workspace], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
            })?
            .map(|entry| {
                let (scope, payload) = entry?;
                decode_resource(&scope, &payload)
            })
            .collect()
    }

    /// Preview native definitions and report collisions against the current effective selection.
    pub(crate) fn preview_import(
        &self,
        providers: forge_provider_api::registry::ProviderCatalog,
        kind: super::ImportKind,
        source: &Path,
        scope: SettingScope,
        workspace: &str,
        session: &str,
        provider: &str,
    ) -> Result<super::NativeImport> {
        let namespace = match scope {
            SettingScope::Global => "global".to_owned(),
            SettingScope::Workspace => format!("workspace:{workspace}"),
            SettingScope::Session => {
                crate::error::bail!("Resource imports require global or workspace scope")
            }
        };
        let mut preview =
            super::NativeImport::read(kind, source, &namespace, Path::new(workspace))?;
        let catalog = self.catalog(providers, workspace, session, provider)?;
        preview.revision = catalog.settings.revision;
        let desired = catalog.settings.desired;
        for candidate in &mut preview.candidate {
            candidate.conflict = if candidate.kind == "skill" {
                catalog
                    .skill
                    .iter()
                    .filter(|resource| {
                        resource.name == candidate.name
                            && resource.id != candidate.id
                            && desired.skill.get(&resource.id) != Some(&false)
                    })
                    .map(|resource| resource.id.clone())
                    .collect()
            } else {
                catalog
                    .server
                    .iter()
                    .filter(|resource| {
                        resource.name == candidate.name
                            && resource.id != candidate.id
                            && desired.mcp.get(&resource.id) != Some(&false)
                    })
                    .map(|resource| resource.id.clone())
                    .collect()
            };
        }
        Ok(preview)
    }

    /// Resolve current portable layers and provider-local tuning without implicit imports.
    /// Reject unsupported or malformed saved settings without replacing user choices.
    pub fn get(&self, workspace: &str, session: &str, provider: &str) -> Result<SettingsSnapshot> {
        let (revision, global, workspace, session, provider) = self
            .connection
            .prepare_cached(
                "SELECT revision,
                (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='global' AND identity=''),
                (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='workspace' AND identity=?1),
                (SELECT json_extract(settings, '$.overrides') FROM session WHERE id=?2 AND deleted=0),
                (SELECT payload FROM preferences.persistent_setting_layer WHERE scope='provider' AND identity=?3)
             FROM preferences.setting_revision WHERE id=1",
            )?
            .query_row(params![workspace, session, provider], |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                ))
            })?;
        Ok(decode_settings(revision, global, workspace, session, provider)?.0)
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
        Ok(self
            .write_layer(
                SettingLayerChange::Replace {
                    expected_revision,
                    setting,
                },
                crate::settings::SettingTarget {
                    scope,
                    workspace,
                    session,
                },
                None,
                &[],
            )?
            .revision)
    }

    /// Merge explicit fields into the latest layer while holding its write transaction.
    pub(crate) fn patch(
        &mut self,
        target: SettingTarget<'_>,
        setting: &PortableSettings,
    ) -> Result<u64> {
        Ok(self
            .write_layer(SettingLayerChange::Patch(setting), target, None, &[])?
            .revision)
    }

    /// Commit the host's recovery intent before writing settings without holding either database lock across the other writer.
    ///
    /// Only a command that applies an external settings revision passes `expected_revision`;
    /// every other configuration merges its explicit fields at the current revision.
    pub(crate) fn commit_configuration<T>(
        &mut self,
        expected_revision: Option<u64>,
        target: SettingTarget<'_>,
        portable: Option<&PortableSettings>,
        provider: Option<(&str, &ProviderPreferences)>,
        intent: Option<IntentCommit<'_>>,
        apply: impl FnOnce() -> Result<T>,
    ) -> Result<T> {
        if let Some(expected_revision) = expected_revision {
            let revision = u64::try_from(self.connection.query_row(
                "SELECT revision FROM setting_revision WHERE id=1",
                [],
                |row| row.get::<_, i64>(0),
            )?)?;
            ensure!(
                revision == expected_revision,
                "settings revision conflict: expected {expected_revision}, current {revision}"
            );
        }
        let value = apply()?;
        if let Some(IntentCommit {
            intent,
            retry_until,
        }) = intent
        {
            // The host half has committed, and replaying an intent is idempotent, so contention
            // retries without risking a second application.
            crate::storage::database::retry_while_busy(retry_until, || {
                self.recover_configuration(intent)
            })?;
        } else {
            let session_layer = self.configuration_session_writer();
            let transaction = self
                .connection
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            let revision = u64::try_from(transaction.query_row(
                "SELECT revision FROM setting_revision WHERE id=1",
                [],
                |row| row.get::<_, i64>(0),
            )?)?;
            Self::write_configuration(
                &transaction,
                revision,
                target,
                portable,
                provider,
                None,
                session_layer,
            )?;
            transaction.commit()?;
        }
        Ok(value)
    }

    /// Apply the settings half of a configuration whose session half already committed.
    ///
    /// The host commits the session and its intent row before the settings transaction, so a
    /// process that stops between the two leaves the intent for recovery. Another session may
    /// have advanced the settings revision in the meantime; the intent holds explicit fields
    /// rather than a whole document, so they are merged at the current revision instead of
    /// failing the captured-revision check on every reopen. A replay of an intent the settings
    /// store already recorded is a no-op, checked inside the same write transaction.
    pub(crate) fn recover_configuration(
        &mut self,
        intent: &crate::storage::configuration::ConfigurationIntent,
    ) -> Result<()> {
        let session_layer = self.configuration_session_writer();
        Self::recover_configuration_with_session_layer(&mut self.connection, intent, session_layer)
    }

    fn configuration_session_writer(&self) -> Option<SessionLayerWriter> {
        Some(event_settings::patch_overrides)
    }

    /// Replay the persistent effect with the supplied history schema's session layer writer.
    ///
    /// The attached connection acquires history before settings. The callback shares that
    /// transaction, and a repeated operation skips both writes.
    pub(crate) fn recover_configuration_with_session_layer(
        connection: &mut rusqlite::Connection,
        intent: &crate::storage::configuration::ConfigurationIntent,
        session_layer: Option<SessionLayerWriter>,
    ) -> Result<()> {
        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let recorded: Option<(String, String)> = transaction
            .query_row(
                "SELECT session_id, payload FROM setting_operation WHERE id=?1",
                [&intent.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        if let Some((owner, encoded_receipt)) = recorded {
            ensure!(
                owner == intent.session,
                "settings operation belongs to another session"
            );
            let receipt = SettingsRecord::<
                SettingsReceipt<crate::storage::configuration::ConfigurationIntent>,
            >::decode(&encoded_receipt)?
            .context("configuration operation has no saved receipt")?;
            ensure!(
                &receipt.request == intent,
                "settings operation payload conflicts with the committed request"
            );
            return Ok(());
        }
        let revision = u64::try_from(transaction.query_row(
            "SELECT revision FROM setting_revision WHERE id=1",
            [],
            |row| row.get::<_, i64>(0),
        )?)?;
        Self::write_configuration(
            &transaction,
            revision,
            SettingTarget {
                scope: intent.scope,
                workspace: &intent.workspace,
                session: &intent.session,
            },
            intent.portable.as_ref(),
            intent
                .provider_setting
                .as_ref()
                .map(|value| (intent.provider.as_str(), value)),
            Some(intent),
            session_layer,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Merge one configuration's explicit fields at `revision` inside an open write transaction.
    fn write_configuration(
        transaction: &rusqlite::Transaction<'_>,
        revision: u64,
        target: SettingTarget<'_>,
        portable: Option<&PortableSettings>,
        provider: Option<(&str, &ProviderPreferences)>,
        intent: Option<&crate::storage::configuration::ConfigurationIntent>,
        session_layer: Option<SessionLayerWriter>,
    ) -> Result<()> {
        let mut next = revision;
        if let Some(patch) = portable {
            if let (SettingScope::Session, Some(write_session)) = (target.scope, session_layer) {
                write_session(transaction, target.session, patch)?;
            } else {
                Self::patch_portable_layer(transaction, target, patch)?;
            }
            next = next.checked_add(1).context("settings revision exhausted")?;
        }
        if let Some((provider, value)) = provider {
            let patch = value.clone();
            let payload = transaction
                .query_row(
                    "SELECT payload FROM preferences.persistent_setting_layer WHERE scope='provider' AND identity=?1",
                    [provider],
                    |row| row.get::<_, String>(0),
                )
                .optional()?;
            let mut preference: ProviderPreferences = payload
                .as_deref()
                .map(serde_json::from_str)
                .transpose()?
                .unwrap_or_default();
            preference.patch(patch, None)?;
            transaction.execute(
                "INSERT INTO preferences.persistent_setting_layer VALUES ('provider',?1,?2)
                 ON CONFLICT(scope,identity) DO UPDATE SET payload=excluded.payload",
                params![provider, serde_json::to_string(&preference)?],
            )?;
            next = next.checked_add(1).context("settings revision exhausted")?;
        }
        if next != revision {
            transaction.execute(
                "UPDATE setting_revision SET revision=?1 WHERE id=1",
                [i64::try_from(next)?],
            )?;
        }
        if let Some(intent) = intent {
            let receipt = SettingsReceipt {
                request: intent,
                mutation: SettingsMutation {
                    revision: next,
                    field: Vec::new(),
                },
            };
            transaction.execute(
                "INSERT INTO setting_operation VALUES (?1,?2,?3)",
                params![intent.id, intent.session, SettingsRecord::encode(&receipt)?],
            )?;
        }
        Ok(())
    }

    fn patch_portable_layer(
        transaction: &rusqlite::Transaction<'_>,
        target: SettingTarget<'_>,
        patch: &PortableSettings,
    ) -> Result<()> {
        let (table, scope, identity) = match target.scope {
            SettingScope::Global => ("preferences.persistent_setting_layer", "global", ""),
            SettingScope::Workspace => (
                "preferences.persistent_setting_layer",
                "workspace",
                target.workspace,
            ),
            SettingScope::Session => ("main.session_setting_layer", "session", target.session),
        };
        let payload = transaction
            .query_row(
                &format!("SELECT payload FROM {table} WHERE scope=?1 AND identity=?2"),
                params![scope, identity],
                |row| row.get::<_, String>(0),
            )
            .optional()?;
        let mut setting = payload
            .map(|payload| SettingsRecord::<PortableSettings>::decode(&payload))
            .transpose()?
            .flatten()
            .unwrap_or_default();
        setting.inherit(patch.clone());
        setting.validate_layer()?;
        transaction.execute(
            &format!(
                "INSERT INTO {table} VALUES (?1,?2,?3)
                      ON CONFLICT(scope,identity) DO UPDATE SET payload=excluded.payload"
            ),
            params![scope, identity, SettingsRecord::encode(&setting)?],
        )?;
        Ok(())
    }

    /// Merge explicit directory grants into global settings without replacing concurrent preferences.
    pub(crate) fn grant_directories(
        &mut self,
        grants: &[crate::permissions::directory::DirectoryGrant],
    ) -> Result<()> {
        use crate::permissions::directory::DirectoryOperation;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let payload = transaction
            .query_row(
                "SELECT payload FROM setting_layer WHERE scope='global' AND identity=''",
                [],
                |row| row.get::<_, String>(0),
            )
            .optional()?;
        let mut settings: PortableSettings = payload
            .map(|payload| SettingsRecord::decode(&payload))
            .transpose()?
            .flatten()
            .unwrap_or_default();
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
        transaction.execute(
            "INSERT INTO setting_layer VALUES ('global','',?1)
           ",
            [SettingsRecord::encode(&settings)?],
        )?;
        transaction.execute(
            "UPDATE setting_revision SET revision=revision+1 WHERE id=1",
            [],
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Recover an accepted mutation before validating a retry against the newer revision.
    pub(crate) fn operation(
        &self,
        session: &str,
        operation: &str,
        request: &SettingsRequest,
    ) -> Result<Option<SettingsMutation>> {
        let saved = self
            .connection
            .query_row(
                "SELECT session_id,payload FROM setting_operation WHERE id=?1",
                [operation],
                |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)),
            )
            .optional()?;
        let Some((owner, payload)) = saved else {
            return Ok(None);
        };
        let Some(receipt) = SettingsRecord::<SettingsReceipt<SettingsRequest>>::decode(&payload)?
        else {
            return Ok(None);
        };
        ensure!(
            owner == session,
            "settings operation belongs to another session"
        );
        ensure!(
            receipt.request == *request,
            "settings operation ID was reused with a different request"
        );
        Ok(Some(receipt.mutation))
    }

    /// Commit desired state and its replay receipt in one SQLite transaction.
    pub(crate) fn update_operation(
        &mut self,
        expected_revision: u64,
        target: SettingTarget<'_>,
        setting: &PortableSettings,
        operation: &str,
        request: &SettingsRequest,
    ) -> Result<SettingsMutation> {
        self.write_layer(
            SettingLayerChange::Replace {
                expected_revision,
                setting,
            },
            target,
            Some((operation, request)),
            &[],
        )
    }

    /// Commit imported definitions, disabled selections, and retry ownership in one revision.
    pub(crate) fn import_operation(
        &mut self,
        expected_revision: u64,
        target: SettingTarget<'_>,
        resource: &[super::ImportedResource],
        operation: &str,
        request: &SettingsRequest,
    ) -> Result<SettingsMutation> {
        let SettingTarget {
            scope,
            workspace,
            session,
        } = target;
        ensure!(
            !matches!(scope, SettingScope::Session),
            "Resource imports require global or workspace scope"
        );
        let mut setting = self.layer_settings(scope, workspace, session)?;
        let mut selected_name = std::collections::BTreeSet::new();
        for resource in resource {
            ensure!(
                selected_name.insert((resource.kind(), resource.name())),
                "Native import selected multiple definitions with the same name"
            );
            match resource {
                super::ImportedResource::Skill { .. } => {
                    setting.skill.entry(resource.id().into()).or_insert(false);
                }
                super::ImportedResource::Mcp { .. } => {
                    setting.mcp.entry(resource.id().into()).or_insert(false);
                }
            }
        }
        self.write_layer(
            SettingLayerChange::Replace {
                expected_revision,
                setting: &setting,
            },
            crate::settings::SettingTarget {
                scope,
                workspace,
                session,
            },
            Some((operation, request)),
            resource,
        )
    }

    fn write_layer(
        &mut self,
        change: SettingLayerChange<'_>,
        target: SettingTarget<'_>,
        receipt: Option<(&str, &SettingsRequest)>,
        imported: &[super::ImportedResource],
    ) -> Result<SettingsMutation> {
        let SettingTarget {
            scope,
            workspace,
            session,
        } = target;
        let (scope, identity) = match scope {
            SettingScope::Global => ("global", ""),
            SettingScope::Workspace => ("workspace", workspace),
            SettingScope::Session => ("session", session),
        };
        let transaction = rusqlite::Transaction::new_unchecked(
            &self.connection,
            rusqlite::TransactionBehavior::Immediate,
        )?;
        if let Some((operation, request)) = receipt
            && let Some(mutation) = self.operation(session, operation, request)?
        {
            return Ok(mutation);
        }
        let revision = u64::try_from(transaction.query_row(
            "SELECT revision FROM setting_revision WHERE id=1",
            [],
            |row| row.get::<_, i64>(0),
        )?)?;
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
        let setting = match change {
            SettingLayerChange::Replace { setting, .. } => setting.clone(),
            SettingLayerChange::Patch(patch) => {
                let mut setting = previous.clone();
                setting.inherit(patch.clone());
                setting
            }
        };
        setting.validate_layer()?;
        let mut field = setting.changed_fields(&previous);
        for resource in imported {
            transaction.execute(
                "INSERT INTO setting_resource VALUES (?1,?2,?3,?4)
                ON CONFLICT(id) DO UPDATE SET payload=excluded.payload",
                params![
                    resource.id(),
                    scope,
                    identity,
                    serde_json::to_string(resource)?
                ],
            )?;
            let definition_field = format!("{}_definition", resource.kind());
            if !field.contains(&definition_field) {
                field.push(definition_field);
            }
        }
        if scope == "session" {
            event_settings::set_settings_overrides(&transaction, identity, &setting)?;
        } else {
            transaction.execute(
                "INSERT INTO setting_layer VALUES (?1,?2,?3)",
                params![scope, identity, SettingsRecord::encode(&setting)?],
            )?;
        }
        let next = revision
            .checked_add(1)
            .context("settings revision exhausted")?;
        transaction.execute(
            "UPDATE setting_revision SET revision=?1 WHERE id=1",
            [i64::try_from(next)?],
        )?;
        let mutation = SettingsMutation {
            revision: next,
            field,
        };
        if let Some((operation, request)) = receipt {
            transaction.execute(
                "INSERT INTO setting_operation VALUES (?1,?2,?3)",
                params![
                    operation,
                    session,
                    SettingsRecord::encode(&SettingsReceipt {
                        request,
                        mutation: mutation.clone()
                    })?
                ],
            )?;
        }
        transaction.commit()?;
        Ok(mutation)
    }

    /// Reset one layer to inheritance rather than converting absent choices to false.
    pub fn reset(
        &mut self,
        expected_revision: u64,
        scope: SettingScope,
        workspace: &str,
        session: &str,
    ) -> Result<u64> {
        self.update(
            expected_revision,
            scope,
            workspace,
            session,
            &PortableSettings::default(),
        )
    }

    /// Save provider-local tuning without translating model identifiers across providers.
    pub fn save_provider(
        &mut self,
        expected_revision: u64,
        provider: &str,
        setting: &ProviderPreferences,
    ) -> Result<u64> {
        let patch = setting.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let revision = u64::try_from(transaction.query_row(
            "SELECT revision FROM setting_revision WHERE id=1",
            [],
            |row| row.get::<_, i64>(0),
        )?)?;
        ensure!(
            revision == expected_revision,
            "settings revision conflict: expected {expected_revision}, current {revision}"
        );
        let payload = transaction
            .query_row(
                "SELECT payload FROM setting_layer WHERE scope='provider' AND identity=?1",
                [provider],
                |row| row.get::<_, String>(0),
            )
            .optional()?;
        let mut preference: ProviderPreferences = payload
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?
            .unwrap_or_default();
        let next = revision
            .checked_add(1)
            .context("settings revision exhausted")?;
        preference.patch(patch, Some(next))?;
        transaction.execute(
            "INSERT INTO setting_layer VALUES ('provider',?1,?2)",
            params![provider, serde_json::to_string(&preference)?],
        )?;
        transaction.execute(
            "UPDATE setting_revision SET revision=?1 WHERE id=1",
            [i64::try_from(next)?],
        )?;
        transaction.commit()?;
        Ok(next)
    }

    fn layer(&self, scope: &str, identity: &str) -> Result<Option<String>> {
        Ok(self
            .connection
            .query_row(
                "SELECT payload FROM preferences.persistent_setting_layer WHERE scope=?1 AND identity=?2",
                params![scope, identity],
                |row| row.get(0),
            )
            .optional()?)
    }

    /// Read one writable layer without copying inherited overrides into its source scope.
    pub fn layer_settings(
        &self,
        scope: SettingScope,
        workspace: &str,
        session: &str,
    ) -> Result<PortableSettings> {
        let (scope, identity) = match scope {
            SettingScope::Global => ("global", ""),
            SettingScope::Workspace => ("workspace", workspace),
            SettingScope::Session => ("session", session),
        };
        self.portable_layer(scope, identity)
    }

    fn portable_layer(&self, scope: &str, identity: &str) -> Result<PortableSettings> {
        if scope == "session" {
            return Ok(
                event_settings::settings_overrides(&self.connection, identity)?.unwrap_or_default(),
            );
        }
        Ok(self
            .layer(scope, identity)?
            .map(|payload| SettingsRecord::decode(&payload))
            .transpose()?
            .flatten()
            .unwrap_or_default())
    }

    /// Read confirmed configuration without treating newly saved preferences as applied.
    pub fn application(&self, session: &str) -> Result<SettingsApplication> {
        event_settings::application(&self.connection, session)
    }

    /// Record an operation phase without clearing the previously confirmed configuration.
    pub fn begin_application(&self, session: &str, operation: &str, revision: u64) -> Result<()> {
        let transaction = rusqlite::Transaction::new_unchecked(
            &self.connection,
            rusqlite::TransactionBehavior::Immediate,
        )?;
        event_settings::begin_application(&transaction, session, operation, revision)?;
        transaction.commit()?;
        Ok(())
    }

    /// Confirm portable application while keeping resume outcome separate from configuration.
    pub fn confirm_application(
        &self,
        session: &str,
        operation: &str,
        revision: u64,
        effective: PortableSettings,
    ) -> Result<()> {
        let transaction = rusqlite::Transaction::new_unchecked(
            &self.connection,
            rusqlite::TransactionBehavior::Immediate,
        )?;
        event_settings::confirm_application(&transaction, session, operation, revision, effective)?;
        transaction.commit()?;
        Ok(())
    }
}
