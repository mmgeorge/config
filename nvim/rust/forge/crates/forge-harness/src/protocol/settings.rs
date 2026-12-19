//! Settings requests for the editor and the shared service.
use crate::session::InputTimeout;
use crate::settings::{ImportKind, PortableSettings, SettingScope};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

/// List providers before opening any workspace services.
#[derive(Serialize)]
pub struct ListProviders {}

impl RpcRequest for ListProviders {
    const METHOD: &'static str = "provider.registry.list";
    type Response = ProviderRegistry;
}

/// Read the default and all registered choices in display order.
#[derive(Deserialize)]
pub struct ProviderRegistry {
    pub default_provider: forge_provider_api::ProviderId,
    pub providers: Vec<ProviderChoice>,
}

/// Read the identities and labels offered for interactive selection.
#[derive(Deserialize)]
pub struct ProviderChoice {
    pub id: forge_provider_api::ProviderId,
    pub label: String,
    pub selectable: bool,
}

/// Read the skill catalog from the current provider.
#[derive(Serialize)]
pub struct ListSkills {}

impl RpcRequest for ListSkills {
    const METHOD: &'static str = "session.active.provider.skill.list";
    type Response = Vec<crate::provider::SkillDefinition>;
}

/// List configured servers and their observed availability.
#[derive(Default, Deserialize, Serialize)]
pub struct ListMcp {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub details: Option<String>,
}

impl RpcRequest for ListMcp {
    const METHOD: &'static str = "session.active.provider.mcp.list";
    type Response = Vec<crate::provider::McpDefinition>;
}

/// Read the task attached to the active conversation, if any.
#[derive(Serialize)]
pub struct GetTask {}

impl RpcRequest for GetTask {
    const METHOD: &'static str = "session.active.task.get";
    type Response = Option<crate::task::Task>;
}

/// Open the workspace permissions editor.
#[derive(Serialize)]
pub struct OpenPermissions {}

impl RpcRequest for OpenPermissions {
    const METHOD: &'static str = "permissions.document.open";
    type Response = PermissionDocument;
}

/// Carry the editable source and its display path.
#[derive(Deserialize, Serialize)]
pub struct PermissionDocument {
    pub path: PathBuf,
    pub source: String,
}

/// Remove an explicitly configured check at a known revision.
#[derive(Deserialize, Serialize)]
pub struct DeleteCheck {
    pub check_id: String,
    pub expected_revision: String,
}

impl RpcRequest for DeleteCheck {
    const METHOD: &'static str = "session.active.check.delete";
    type Response = CheckCatalog;
}

/// Toggle the workspace preference without changing its check definition.
#[derive(Deserialize, Serialize)]
pub struct SetCheckIgnored {
    pub check_id: String,
    pub expected_revision: String,
    pub ignore: bool,
}

impl RpcRequest for SetCheckIgnored {
    const METHOD: &'static str = "session.active.check.ignore.set";
    type Response = CheckCatalog;
}

/// Read the saved definitions and resulting execution configuration after an edit.
#[derive(Deserialize)]
pub struct CheckCatalog {
    pub revision: String,
    pub definitions: Vec<CheckPreference>,
    pub snapshot: forge_checks::config::ConfigSnapshot,
}

/// Identify checks excluded from execution by the user.
#[derive(Deserialize)]
pub struct CheckPreference {
    pub ignore: bool,
}

/// Read the default provider before or after initializing the workspace.
#[derive(Default, Deserialize, Serialize)]
pub struct GetProvider {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data_root: Option<PathBuf>,
}

impl RpcRequest for GetProvider {
    const METHOD: &'static str = "settings.provider.get";
    type Response = ProviderPreference;
}

/// Select the provider for future conversations.
#[derive(Deserialize, Serialize)]
pub struct SetProvider {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data_root: Option<PathBuf>,
    pub provider: String,
}

impl RpcRequest for SetProvider {
    const METHOD: &'static str = "settings.provider.set";
    type Response = ProviderPreference;
}

/// Identify a saved provider preference, including an unset preference.
#[derive(Debug, Deserialize, PartialEq, Serialize)]
pub struct ProviderPreference {
    pub provider: Option<String>,
}

/// Select a workspace and provider when the session does not supply them.
#[derive(Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct SettingsTarget {
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "optional")]
    pub workspace: Option<PathBuf>,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "optional")]
    pub provider: Option<String>,
}

/// Read the effective settings and optionally request native discovery.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
pub struct GetSettings {
    #[serde(flatten)]
    pub target: SettingsTarget,
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional"
    )]
    pub include_models: bool,
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional"
    )]
    pub include_skills: bool,
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional"
    )]
    pub include_mcp: bool,
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional"
    )]
    pub provider_features_only: bool,
}

impl RpcRequest for GetSettings {
    const METHOD: &'static str = "settings.get";
    type Response = SettingsReply;
}

/// Distinguish the feature picker from a full layered settings report.
#[derive(Debug, Deserialize)]
#[serde(untagged)]
pub enum SettingsReply {
    Features(FeatureReport),
    Settings(Box<SettingsView>),
}

impl SettingsReply {
    /// Require the complete settings result for a normal catalog request.
    pub fn settings(self) -> crate::error::Result<SettingsView> {
        match self {
            Self::Settings(view) => Ok(*view),
            Self::Features(_) => crate::error::bail!("expected a layered settings report"),
        }
    }
}

/// Read the layers separately so callers can identify an inherited value.
#[derive(Debug, Deserialize, Serialize)]
pub struct Layers {
    pub global: PortableSettings,
    pub workspace: PortableSettings,
    pub session: PortableSettings,
}

/// Project the settings the editor can inspect without exposing native launch credentials.
#[derive(Debug, Deserialize)]
pub struct SettingsView {
    pub revision: u64,
    pub desired: PortableSettings,
    pub provider: Option<ProviderSelection>,
    pub layers: Layers,
    pub catalog: Catalog,
    pub model_catalog: Option<ModelCatalog>,
}

/// Read saved choices, ignoring native fields specific to a provider.
#[derive(Debug, Deserialize)]
pub struct ProviderSelection {
    pub model: Option<String>,
    pub effort: Option<String>,
}

/// Read canonical resource identities from the catalog.
#[derive(Debug, Deserialize)]
pub struct Catalog {
    pub mcp: Vec<Resource>,
    pub skill: Vec<Resource>,
}

/// Identify a resource without copying its launch configuration.
#[derive(Debug, Deserialize)]
pub struct Resource {
    pub id: String,
    pub name: String,
}

/// Describe provider models and the supported configuration controls.
#[derive(Debug, Deserialize, Serialize)]
pub struct ModelCatalog {
    pub models: Vec<crate::provider::ProviderModel>,
    pub capability: forge_provider_api::ProviderCapability,
    /// Identify the workspace's effective starting selection separately from global defaults.
    pub initial_model: crate::settings::InitialModel,
}

/// Report both saved and running feature choices.
#[derive(Debug, Deserialize, Serialize)]
pub struct FeatureReport {
    pub revision: u64,
    pub provider_features: Vec<ProviderFeature>,
}

/// Identify the provider and startup state for one feature.
#[derive(Debug, Deserialize, Serialize)]
pub struct ProviderFeature {
    pub provider: String,
    pub section: String,
    pub feature: Feature,
    pub saved: bool,
    pub running: bool,
}

/// Describe the feature in the editor's picker.
#[derive(Debug, Deserialize, Serialize)]
pub struct Feature {
    pub id: String,
    pub label: String,
    pub description: String,
    pub editable: bool,
}

/// Provider-local defaults accepted without opening or mutating a conversation.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProviderDefaults {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub context_window: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub service_tier: Option<crate::provider::ServiceTier>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ask_model: Option<crate::settings::AskModel>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub features: Option<std::collections::BTreeMap<String, bool>>,
}

/// Replace one preference layer or patch the selected provider's defaults.
#[derive(Deserialize, Serialize)]
pub struct UpdateSettings {
    #[serde(flatten)]
    pub target: SettingsTarget,
    pub expected_revision: u64,
    #[serde(default = "global")]
    pub scope: SettingScope,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    #[serde(flatten)]
    pub change: Change,
}

impl UpdateSettings {
    /// Patch global defaults for a single provider.
    pub fn provider(provider: &str, expected_revision: u64, defaults: ProviderDefaults) -> Self {
        Self {
            target: SettingsTarget {
                provider: Some(provider.into()),
                workspace: None,
            },
            expected_revision,
            scope: SettingScope::Global,
            operation_id: None,
            change: Change::ProviderSettings(defaults),
        }
    }

    /// Save all portable settings in the selected layer.
    pub fn portable(
        scope: SettingScope,
        expected_revision: u64,
        desired: PortableSettings,
    ) -> Self {
        Self {
            target: SettingsTarget::default(),
            expected_revision,
            scope,
            operation_id: None,
            change: Change::Desired(desired),
        }
    }
}

impl RpcRequest for UpdateSettings {
    const METHOD: &'static str = "settings.update";
    type Response = SettingsReceipt;
}

/// Keep the portable layer separate from provider-specific patches.
#[derive(Deserialize, Serialize)]
#[serde(rename_all = "snake_case", try_from = "ChangeFields")]
pub enum Change {
    Desired(PortableSettings),
    ProviderSettings(ProviderDefaults),
}

#[derive(Deserialize)]
struct ChangeFields {
    #[serde(default, deserialize_with = "present")]
    desired: Option<PortableSettings>,
    #[serde(default, deserialize_with = "present")]
    provider_settings: Option<ProviderDefaults>,
}

impl TryFrom<ChangeFields> for Change {
    type Error = &'static str;

    fn try_from(fields: ChangeFields) -> Result<Self, Self::Error> {
        match (fields.desired, fields.provider_settings) {
            (Some(settings), None) => Ok(Self::Desired(settings)),
            (None, Some(defaults)) => Ok(Self::ProviderSettings(defaults)),
            (Some(_), Some(_)) => Err("provider and portable defaults require separate updates"),
            (None, None) => Err("settings update requires desired or provider_settings"),
        }
    }
}

/// Inspect a native settings file without importing it.
#[derive(Clone, Deserialize, Serialize)]
pub struct PreviewImport {
    #[serde(flatten)]
    pub target: SettingsTarget,
    pub kind: ImportKind,
    pub source: PathBuf,
    #[serde(default = "workspace")]
    pub scope: SettingScope,
}

impl PreviewImport {
    /// Preview the MCP servers in a workspace configuration file.
    pub fn mcp(source: impl Into<PathBuf>) -> Self {
        Self {
            target: SettingsTarget::default(),
            kind: ImportKind::Mcp,
            source: source.into(),
            scope: SettingScope::Workspace,
        }
    }
}

impl RpcRequest for PreviewImport {
    const METHOD: &'static str = "settings.import.preview";
    type Response = ImportPreview;
}

/// Identify a reviewed resource set without carrying credential-bearing source values.
#[derive(Debug, Deserialize)]
pub struct ImportPreview {
    pub fingerprint: String,
    pub revision: u64,
    pub candidate: Vec<Candidate>,
}

/// Identify a native resource and any reason it cannot be imported.
#[derive(Debug, Deserialize)]
pub struct Candidate {
    pub id: String,
    pub name: String,
    pub blocked: Option<String>,
}

/// Apply exactly the selection from a reviewed version of a native file.
#[derive(Clone, Deserialize, Serialize)]
pub struct ApplyImport {
    #[serde(flatten)]
    pub preview: PreviewImport,
    pub fingerprint: String,
    pub selected: Vec<String>,
    pub expected_revision: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
}

impl RpcRequest for ApplyImport {
    const METHOD: &'static str = "settings.import.apply";
    type Response = SettingsReceipt;
}

/// Select a catalog entry by canonical identity or by an unambiguous name.
#[derive(Deserialize, Serialize)]
pub struct ResourceSelection {
    #[serde(flatten)]
    pub target: SettingsTarget,
    #[serde(default = "global")]
    pub scope: SettingScope,
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub resource_id: Option<String>,
    pub enabled: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expected_revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
}

impl ResourceSelection {
    /// Choose the resource in a saved settings layer.
    pub fn new(
        scope: SettingScope,
        name: &str,
        resource_id: Option<String>,
        enabled: bool,
    ) -> Self {
        Self {
            target: SettingsTarget::default(),
            scope,
            name: name.into(),
            resource_id,
            enabled,
            expected_revision: None,
            operation_id: None,
        }
    }
}

/// Enable or disable an imported MCP server.
#[derive(Deserialize, Serialize)]
pub struct SetMcpEnabled(pub ResourceSelection);

impl RpcRequest for SetMcpEnabled {
    const METHOD: &'static str = "settings.mcp.set_enabled";
    type Response = SettingsReceipt;
}

/// Enable or disable a skill in the selected layer.
#[derive(Deserialize, Serialize)]
pub struct SetSkillEnabled(pub ResourceSelection);

impl RpcRequest for SetSkillEnabled {
    const METHOD: &'static str = "settings.skill.set_enabled";
    type Response = SettingsReceipt;
}

/// Observe the persisted revision or the live owner's command outcome.
#[derive(Debug, Deserialize, Serialize)]
pub struct SettingsReceipt {
    pub state: SettingsState,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,
}

/// Distinguish a saved change from a completed or failed live application.
#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SettingsState {
    Saved,
    Completed,
    Failed,
    OutcomeUnknown,
}

/// Update one or both input deadlines.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ConfigureTimeouts {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub approval_timeout: Option<InputTimeout>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tool_timeout: Option<InputTimeout>,
}

impl RpcRequest for ConfigureTimeouts {
    const METHOD: &'static str = "session.active.input.timeout.configure";
    type Response = Timeouts;
}

/// Read the effective deadlines after an update.
#[derive(Debug, Deserialize, Serialize)]
pub struct Timeouts {
    pub approval_timeout: InputTimeout,
    pub tool_timeout: InputTimeout,
}

fn global() -> SettingScope {
    SettingScope::Global
}
fn workspace() -> SettingScope {
    SettingScope::Workspace
}

fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    deserializer: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(deserializer).map(Some)
}

fn optional<'de, D: serde::Deserializer<'de>, T: Default + Deserialize<'de>>(
    deserializer: D,
) -> Result<T, D::Error> {
    Ok(T::deserialize(deserializer).unwrap_or_default())
}
