//! Settings requests for the editor and the shared service.
use crate::settings::{PortableSettings, SettingScope};
use forge_protocol::{HostRequest, RpcRequest};
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

/// List configured servers and their observed availability.
#[derive(Default, Deserialize, Serialize)]
pub struct ListMcp {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub details: Option<String>,
}

impl RpcRequest for ListMcp {
    const METHOD: &'static str = "session.active.provider.mcp.list";
    type Response = Vec<forge_provider_api::catalog::McpDefinition>;
}

/// Carry the editable source and its display path.
#[derive(Deserialize, Serialize)]
pub struct PermissionDocument {
    pub(crate) path: PathBuf,
    pub source: String,
}

/// Remove an explicitly configured check at a known revision.
#[derive(Deserialize, Serialize)]
pub struct DeleteCheck {
    pub check_id: String,
    pub expected_revision: String,
}

impl HostRequest for DeleteCheck {
    fn method(&self) -> &'static str {
        "session.active.check.delete"
    }
}

/// Toggle the workspace preference without changing its check definition.
#[derive(Deserialize, Serialize)]
pub struct SetCheckIgnored {
    pub check_id: String,
    pub expected_revision: String,
    pub ignore: bool,
}

impl HostRequest for SetCheckIgnored {
    fn method(&self) -> &'static str {
        "session.active.check.ignore.set"
    }
}

/// Select the provider for future conversations.
#[derive(Deserialize, Serialize)]
pub struct SetProvider {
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

impl HostRequest for GetSettings {
    fn method(&self) -> &'static str {
        "settings.get"
    }
}

/// Read the layers separately so callers can identify an inherited value.
#[derive(Debug, Deserialize, Serialize)]
pub struct Layers {
    pub global: PortableSettings,
    #[serde(default)]
    pub user: PortableSettings,
    pub workspace: PortableSettings,
    pub session: PortableSettings,
}

/// Describe provider models and the supported configuration controls.
#[derive(Debug, Deserialize, Serialize)]
pub struct ModelCatalog {
    pub models: Vec<forge_provider_api::ProviderModel>,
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
    pub(crate) default: FeatureValue,
    pub saved: FeatureValue,
    pub running: FeatureValue,
}

/// Show native switches and token limits in the same provider list.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq)]
#[serde(untagged)]
pub enum FeatureValue {
    Switch(bool),
    ContextWindow(ContextWindow),
}

/// Choose the native context default or a token count at provider launch.
#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize, PartialEq)]
pub enum ContextWindow {
    #[default]
    Auto,
    #[serde(untagged)]
    Tokens(i64),
}

/// Describe the feature in the editor's picker.
#[derive(Debug, Deserialize, Serialize)]
pub struct Feature {
    pub id: String,
    pub(crate) label: String,
    pub(crate) description: String,
    pub(crate) editable: bool,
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
    pub service_tier: Option<forge_provider_api::ServiceTier>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ask_model: Option<crate::settings::AskModel>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub features: Option<std::collections::BTreeMap<String, bool>>,
}

/// Replace one preference layer or patch the selected provider's defaults.
///
/// The settings handler decodes the accompanying `SettingsTarget` separately.
#[derive(Deserialize)]
pub struct UpdateSettings {
    pub(crate) expected_revision: u64,
    #[serde(default = "global")]
    pub scope: SettingScope,
    pub operation_id: Option<String>,
    #[serde(flatten)]
    pub(crate) change: Change,
}

/// Keep the portable layer separate from provider-specific patches.
#[derive(Deserialize)]
#[serde(try_from = "ChangeFields")]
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

/// Select a catalog entry by canonical identity or by an unambiguous name.
///
/// The settings handler decodes the accompanying `SettingsTarget` separately.
#[derive(Deserialize)]
pub struct ResourceSelection {
    #[serde(default = "global")]
    pub(crate) scope: SettingScope,
    pub(crate) name: String,
    pub(crate) resource_id: Option<String>,
    pub(crate) enabled: bool,
    pub(crate) expected_revision: Option<u64>,
    pub(crate) operation_id: Option<String>,
}

/// Observe the persisted revision or the live owner's command outcome.
#[derive(Debug, Deserialize, Serialize)]
pub struct SettingsReceipt {
    pub state: SettingsState,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) id: Option<String>,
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

fn global() -> SettingScope {
    SettingScope::Global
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
