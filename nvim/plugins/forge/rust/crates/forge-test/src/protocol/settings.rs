//! Session configuration, layered settings, resources, and check preferences.
use forge_checks::config::ConfigSnapshot;
use forge_harness::protocol::configuration::ConfigurationReceipt;
use forge_harness::protocol::settings::{
    Layers, ModelCatalog, PermissionDocument, ProviderDefaults, SettingsReceipt, SettingsTarget,
};
use forge_harness::session::{AccessPolicy, ApprovalMode};
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_protocol::RpcRequest;
use forge_provider_api::catalog::SkillDefinition;
use serde::{Deserialize, Serialize};

/// Change the selected settings for one session.
#[derive(Clone, Default, Serialize)]
pub struct ConfigureSession {
    #[serde(skip_serializing_if = "Option::is_none")]
    sandbox_override: Option<SandboxOverride>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    access: Option<AccessPolicy>,
    #[serde(skip_serializing_if = "Option::is_none")]
    approval_mode: Option<ApprovalMode>,
    #[serde(skip_serializing_if = "Option::is_none")]
    show_transcript_guides: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    show_exchange_timestamps: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    show_sticky_prompt: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    auto_scroll_timeline: Option<bool>,
    session_policy: bool,
}

impl ConfigureSession {
    /// Set sandboxing for this session or restore the configured default.
    pub fn sandbox_override(mut self, value: Option<bool>) -> Self {
        self.sandbox_override = Some(SandboxOverride { value });
        self
    }

    /// Select a model by its provider catalog identity.
    pub fn model(mut self, model: &str) -> Self {
        self.model = Some(model.into());
        self
    }

    /// Select a reasoning level by its provider catalog identity.
    pub fn effort(mut self, effort: &str) -> Self {
        self.effort = Some(effort.into());
        self
    }

    /// Replace the requested filesystem access policy.
    pub fn access(mut self, access: AccessPolicy) -> Self {
        self.access = Some(access);
        self
    }

    /// Choose how to handle actions that have no matching permission rule.
    pub fn approval_mode(mut self, mode: ApprovalMode) -> Self {
        self.approval_mode = Some(mode);
        self
    }

    /// Control guide visibility in the transcript.
    pub fn show_transcript_guides(mut self, enabled: bool) -> Self {
        self.show_transcript_guides = Some(enabled);
        self
    }

    /// Control exchange timestamp visibility.
    pub fn show_exchange_timestamps(mut self, enabled: bool) -> Self {
        self.show_exchange_timestamps = Some(enabled);
        self
    }

    /// Control whether the opening prompt stays visible while scrolling.
    pub fn show_sticky_prompt(mut self, enabled: bool) -> Self {
        self.show_sticky_prompt = Some(enabled);
        self
    }

    /// Set whether live transcript windows follow updates at the bottom.
    pub fn auto_scroll_timeline(mut self, enabled: bool) -> Self {
        self.auto_scroll_timeline = Some(enabled);
        self
    }

    /// Apply the update to the active session's policy.
    pub fn session_policy(mut self) -> Self {
        self.session_policy = true;
        self
    }
}

impl RpcRequest for ConfigureSession {
    const METHOD: &'static str = "session.active.configure";
    type Response = ConfigurationReceipt;
}

#[derive(Clone, Serialize)]
struct SandboxOverride {
    #[serde(skip_serializing_if = "Option::is_none")]
    value: Option<bool>,
}

/// Replace one preference layer or patch the selected provider's defaults.
#[derive(Serialize)]
pub struct UpdateSettings {
    #[serde(flatten)]
    target: SettingsTarget,
    expected_revision: u64,
    pub scope: SettingScope,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    #[serde(flatten)]
    change: Change,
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
            change: Change::Desired(Box::new(desired)),
        }
    }
}

impl RpcRequest for UpdateSettings {
    const METHOD: &'static str = "settings.update";
    type Response = SettingsReceipt;
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Change {
    Desired(Box<PortableSettings>),
    ProviderSettings(ProviderDefaults),
}

/// Layered settings in the reply to `GetSettings`.
#[derive(Debug, Deserialize)]
pub struct SettingsView {
    pub revision: u64,
    pub desired: PortableSettings,
    pub layers: Layers,
    /// Defaults through each scope, excluding session overrides.
    pub resolved: Layers,
    pub model_catalog: Option<ModelCatalog>,
}

/// Enable or disable an MCP server.
#[derive(Serialize)]
pub struct SetMcpEnabled(pub ResourceSelection);

impl RpcRequest for SetMcpEnabled {
    const METHOD: &'static str = "settings.mcp.set_enabled";
    type Response = SettingsReceipt;
}

/// Catalog entry and its desired state in one settings layer.
#[derive(Serialize)]
pub struct ResourceSelection {
    scope: SettingScope,
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    resource_id: Option<String>,
    enabled: bool,
}

impl ResourceSelection {
    /// Select the resource by canonical identity, or by an unambiguous name.
    pub fn new(
        scope: SettingScope,
        name: &str,
        resource_id: Option<String>,
        enabled: bool,
    ) -> Self {
        Self {
            scope,
            name: name.into(),
            resource_id,
            enabled,
        }
    }
}

/// List the active provider's skills.
#[derive(Serialize)]
pub struct ListSkills {}

impl RpcRequest for ListSkills {
    const METHOD: &'static str = "session.active.provider.skill.list";
    type Response = Vec<SkillDefinition>;
}

/// Open the workspace permissions document.
#[derive(Serialize)]
pub struct OpenPermissions {}

impl RpcRequest for OpenPermissions {
    const METHOD: &'static str = "permissions.document.open";
    type Response = PermissionDocument;
}

/// Check definitions and execution configuration in the reply to a check edit.
#[derive(Deserialize)]
pub struct CheckCatalog {
    pub revision: String,
    pub definitions: Vec<CheckPreference>,
    pub snapshot: ConfigSnapshot,
}

/// Whether the user excluded a check from execution.
#[derive(Deserialize)]
pub struct CheckPreference {
    pub ignore: bool,
}
