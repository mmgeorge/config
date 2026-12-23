//! Retain the submitted choices before defaults are applied to a settings mutation.

use super::{ImportKind, SettingScope, store::present};
use crate::protocol::RuntimeMethod;
use crate::session;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// The method and params tags are part of the saved operation identity.
#[derive(Deserialize, PartialEq, Serialize)]
#[serde(tag = "method", content = "params")]
pub(crate) enum SettingsRequest {
    #[serde(rename = "settings.update")]
    Update(Box<LayerUpdate>),
    #[serde(rename = "settings.import.apply")]
    Import(ImportSelection),
    #[serde(rename = "settings.skill.set_enabled")]
    Skill(ResourceSelection),
    #[serde(rename = "settings.mcp.set_enabled")]
    Mcp(ResourceSelection),
}

impl SettingsRequest {
    /// Capture only accepted mutations. Preview and provider defaults have no replay receipt.
    pub(crate) fn capture(
        method: RuntimeMethod,
        request: &forge_protocol::message::Request,
    ) -> crate::error::Result<Self> {
        Ok(match method {
            RuntimeMethod::SettingsUpdate => Self::Update(request.decode_params()?),
            RuntimeMethod::SettingsImportApply => Self::Import(request.decode_params()?),
            RuntimeMethod::SettingsSkillSetEnabled => Self::Skill(request.decode_params()?),
            RuntimeMethod::SettingsMcpSetEnabled => Self::Mcp(request.decode_params()?),
            _ => crate::error::bail!("settings method has no operation receipt"),
        })
    }
}

/// Save the submitted path spelling and scope, including an omitted default scope.
#[derive(Deserialize, PartialEq, Serialize)]
struct Target {
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    workspace: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    provider: Option<Option<String>>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    operation_id: Option<Option<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<SettingScope>,
}

#[derive(Deserialize, PartialEq, Serialize)]
pub(crate) struct LayerUpdate {
    #[serde(flatten)]
    target: Target,
    expected_revision: u64,
    desired: SubmittedLayer,
}

#[derive(Deserialize, PartialEq, Serialize)]
pub(crate) struct ImportSelection {
    #[serde(flatten)]
    target: Target,
    expected_revision: u64,
    kind: ImportKind,
    source: String,
    fingerprint: String,
    selected: Vec<String>,
}

#[derive(Deserialize, PartialEq, Serialize)]
pub(crate) struct ResourceSelection {
    #[serde(flatten)]
    target: Target,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    expected_revision: Option<Option<u64>>,
    name: String,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    resource_id: Option<Option<String>>,
    enabled: bool,
}

// PortableSettings folds a missing value and an explicit clear together. A retry must
// distinguish them and must also preserve omitted resource maps and access defaults.
macro_rules! submitted_layer {
    ($($field:ident: $kind:ty),* $(,)?) => {
        #[derive(Deserialize, PartialEq, Serialize)]
        #[serde(deny_unknown_fields)]
        struct SubmittedLayer {
            #[serde(default, skip_serializing, rename = "auto_compaction")]
            _auto_compaction: serde::de::IgnoredAny,
            #[serde(default, skip_serializing, rename = "plan_compact")]
            _plan_compact: serde::de::IgnoredAny,
            $(
                #[serde(default, deserialize_with = "present", skip_serializing_if = "Option::is_none")]
                $field: Option<Option<$kind>>,
            )*
        }
    };
}

submitted_layer! {
    branch_prefix: String,
    tree_sitter_diff: bool,
    diff_delimiters: bool,
    diff_extractions: bool,
    hide_rename_references: bool,
    logging: forge_trace::LogLevel,
    approval_mode: session::ApprovalMode,
    access: SubmittedAccess,
    write_access: super::WriteRestriction,
    sandbox_override: bool,
    clear_sandbox_override: bool,
    shell: session::CheckShell,
    check_timing: crate::session::checks::CheckTiming,
    automatic_checks: bool,
    check_editing: bool,
    tui_test: bool,
    approval_timeout: session::InputTimeout,
    tool_timeout: session::InputTimeout,
    subagent_tools: bool,
    lsp_tools: bool,
    session_tools: bool,
    status_thoughts: bool,
    show_token_usage: bool,
    show_context_growth: bool,
    show_transcript_guides: bool,
    show_exchange_timestamps: bool,
    show_sticky_prompt: bool,
    auto_scroll_timeline: bool,
    skill: BTreeMap<String, bool>,
    mcp: BTreeMap<String, bool>,
    provider_settings: BTreeMap<String, super::ProviderPreferences>,
}

#[derive(Deserialize, PartialEq, Serialize)]
struct SubmittedAccess {
    sandbox: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    read_access: Option<session::DirectoryScope>,
    #[serde(skip_serializing_if = "Option::is_none")]
    write_access: Option<session::WriteScope>,
    #[serde(skip_serializing_if = "Option::is_none")]
    readable_directory: Option<Vec<String>>,
    writable_directory: Vec<String>,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    isolation_mode: Option<Option<String>>,
}
