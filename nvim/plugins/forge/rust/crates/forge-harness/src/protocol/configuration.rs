//! Session settings and policy changes share one owner and completion contract.
use crate::session::command::CommandOutcome;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

pub use crate::session::command::ConfigureSession;
pub use crate::session::command::ExecutionPolicyChange as PermissionChange;

/// Set a session override or restore inheritance when the value is omitted.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct SandboxOverride {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) value: Option<bool>,
}

/// Set the active session's execution policy without selecting how a running turn restarts.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SetPermission {
    /// Identify retries of this policy change.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    action: Option<PermissionAction>,
    /// Choose the policy transition the owner applies at execution.
    pub change: PermissionChange,
}

impl SetPermission {
    /// Identify this change so that a transport retry cannot toggle a policy twice.
    pub fn new(id: impl Into<String>, change: PermissionChange) -> Self {
        Self {
            operation_id: Some(id.into()),
            action: None,
            change,
        }
    }
}

impl RpcRequest for SetPermission {
    const METHOD: &'static str = "session.active.permission.set";
    type Response = ConfigurationReceipt;
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
enum PermissionAction {
    Permission,
}

/// Apply a permission change through the general command route.
#[derive(Clone, Debug, Serialize)]
#[serde(transparent)]
pub struct PermissionCommand(SetPermission);

impl PermissionCommand {
    /// Submit a change with an owner-generated identity.
    pub fn new(change: PermissionChange) -> Self {
        Self(SetPermission {
            operation_id: None,
            action: Some(PermissionAction::Permission),
            change,
        })
    }

    /// Retain the caller's identity across retries of the general command.
    pub fn identified(id: impl Into<String>, change: PermissionChange) -> Self {
        Self(SetPermission {
            operation_id: Some(id.into()),
            action: Some(PermissionAction::Permission),
            change,
        })
    }
}

impl RpcRequest for PermissionCommand {
    const METHOD: &'static str = "session.active.command.apply";
    type Response = ConfigurationReceipt;
}

/// Identify the original operation in the configuration receipt.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ConfigurationAction {
    Configure,
    Permission,
}

/// Distinguish a known failure from an unconfirmed owner response.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ConfigurationState {
    Completed,
    Failed,
    OutcomeUnknown,
}

/// Report completion and any resume failure independently of the committed settings.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ConfigurationReceipt {
    pub id: String,
    pub action: ConfigurationAction,
    pub state: ConfigurationState,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sequence: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) outcome: Option<CommandOutcome>,
    // A settings receipt includes ask_model even when null. A policy receipt omits it.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ask_model: Option<Option<crate::settings::AskModel>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error_code: Option<String>,
}
