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
    pub(crate) operation_id: Option<String>,
    /// Choose the policy transition the owner applies at execution.
    pub(crate) change: PermissionChange,
}

impl SetPermission {
    /// Identify this change so that a transport retry cannot toggle a policy twice.
    pub fn new(id: impl Into<String>, change: PermissionChange) -> Self {
        Self {
            operation_id: Some(id.into()),
            change,
        }
    }
}

impl RpcRequest for SetPermission {
    const METHOD: &'static str = "session.active.permission.set";
    type Response = ConfigurationReceipt;
}

/// Identify the original operation in the configuration receipt.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ConfigurationAction {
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
    pub(crate) id: String,
    pub(crate) action: ConfigurationAction,
    pub state: ConfigurationState,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) sequence: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) outcome: Option<CommandOutcome>,
    // A settings receipt includes ask_model even when null. A policy receipt omits it.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) ask_model: Option<Option<crate::settings::AskModel>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error_code: Option<String>,
}
