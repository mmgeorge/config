//! Validate local configuration intent before durable owner admission.

use serde::{Deserialize, Serialize};

pub(crate) use crate::error::ConfigurationError;
use crate::session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope};

/// Change session policy through the same FIFO as input and exchange controls.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "change", content = "selection", rename_all = "snake_case")]
pub(crate) enum ConfigurationChange {
    /// Commit validated model, resource, and host settings under owner-selected transition policy.
    Settings(Box<super::SessionConfigurationPatch>),
    /// Apply a permission change under the owner's selected transition policy.
    Permission(PermissionChange),
}

/// Set a host permission without conflating it with an answer to a pending approval.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "permission", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum PermissionChange {
    /// Authorize or forbid editing project check definitions in this session.
    SetCheckEditing { enabled: bool },
    /// Reverse the session's permission to invoke tui-test.
    ToggleTuiTest,
    /// Change root invocation access/approval policy, collecting affected work before replacement.
    ExecutionPolicy { change: ExecutionPolicyChange },
}

/// Capture an execution policy change for the session owner.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(
    rename = "PermissionChange",
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields
)]
pub enum ExecutionPolicyChange {
    /// Toggle workspace and full reads without changing writes or approval.
    ToggleReadScope,
    /// Toggle writes between off and workspace without remembering full scope.
    ToggleWriteEnabled,
    /// Enable workspace writes without reducing an existing write scope or changing approvals.
    EnableWorkspaceWrites,
    /// Toggle enabled writes between workspace and full, enabling full from off.
    ToggleWriteScope,
    /// Change only the tool approval selection.
    SetApproval { mode: ApprovalMode },
    #[serde(rename = "enable_yolo")]
    /// Toggle full unsandboxed Allow to full-access Ask with supported sandboxing.
    ToggleYolo,
}

impl ExecutionPolicyChange {
    /// Apply this intent to candidate state before validation and persistence.
    pub fn apply(
        self,
        access: &mut AccessPolicy,
        approval_mode: &mut ApprovalMode,
        sandbox_supported: bool,
    ) {
        match self {
            Self::ToggleReadScope => {
                access.read_access = match access.read_access {
                    DirectoryScope::Workspace => DirectoryScope::Full,
                    DirectoryScope::Full => DirectoryScope::Workspace,
                }
            }
            Self::ToggleWriteEnabled => {
                access.write_access = match access.write_access {
                    WriteScope::Off => WriteScope::Workspace,
                    WriteScope::Workspace | WriteScope::Full => WriteScope::Off,
                }
            }
            Self::EnableWorkspaceWrites => {
                if access.write_access == WriteScope::Off {
                    access.write_access = WriteScope::Workspace;
                }
            }
            Self::ToggleWriteScope => {
                access.write_access = match access.write_access {
                    WriteScope::Off | WriteScope::Workspace => WriteScope::Full,
                    WriteScope::Full => WriteScope::Workspace,
                }
            }
            Self::SetApproval { mode } => *approval_mode = mode,
            Self::ToggleYolo => {
                let was_yolo = access.read_access == DirectoryScope::Full
                    && access.write_access == WriteScope::Full
                    && *approval_mode == ApprovalMode::Allow
                    && !access.sandbox;
                access.sandbox = was_yolo && sandbox_supported;
                access.read_access = DirectoryScope::Full;
                access.write_access = WriteScope::Full;
                *approval_mode = if was_yolo {
                    ApprovalMode::Ask
                } else {
                    ApprovalMode::Allow
                };
            }
        }
    }
}

/// Report the committed local policy without returning a provider or transport payload.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "configuration", rename_all = "snake_case")]
pub(crate) enum ConfigurationOutcome {
    /// Session settings committed and any required replacement was retained by the owner.
    Settings {
        disposition: InvocationDisposition,
        /// An explicitly committed override for future review questions; omission preserves it.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        ask_model: Option<crate::settings::AskModel>,
    },
    /// Effective session permission after applying the explicit selection.
    CheckEditing {
        enabled: bool,
        #[serde(default, skip_serializing_if = "std::ops::Not::not")]
        resume_failed: bool,
    },
    /// Effective tui-test permission after toggling.
    TuiTest { enabled: bool },
    /// Root execution policy committed and any required replacement was retained by the owner.
    ExecutionPolicy { disposition: InvocationDisposition },
}

/// Report the configuration milestone independently of subsequent native invocation progress.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "disposition", rename_all = "snake_case")]
pub(crate) enum InvocationDisposition {
    /// Policy committed, with separate evidence if the interrupted turn could not resume.
    Committed {
        #[serde(default, skip_serializing_if = "std::ops::Not::not")]
        resume_failed: bool,
    },
}

impl InvocationDisposition {
    pub(crate) const COMMITTED: Self = Self::Committed {
        resume_failed: false,
    };
    pub(crate) const RESUME_FAILED: Self = Self::Committed {
        resume_failed: true,
    };
}

impl ConfigurationError {
    /// Preserve the reason for a rejected catalog lookup or unchanged settings change.
    pub(in crate::session) fn provider(
        operation: forge_provider_api::ProviderOperation,
        error: &forge_provider_api::ProviderError,
    ) -> Self {
        Self::provider_rejected(
            crate::session::provider::lifecycle_error::diagnostic(operation, error).kind(),
            error.message().map(str::to_owned),
        )
    }
}
