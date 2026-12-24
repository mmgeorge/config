//! Validate local configuration intent before durable owner admission.

use serde::{Deserialize, Serialize};

use crate::session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope};

/// Change session policy through the same FIFO as input and exchange controls.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "change", content = "selection", rename_all = "snake_case")]
pub(crate) enum ConfigurationChange {
    /// Commit validated model, resource, and host settings under owner-selected transition policy.
    Settings(Box<super::SessionConfigurationPatch>),
    /// Apply a permission change under the owner's selected transition policy.
    Permission(PermissionChange),
    /// Commit automatic-check admission policy without changing recorded check outcomes.
    CheckPreferences(CheckPreferencesUpdate),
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
#[serde(rename = "PermissionChange", tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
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

/// Retain a nonempty patch to the inherited automatic-check admission policy.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(try_from = "CheckPreferenceFields")]
pub(crate) struct CheckPreferencesUpdate {
    #[serde(skip_serializing_if = "Option::is_none")]
    check_timing: Option<crate::session::checks::CheckTiming>,
    #[serde(skip_serializing_if = "Option::is_none")]
    automatic_checks: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    overrides: Option<ScopedCheckOverrides>,
}

impl CheckPreferencesUpdate {
    /// Capture check overrides for the selected task or current ad hoc conversation.
    pub(crate) fn capture_overrides(
        current: Option<&crate::session::tasks::Task>,
        configuration: String,
        values: crate::session::checks::CheckOverrides,
    ) -> Result<Self, super::CommandDecodeError> {
        Self::try_from(CheckPreferenceFields {
            check_timing: None,
            automatic_checks: None,
            overrides: Some(ScopedCheckOverrides::try_from(StoredCheckOverrides {
                scope: match current.filter(|task| !task.status().terminal()) {
                    Some(task) => CheckPreferenceScope::Task(super::TaskSelection::capture(task)),
                    None => CheckPreferenceScope::Session,
                },
                configuration,
                values,
            })?),
        })
    }

    /// Get captured per-check overrides without retargeting their scope.
    pub(crate) fn overrides(&self) -> Option<&ScopedCheckOverrides> {
        self.overrides.as_ref()
    }
    /// Get the selected boundary for future automatic checks.
    pub(crate) fn check_timing(&self) -> Option<crate::session::checks::CheckTiming> {
        self.check_timing
    }

    /// Get the explicit automatic-check enablement selection.
    pub(crate) fn automatic_checks(&self) -> Option<bool> {
        self.automatic_checks
    }
}

impl TryFrom<CheckPreferenceFields> for CheckPreferencesUpdate {
    type Error = super::CommandDecodeError;

    /// Reject an empty patch before the owner can persist a command for it.
    fn try_from(fields: CheckPreferenceFields) -> Result<Self, Self::Error> {
        let CheckPreferenceFields {
            check_timing,
            automatic_checks,
            overrides,
        } = fields;
        if overrides.is_some() && (check_timing.is_some() || automatic_checks.is_some()) {
            return Err(super::CommandDecodeError::EmptyConfiguration);
        }
        if check_timing.is_none() && automatic_checks.is_none() && overrides.is_none() {
            return Err(super::CommandDecodeError::EmptyConfiguration);
        }
        Ok(Self {
            check_timing,
            automatic_checks,
            overrides,
        })
    }
}

/// Select per-check policy ownership without treating the latest task as the original target.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "scope", content = "task", rename_all = "snake_case")]
pub(crate) enum CheckPreferenceScope {
    /// Apply to an ad hoc conversation only while no live task has replaced it.
    #[serde(rename = "conversation")]
    Session,
    /// Apply only to this captured live task revision.
    Task(super::TaskSelection),
}

impl CheckPreferenceScope {
    /// Get the storage key for the captured override scope.
    pub(crate) fn task_id(&self) -> Option<&str> {
        match self {
            Self::Session => None,
            Self::Task(task) => Some(task.id().as_str()),
        }
    }
    /// Require the same live task or ad hoc scope before applying overrides.
    pub(crate) fn validate(&self, current: Option<&crate::session::tasks::Task>) -> bool {
        match self {
            Self::Task(task) => task.validate(current).is_ok(),
            Self::Session => current.is_none_or(|task| task.status().terminal()),
        }
    }
}

/// Preserve scope and project configuration provenance for one complete override replacement.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "StoredCheckOverrides", into = "StoredCheckOverrides")]
pub(crate) struct ScopedCheckOverrides {
    scope: CheckPreferenceScope,
    configuration: String,
    values: crate::session::checks::CheckOverrides,
}

impl ScopedCheckOverrides {
    /// Get the selected policy owner.
    pub(crate) fn scope(&self) -> &CheckPreferenceScope {
        &self.scope
    }
    /// Get the check-definition digest captured before queue admission.
    pub(crate) fn configuration(&self) -> &str {
        &self.configuration
    }
    /// Get explicit enabled, automatic, and coverage selections.
    pub(crate) fn values(&self) -> &crate::session::checks::CheckOverrides {
        &self.values
    }
}

impl TryFrom<StoredCheckOverrides> for ScopedCheckOverrides {
    type Error = super::CommandDecodeError;
    /// Reject missing provenance and malformed check IDs during admission and recovery.
    fn try_from(stored: StoredCheckOverrides) -> Result<Self, Self::Error> {
        let StoredCheckOverrides {
            scope,
            configuration,
            values,
        } = stored;
        if configuration.trim().is_empty()
            || values
                .enabled
                .keys()
                .chain(values.auto.keys())
                .chain(values.scopes.keys())
                .any(|id| id.trim().is_empty())
        {
            return Err(super::CommandDecodeError::EmptyConfiguration);
        }
        Ok(Self {
            scope,
            configuration,
            values,
        })
    }
}

impl From<ScopedCheckOverrides> for StoredCheckOverrides {
    /// Persist the exact scope, definitions, and selected values together.
    fn from(selection: ScopedCheckOverrides) -> Self {
        let ScopedCheckOverrides {
            scope,
            configuration,
            values,
        } = selection;
        Self {
            scope,
            configuration,
            values,
        }
    }
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct StoredCheckOverrides {
    scope: CheckPreferenceScope,
    configuration: String,
    values: crate::session::checks::CheckOverrides,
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
    /// Effective automatic-check admission policy; existing run evidence remains unchanged.
    CheckPreferences {
        check_timing: crate::session::checks::CheckTiming,
        automatic_checks: bool,
        checks_deferred: bool,
    },
    /// Per-check preferences committed for the captured task and exact project definitions.
    CheckOverrides {
        scope: CheckPreferenceScope,
        overrides: crate::session::checks::CheckOverrides,
        #[serde(rename = "check_configuration")]
        configuration: Box<crate::session::checks::ConfigSnapshot>,
    },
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

/// Describe a rejected configuration while persisting only its classification.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize, thiserror::Error)]
#[serde(rename_all = "snake_case")]
pub enum ConfigurationError {
    /// The requested model is absent from the normalized catalog.
    #[error("the selected model is unavailable")]
    ModelUnavailable,
    /// The selected model does not offer the requested reasoning choice.
    #[error("the selected reasoning effort is unavailable for this model")]
    EffortUnavailable,
    /// The selected model does not offer the requested context window.
    #[error("the selected context window is unavailable for this model")]
    ContextWindowUnavailable,
    /// The normalized capability or selected model does not support the requested tier.
    #[error("the selected service tier is unavailable")]
    ServiceTierUnavailable,
    /// The requested plan executor cannot be resolved from supported execution choices.
    #[error("the selected plan executor configuration is unavailable")]
    PlanExecutorUnavailable,
    /// The settings record changed before its requested revision could be applied.
    #[error("settings changed before the selected revision could be applied")]
    SettingsChanged,
    /// An access selection failed host validation before native execution was changed.
    #[error("the selected filesystem access policy is invalid")]
    AccessPolicyInvalid,
    /// The selected host shell is not executable in this environment.
    #[error("the selected check shell is unavailable")]
    ShellUnavailable,
    /// Check preferences cannot change during an active run.
    #[error("check preferences cannot change while a run is active")]
    CheckRunActive,
    /// A selected check no longer exists in the captured definitions.
    #[error("the selected check is unknown")]
    CheckUnknown,
    /// The selected check cannot provide the requested coverage.
    #[error("the selected check does not support this coverage")]
    CheckCoverageUnavailable,
    /// The captured task was replaced or revised before application.
    #[error("the selected check preference task changed")]
    CheckTaskChanged,
    /// Project check definitions changed after selection.
    #[error("check definitions changed before preferences could apply")]
    CheckDefinitionsChanged,
    /// The provider positively rejected the change without altering its configuration.
    #[error("{0}")]
    Provider(ProviderRejection),
    /// A prerequisite could not be read or validated before any execution effect.
    #[error("configuration prerequisites are unavailable; execution was not changed")]
    Unavailable,
}

/// Keep the provider's explanation only for the live command response.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(transparent)]
pub struct ProviderRejection {
    kind: forge_provider_api::ProviderErrorKind,
    #[serde(skip)]
    message: Option<String>,
}

impl std::fmt::Display for ProviderRejection {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.message {
            Some(message) => write!(
                formatter,
                "configuration was rejected: {message}\nExisting settings remain active"
            ),
            None => formatter.write_str(&provider_rejection_text(self.kind)),
        }
    }
}

/// Describe a provider rejection by the condition the user can act on.
fn provider_rejection_text(kind: forge_provider_api::ProviderErrorKind) -> String {
    match kind {
        forge_provider_api::ProviderErrorKind::ResourceConflict => "configuration cannot change while provider work such as a background terminal is still running; stop it from the terminal list and retry. Existing settings remain active".into(),
        kind => format!("configuration was rejected ({kind:?}); existing settings remain active"),
    }
}

impl ConfigurationError {
    /// Preserve the reason for a rejected catalog lookup or unchanged settings change.
    pub(in crate::session) fn provider(
        operation: forge_provider_api::ProviderOperation,
        error: &crate::session::provider::ProviderError,
    ) -> Self {
        Self::Provider(ProviderRejection {
            kind: crate::session::provider::lifecycle_error::diagnostic(operation, error).kind(),
            message: error.message().map(str::to_owned),
        })
    }

    /// Get a stable failure code without interpreting a provider's message text.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::ModelUnavailable => "configuration_model_unavailable",
            Self::EffortUnavailable => "configuration_effort_unavailable",
            Self::ContextWindowUnavailable => "configuration_context_window_unavailable",
            Self::ServiceTierUnavailable => "configuration_service_tier_unavailable",
            Self::PlanExecutorUnavailable => "configuration_plan_executor_unavailable",
            Self::SettingsChanged => "configuration_settings_changed",
            Self::AccessPolicyInvalid => "configuration_access_policy_invalid",
            Self::ShellUnavailable => "configuration_shell_unavailable",
            Self::CheckRunActive => "check_preferences_run_active",
            Self::CheckUnknown => "check_preferences_unknown_check",
            Self::CheckCoverageUnavailable => "check_preferences_coverage_unavailable",
            Self::CheckTaskChanged => "check_preferences_task_changed",
            Self::CheckDefinitionsChanged => "check_preferences_definitions_changed",
            Self::Provider(_) => "configuration_provider_rejected",
            Self::Unavailable => "configuration_unavailable",
        }
    }
}

/// Decode the supported automatic-check policy fields at the transport/journal boundary.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CheckPreferenceFields {
    check_timing: Option<crate::session::checks::CheckTiming>,
    automatic_checks: Option<bool>,
    overrides: Option<ScopedCheckOverrides>,
}
