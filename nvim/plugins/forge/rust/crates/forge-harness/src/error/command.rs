//! Errors shared by command handlers and their callers.

use serde::{Deserialize, Serialize};

/// Distinguish invalid command transitions from failed domain commits.
#[derive(Debug, thiserror::Error)]
pub enum CommandRecordError {
    /// Exchange state could not commit the active command's postcondition.
    #[error("command effects could not be committed")]
    ResultUnrecorded,
    /// The domain operation reported the underlying commit error.
    #[error("command effects could not be committed: {0}")]
    UpdateFailed(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// The same identity was reused for a different immutable request.
    #[error("command identity was reused for a different intent")]
    IdentityConflict,
    /// A command sequence or revision is exhausted.
    #[error("command sequence or revision is exhausted")]
    RevisionExhausted,
    /// The selected command was unavailable for a state transition.
    #[error("command is no longer active")]
    NotActive,
    /// The input transaction failed before recording a result.
    #[error("input state and command result could not be committed: {0}")]
    InputFailure(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// The command intake could not access its records.
    #[error("command records are unavailable")]
    IntakeUnavailable,
}

/// Keep task admission, stale targets, state failures, and initial input scheduling failures distinct.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "failure", rename_all = "snake_case")]
pub enum TaskCommandError {
    /// Accepted artifacts require a new lineage before further planning edits.
    #[error("the selected accepted plan must be forked before attachment")]
    PlanRequiresFork,
    /// Rejected/cancelled plans cannot silently acquire new active planning authority.
    #[error("the selected plan cannot be attached in its current state")]
    PlanAttachmentUnavailable,
    /// The selected saved artifact or source authority is malformed.
    #[error("saved plan selection is invalid")]
    InvalidPlanSelection,
    /// The selected saved plan or its owning session no longer exists.
    #[error("the selected saved plan is missing")]
    PlanMissing,
    /// A change request with no comment and no review edit gives the planner nothing to revise.
    #[error(
        "the change request has no comment; add an overall or inline comment before requesting changes"
    )]
    EmptyRevisionRequest,
    /// Content or approval state changed after the saved plan was selected.
    #[error("the selected saved plan changed before the command could apply")]
    PlanChanged,
    /// Working-plan forks and attachments cannot select a different conversation.
    #[error("the selected saved plan belongs to another session")]
    PlanForeignSession,
    /// Historical replanning cannot import another workspace's authority.
    #[error("the selected saved plan belongs to another workspace")]
    PlanForeignWorkspace,
    /// The requested model revision must be positive and present in the captured artifact.
    #[error("the selected plan revision is unavailable")]
    PlanRevisionUnavailable,
    /// Goal objectives cannot be empty, including after trimming whitespace.
    #[error("task objective must be nonempty")]
    InvalidObjective,
    /// Task preparation failed before task installation or native dispatch.
    #[error("task preparation failed")]
    #[serde(rename = "preparation_unavailable")]
    CommandUnavailable,
    /// Task preparation refused the command for a domain reason the user can act on, such as a
    /// planning directory that changed after submission.
    #[error("task preparation failed: {reason}")]
    #[serde(rename = "preparation_refused")]
    CommandRejected {
        reason: String,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        stale_paths: Vec<String>,
    },
    /// The user stopped this command before it could commit.
    #[error("task preparation stopped")]
    #[serde(rename = "preparation_stopped")]
    CommandStopped,
    /// A retained preparation worker did not settle within its observation deadline.
    #[error("task preparation exceeded its observation deadline")]
    #[serde(rename = "preparation_timed_out")]
    CommandTimedOut,
    /// No task existed when a legacy request needed to capture its target.
    #[error("the session has no selected task")]
    MissingTask,
    /// The task identity or expected revision no longer matches.
    #[error("the selected task changed before the command could apply")]
    Changed,
    /// Automatic plan acceptance is meaningful only for Plan and Execute workflows.
    #[error("the selected task does not support plan acceptance policy")]
    InvalidPolicyTask,
    /// An identified retry selected another action or policy value.
    #[error("task command identity was reused for a different intent")]
    IdentityConflict,
    /// Task storage could not certify its read or mutation.
    #[error("task state could not be read or committed")]
    StateUnavailable,
    /// The plan stopped for acceptance questions, so resuming cannot proceed until the user
    /// answers the named question set.
    #[error("the plan is waiting for your answers to its acceptance questions")]
    AwaitingAnswer { question_set: String },
    /// The task rejected this command in its current state; task storage remains healthy.
    #[error("the task command could not be applied to the current task")]
    Rejected,
    /// The task rejected this command for the stated domain reason; task storage remains healthy.
    #[error("{reason}")]
    RejectedBecause { reason: String },
}

impl TaskCommandError {
    /// Refuse execution against changed captures or occupied destinations.
    pub(crate) fn stale_plan(stale_paths: Vec<String>, reason: String) -> Self {
        Self::CommandRejected {
            reason,
            stale_paths,
        }
    }

    /// Get the stable task error code without parsing display text or native messages.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::PlanRequiresFork => "plan_requires_fork",
            Self::PlanAttachmentUnavailable => "plan_attachment_unavailable",
            Self::InvalidPlanSelection => "plan_selection_invalid",
            Self::PlanMissing => "plan_missing",
            Self::EmptyRevisionRequest => "plan_revision_empty",
            Self::PlanChanged => "plan_changed",
            Self::PlanForeignSession => "plan_foreign_session",
            Self::PlanForeignWorkspace => "plan_foreign_workspace",
            Self::PlanRevisionUnavailable => "plan_revision_unavailable",
            Self::InvalidObjective => "task_objective_required",
            Self::CommandRejected { stale_paths, .. } if !stale_paths.is_empty() => "plan_stale",
            Self::CommandUnavailable | Self::CommandRejected { .. } => {
                "task_entry_settings_unavailable"
            }
            Self::CommandStopped => "task_entry_settings_stopped",
            Self::CommandTimedOut => "task_entry_settings_timeout",
            Self::MissingTask => "task_missing",
            Self::Changed => "task_changed",
            Self::InvalidPolicyTask => "task_policy_unavailable",
            Self::IdentityConflict => "command_identity_conflict",
            Self::StateUnavailable => "task_state_unavailable",
            Self::AwaitingAnswer { .. } => "task_awaiting_answer",
            Self::Rejected | Self::RejectedBecause { .. } => "task_command_rejected",
        }
    }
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

impl ConfigurationError {
    /// Retain the normalized failure and its live explanation.
    pub(crate) fn provider_rejected(
        kind: forge_provider_api::ProviderErrorKind,
        message: Option<String>,
    ) -> Self {
        Self::Provider(ProviderRejection { kind, message })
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
