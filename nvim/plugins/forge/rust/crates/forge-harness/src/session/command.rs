//! Keep each session command and its result independent of the transport.

mod compaction;
mod continuation;
pub(crate) use continuation::{
    validate_question_exchange, ExchangeContinuationSelection, QuestionContinuationSelection,
    QuestionWorkflow, WorkflowContinuationRequest, WorkflowContinuationTarget,
};
mod plan_approval;
pub(crate) use plan_approval::{PlanExecutionSelection, PlanQuestionSetSelection};
mod configuration;
pub(crate) use compaction::{
    ContextCompactionError, ContextCompactionOutcome, ContextCompactionRequest,
};
mod plan;
mod plan_edit;
pub(crate) use plan_edit::{PlanEdit, PlanEditChange, PlanEditRequest, PlanEntitySelection};
mod settings;
pub(crate) use plan::{PlanRevisionSelection, PlanSelection, PlanSourceGuard};
mod task;
mod task_requests;
pub(crate) use configuration::{
    CheckPreferencesUpdate, ConfigurationChange, ConfigurationOutcome, ConfigurationError,
    InvocationDisposition, PermissionChange,
};
pub use configuration::ExecutionPolicyChange;
pub use settings::ConfigureSession;
pub(crate) use settings::{SessionConfigurationPatch, SettingsFields, SettingsPatchError};
#[cfg(test)]
pub(crate) use task::NewGoal;
pub(crate) use task::{
    TaskCommand, TaskCommandCheckpoint, TaskCommandError, TaskCommandOutcome, TaskSelection,
    TaskSynchronizationError,
};
pub(crate) use task_requests::{PlanCancellation, PlanChangeRequest, TaskResumeRequest};

use serde::{Deserialize, Serialize};

use crate::session::rollback::{RollbackCommand, RollbackError, RollbackOutcome};

use crate::attachment::AttachmentSelection;
use crate::session::input::{
    InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputKind, InputRejectedError,
};
use forge_exchange::input::{InputChoice, InputConfig};

pub(crate) use forge_exchange::input::{
    ApprovalQuestionSetId, CommandId, ContextCompactionId, InputEditId, InputId,
    InputRevision, InputSubmissionTarget, PlanId,
};

impl From<forge_exchange::input::EmptyIdentityError> for CommandDecodeError {
    fn from(_: forge_exchange::input::EmptyIdentityError) -> Self {
        Self::EmptyIdentity
    }
}

/// Queue a validated request without waiting for a provider turn to finish.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum Command {
    /// Revalidate the captured workflow and dispatch its finite continuation.
    ContinueWorkflow(WorkflowContinuationRequest),
    /// Apply a captured restore or reverse operation through the owner.
    Rollback(RollbackCommand),
    /// Collect current exchange work and settle cancellation before completion.
    CancelExchange(CancelExchangeRequest),
    /// Commit a local policy change; provider settings transitions are added by the same owner.
    ConfigureSession(ConfigurationChange),
    /// Confirm context compaction and any required replacement handoff before completion.
    CompactContext(ContextCompactionRequest),
    /// Apply an editor action against the specified queue revision or the latest one.
    Input {
        action: InputAction,
        control: InputControl,
    },
    /// Control the captured task after collecting affected work where required.
    Task(TaskCommand),
}

impl Command {
    /// Get the finite command log label without recording input or native payloads.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Task(task) => task.name(),
            Self::Rollback(command) => command.name(),
            Self::ContinueWorkflow(_) => "continue_workflow",
            Self::CancelExchange(_) => "cancel_exchange",
            Self::CompactContext(_) => "compact_context",
            Self::ConfigureSession(ConfigurationChange::Permission(_)) => {
                "configure_session.permission"
            }
            Self::ConfigureSession(ConfigurationChange::Settings(_)) => {
                "configure_session.settings"
            }
            Self::ConfigureSession(ConfigurationChange::CheckPreferences(_)) => {
                "configure_session.check_preferences"
            }
            Self::Input { action, .. } => match action {
                InputAction::Submit { .. } => "input.submit",
                InputAction::Compact { .. } => "input.compact",
                InputAction::Retry { .. } => "input.retry",
                InputAction::Resume => "input.resume_delivery",
                InputAction::Reserve { .. } => "input.begin_edit",
                InputAction::Commit { .. } => "input.commit_edit",
                InputAction::Release { id: None, .. } => "input.cancel_edit",
                InputAction::Release { id: Some(_), .. } => "input.release_input",
                InputAction::Remove { .. } => "input.remove",
            },
        }
    }

    /// Borrow the submitted message, including targeted questions and host prompts.
    pub(crate) fn submission(&self) -> Option<&InputMessage> {
        match self {
            Self::Input { action: InputAction::Submit { message }, .. } => Some(message),
            _ => None,
        }
    }

    /// Identify submissions that appear in the pending prompt list.
    pub(super) fn is_prompt(&self) -> bool {
        self.submission().is_some_and(|message| matches!(message.kind, InputKind::User))
    }
}

/// Select whether an unconsumed cancelled prompt returns to the editor draft.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum CancelledInputPolicy {
    /// Keep accepted input and its delivery evidence in their existing journals.
    #[default]
    Retain,
    /// Restore the draft only if the existing retraction rules prove it was unconsumed.
    RestoreIfUnconsumed,
}

/// Cancel the current exchange selected by the owner when this command starts.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub(crate) struct CancelExchangeRequest {
    /// Draft restoration policy, independent of native cancellation evidence.
    pub(crate) input: CancelledInputPolicy,
    /// The foreground visible to the editor when it requested Stop.
    #[serde(default)]
    pub(crate) foreground: StopForeground,
    /// Pending steering to send after interrupting the active foreground, or empty for Cancel.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) steering: Vec<InputId>,
}

/// Preserve the editor's observed scope even when it was between foreground turns.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum StopForeground {
    #[default]
    Unspecified,
    Absent,
    Exact(uuid::Uuid),
    #[serde(rename = "observed_idle")]
    Idle {
        runtime_epoch: String,
        last_foreground_id: Option<uuid::Uuid>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        foreground_with_terminals: Option<uuid::Uuid>,
    },
    Checks {
        foreground: Option<uuid::Uuid>,
        run: String,
    },
}

impl StopForeground {
    pub(crate) fn admits(
        &self,
        active: Option<uuid::Uuid>,
        observer: &crate::session::SessionObserver,
    ) -> bool {
        match self {
            Self::Unspecified => true,
            Self::Absent => active.is_none(),
            Self::Exact(id) => active == Some(*id),
            Self::Idle {
                runtime_epoch,
                last_foreground_id,
                foreground_with_terminals,
            } => {
                observer.runtime_epoch() == runtime_epoch
                    && (active.is_some() && active == *foreground_with_terminals
                        || active.is_none()
                            && observer
                                .activity
                                .read()
                                .unwrap_or_else(std::sync::PoisonError::into_inner)
                                .last_foreground_id
                                == *last_foreground_id
                            && matches!(observer.check_runner.active(), Ok(None)))
            }
            Self::Checks { foreground, run } => {
                (active.is_none() || active == *foreground)
                    && observer
                        .check_runner
                        .active()
                        .is_ok_and(|current| current.as_deref() == Some(run))
            }
        }
    }
}

/// Preserve a model choice's explicit clearing separately from an omitted patch.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "change", content = "value", rename_all = "snake_case")]
pub(crate) enum SelectionChange<T> {
    /// Preserve the stored selection.
    Keep,
    /// Store the selected value.
    Set(T),
    /// Restore the provider-neutral default selection.
    Clear,
}

impl<T> Default for SelectionChange<T> {
    /// Preserve omission without requiring the selected value itself to have a default.
    fn default() -> Self {
        Self::Keep
    }
}

/// Show a prompt while its command is still waiting for the input queue.
pub(crate) struct AdmittedPrompt {
    pub(crate) id: InputId,
    pub(crate) text: String,
    pub(crate) intent: InputIntent,
    /// Whether a steering interrupt may include this prompt.
    pub(crate) can_steer: bool,
}

/// Choose which queue controls a submission can resume.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum InputControl {
    /// Preserve the revision and preceding Stop selected by the editor.
    Revision {
        revision: u64,
        after: Option<CommandId>,
    },
    /// Use the latest controls after earlier commands have run.
    Current,
}

/// Retain the immutable normalized request independently of each RPC attempt.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct CommandRequest {
    /// Session-scoped idempotency identity.
    pub(crate) id: CommandId,
    /// Typed caller intent; transport request IDs are not stored here.
    pub(crate) command: Command,
}

#[derive(Deserialize)]
struct SteeringIdentity {
    #[serde(default, deserialize_with = "supplied_id")]
    id: Option<CommandId>,
}
fn supplied_id<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<CommandId>, D::Error> {
    CommandId::deserialize(input).map(Some)
}
#[derive(Deserialize)]
pub(crate) struct SteeringFields {
    #[serde(default)]
    pub(crate) target: Option<crate::protocol::RootTarget>,
    #[serde(default, deserialize_with = "supplied_id")]
    operation_id: Option<CommandId>,
    #[serde(rename = "_command")]
    command: Option<SteeringIdentity>,
    text: String,
    #[serde(default)]
    attachments: Vec<AttachmentSelection>,
    input_id: Option<InputId>,
}

impl CommandRequest {
    /// Normalize legacy steering into durable session input without promising native delivery.
    pub(crate) fn from_steering(params: SteeringFields) -> Result<Self, CommandDecodeError> {
        let SteeringFields {
            operation_id,
            command,
            text,
            attachments,
            input_id,
            ..
        } = params;
        let id = operation_id
            .or_else(|| command.and_then(|command| command.id))
            .unwrap_or_else(|| {
                CommandId::new(uuid::Uuid::new_v4().to_string())
                    .expect("generated command UUID is nonempty")
            });
        if text.trim().is_empty() && attachments.is_empty() {
            return Err(CommandDecodeError::EmptyInput);
        }
        let input = input_id.unwrap_or_else(|| {
            InputId::new(format!("legacy-input:{}", id.as_str()))
                .expect("a generated input identity includes a validated command ID")
        });
        Self::prompt(id, InputDraft {
            id: input,
            text,
            kind: InputKind::User,
            attachments,
            config: None,
            intent: InputIntent::Auto,
        })
    }

    /// Queue a prompt whose caller did not capture an input revision.
    pub(crate) fn prompt(id: CommandId, mut draft: InputDraft) -> Result<Self, CommandDecodeError> {
        if let Some(config) = &mut draft.config {
            normalize_model(config)?;
        }
        Ok(Self {
            id,
            command: Command::Input {
                action: InputAction::Submit { message: Box::new(InputMessage::queued(draft)) },
                control: InputControl::Current,
            },
        })
    }

    /// Retain the original action while excluding editor-supplied provider state.
    pub(crate) fn from_input(
        operation: InputOperation,
        target: Option<InputSubmissionTarget>,
    ) -> Result<Self, CommandDecodeError> {
        let InputOperation { id, control_revision, after_control, mut action } = operation;
        match &mut action {
            InputAction::Submit { message } => {
                validate_submission(message, target.unwrap_or_default())?;
            }
            _ if target.is_some() => return Err(CommandDecodeError::HostOnlyInput),
            InputAction::Commit { edits, .. } => {
                for edit in edits {
                    if let Some(config) = &mut edit.config {
                        normalize_model(config)?;
                    }
                }
            }
            _ => {}
        }
        Ok(Self {
            id: CommandId::new(id)?,
            command: Command::Input {
                action,
                control: InputControl::Revision {
                    revision: control_revision,
                    after: after_control.map(CommandId::new).transpose()?,
                },
            },
        })
    }
}

fn validate_submission(
    message: &mut InputMessage,
    target: InputSubmissionTarget,
) -> Result<(), CommandDecodeError> {
    if !matches!(message.kind, InputKind::User) {
        return Err(CommandDecodeError::HostOnlyInput);
    }
    if let Some(config) = &mut message.config {
        normalize_model(config)?;
    }
    let turn = match target {
        InputSubmissionTarget::Chat => None,
        InputSubmissionTarget::StatusDiff { action, context } => {
            message.intent = InputIntent::Queue;
            Some(forge_provider_api::forge::TurnInput::new(
                forge_provider_api::forge::TurnKind::StatusDiff {
                    input: forge_provider_api::PromptInput::Text(message.text.clone()),
                    action,
                    context: *context,
                },
            ))
        }
        target => {
            if message.authored_draft().is_some() {
                return Err(CommandDecodeError::AuthoredDraftTarget);
            }
            message.kind = InputKind::Clarification { target };
            None
        }
    };
    message.reset_for_submission(turn);
    Ok(())
}

/// Reject blank catalog choices and preserve explicit clearing only for the context window.
pub(super) fn normalize_model(config: &mut InputConfig) -> Result<(), CommandDecodeError> {
    let InputConfig { model, effort, service_tier, context_window } = config;
    if [&*model, &*effort, &*context_window]
        .iter()
        .any(|choice| matches!(choice, InputChoice::Set(value) if value.trim().is_empty()))
    {
        return Err(CommandDecodeError::EmptyModelChoice);
    }
    for choice in [model, effort] {
        if *choice == InputChoice::Clear {
            *choice = InputChoice::Omitted;
        }
    }
    if *service_tier == InputChoice::Clear {
        *service_tier = InputChoice::Omitted;
    }
    Ok(())
}

/// Reject malformed caller intent before queue admission.
#[derive(Debug, thiserror::Error)]
pub(crate) enum CommandDecodeError {
    /// A legacy steering request supplied no user content.
    #[error("steering requires nonempty input text")]
    EmptyInput,
    /// A configuration patch must select at least one supported policy field.
    #[error("configuration patch must contain a supported policy field")]
    EmptyConfiguration,
    /// A command or its task/input/edit target supplied empty authority.
    #[error("command and target identities must be nonempty")]
    EmptyIdentity,
    /// Caller attempted to manufacture host-generated task/question input.
    #[error("task and question delivery input can only be generated by Harness")]
    HostOnlyInput,
    /// An input without a canonical user prompt cannot carry an authored draft.
    #[error("this input target cannot carry an authored draft")]
    AuthoredDraftTarget,
    /// Model catalog selections must not be empty strings.
    #[error("queued model choices must be nonempty")]
    EmptyModelChoice,
    /// Transport content did not match the typed command contract.
    #[error("invalid command: {0}")]
    Decode(#[from] serde_json::Error),
}

impl From<CommandDecodeError> for crate::error::HarnessError {
    fn from(error: CommandDecodeError) -> Self {
        Self::External(Box::new(error))
    }
}

/// Preserve a finite command failure category independently of display wording.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "failure", content = "reason", rename_all = "snake_case")]
pub enum CommandError {
    /// Restore authority or application failed without silently retargeting the journal.
    #[error(transparent)]
    Rollback(#[from] RollbackError),
    /// Task authority, its commit, or journaled input scheduling failed.
    #[error(transparent)]
    Task(#[from] TaskCommandError),
    /// Task state committed, but initial journaled input scheduling failed.
    #[error("task change committed, but journaled input scheduling failed: {failure}")]
    TaskSynchronization {
        committed: TaskCommandCheckpoint,
        failure: TaskSynchronizationError,
    },
    /// Context compaction failed without conflating native uncertainty with storage failure.
    #[error(transparent)]
    Compaction(#[from] ContextCompactionError),
    /// Input content or delivery authority changed before the command could apply.
    #[error(transparent)]
    Input(#[from] InputRejectedError),
    /// Stop superseded the operation, or the prior owner exited before committing its result.
    #[error("the command was interrupted; inspect retained state before retrying")]
    Interrupted,
    /// Retained attachments could not be validated before committing an edit.
    #[error("a retained input attachment is unavailable")]
    AttachmentUnavailable,
    /// An owner operation rejected its state change after admission.
    #[error("{operation} failed while applying the operation: {reason}")]
    OperationRejected { operation: String, reason: String },
    /// The original turn settled but Forge could not prepare the replacement.
    #[error("The original turn settled. The steer was not sent: {0}")]
    SteeringReplacementFailed(String),
    /// The replacement could have received the steer but did not confirm it.
    #[error(
        "The original turn settled. The provider did not confirm whether the replacement accepted the steer."
    )]
    SteeringAcceptanceUnconfirmed,
    /// Provider dispatch could not start because Forge could not record the submission.
    #[error("The input was not sent because its submission could not be recorded")]
    SubmissionReceiptFailed,
    /// Another writer held a state database past the command's deadline, and the write that
    /// would have committed its outcome rolled back.
    #[error("the session's state database stayed busy, so the change was not saved; retry it")]
    StorageBusy,
    /// The host closed admission before queued work began.
    #[error("the session closed before the command started")]
    #[serde(rename = "owner_stopping")]
    SessionClosing,
    /// The owner cannot execute work after a fatal startup or runtime failure.
    #[error("session unavailable: {0}")]
    #[serde(rename = "owner_unavailable")]
    SessionUnavailable(String),
    /// Compatibility admission could not be acquired before any collection work began.
    #[error("the session could not take control of its provider, so the command did not run")]
    #[serde(rename = "ownership_unavailable")]
    ProviderBusy,
    /// The provider worker ended before it confirmed the dispatch, so the input is never resent.
    #[error("the provider did not confirm it received the message; it is restarting")]
    #[serde(rename = "dispatch_lost")]
    SendUnconfirmed,
    /// A stop could not prove the provider idle, so the owner restarts the provider.
    #[error("the turn could not be stopped cleanly, so the provider is restarting")]
    StopFailed,
    /// The provider stopped and its restart failed, so the session cannot run commands.
    #[error(
        "the provider stopped and could not be restarted; select the session in /sessions and press Enter to reopen it"
    )]
    ProviderFailed,
    /// A stop still owns native work after its deadline elapsed.
    #[error("stopping the turn took too long")]
    StopTimedOut,
    /// The selected current exchange changed before its command could commit.
    #[error("the selected exchange changed before the command could apply")]
    ExchangeChanged,
    /// A settings job remains retained after its observation deadline.
    #[error("applying the configuration took too long; the work it interrupted is still stopping")]
    ConfigurationTimedOut,
    /// Preflight rejected the selection before collecting or changing native work.
    #[error(transparent)]
    ConfigurationRejected(#[from] ConfigurationError),
    /// Native settings application failed before its host commit; execution remains fenced.
    #[error("{}", reconciliation_failure_text(*.kind, .message.as_deref()))]
    ConfigurationReconcileFailed {
        kind: forge_provider_api::ProviderErrorKind,
        #[serde(skip)]
        message: Option<String>,
    },
}

/// Explain why the owner cannot safely continue after a configuration change.
fn reconciliation_failure_text(
    kind: forge_provider_api::ProviderErrorKind,
    message: Option<&str>,
) -> String {
    match message {
        Some(message) => format!(
            "provider settings reconciliation failed: {message}\nExecution remains blocked for recovery"
        ),
        None => format!(
            "provider settings reconciliation failed ({kind:?}); execution remains blocked for recovery"
        ),
    }
}

impl CommandError {
    /// Get a stable host failure code without interpreting provider or diagnostic text.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::Task(failure) => failure.code(),
            Self::Rollback(failure) => failure.code(),
            // The editor keeps a submitted draft out of the composer only when it knows the task
            // change committed, so this variant has one code whatever stage failed after it.
            Self::TaskSynchronization {
                failure: TaskSynchronizationError::Stopped,
                ..
            } => "task_handoff_stopped",
            Self::TaskSynchronization { .. } => "task_change_committed_dispatch_failed",
            Self::Compaction(failure) => failure.code(),
            Self::Input(_) => "input_rejected",
            Self::Interrupted => "command_interrupted",
            Self::AttachmentUnavailable => "input_attachment_unavailable",
            Self::OperationRejected { .. } => "command_operation_rejected",
            Self::SteeringReplacementFailed(_) => "steering_replacement_failed",
            Self::SteeringAcceptanceUnconfirmed => "steering_acceptance_unconfirmed",
            Self::SubmissionReceiptFailed => "input_submission_receipt_failed",
            Self::StorageBusy => "command_storage_busy",
            Self::SessionClosing => "command_owner_stopping",
            Self::SessionUnavailable(_) => "session_unavailable",
            Self::ProviderBusy => "session_ownership_unavailable",
            Self::SendUnconfirmed => "provider_dispatch_unconfirmed",
            Self::StopFailed => "execution_collection_uncertain",
            Self::ProviderFailed => "provider_failed",
            Self::StopTimedOut => "execution_collection_timeout",
            Self::ExchangeChanged => "command_exchange_changed",
            Self::ConfigurationTimedOut => "configuration_timeout",
            Self::ConfigurationRejected(reason) => reason.code(),
            Self::ConfigurationReconcileFailed { .. } => "configuration_reconciliation_failed",
        }
    }
}

/// Capture a committed command outcome separately from transport observation failure.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct CommandResult {
    /// Immutable session command identity.
    pub(crate) id: CommandId,
    /// FIFO sequence assigned by durable admission.
    pub(crate) sequence: u64,
    /// Committed command-record revision.
    pub(crate) revision: u64,
    /// Typed command-specific result.
    pub(crate) outcome: CommandOutcome,
}

/// Describe the finite postcondition that released the active command slot.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "outcome", content = "result", rename_all = "snake_case")]
pub(crate) enum CommandOutcome {
    /// The captured restore operation committed its finite result.
    Rollback(RollbackOutcome),
    /// Task policy or lifecycle committed and any required journaled input was scheduled.
    Task(TaskCommandOutcome),
    /// Context replacement was confirmed and any required continuation was retained by the owner.
    Compacted(ContextCompactionOutcome),
    /// Owned work settled or the owner established that there was no current work.
    Cancelled(CancellationOutcome),
    /// Effective configuration committed without waiting for subsequent exchange work.
    Configured(ConfigurationOutcome),
    /// Input acceptance/content mutation committed; native delivery is separate.
    Input {
        /// Committed input-queue publication revision.
        queue_revision: u64,
        /// Typed postcondition and identities needed for subsequent caller actions.
        change: InputChange,
    },
}

impl CommandOutcome {
    pub(crate) const CONFIGURATION_RESUME_FAILURE_CODE: &'static str =
        "configuration_resume_failed";
    pub(crate) const CONFIGURATION_RESUME_FAILURE: &'static str =
        "Settings were applied, but the interrupted turn did not resume.";

    /// Report replay failure independently of the durable configuration commit.
    pub(crate) fn configuration_resume_failed(&self) -> bool {
        matches!(
            self,
            Self::Configured(
                ConfigurationOutcome::Settings {
                    disposition: InvocationDisposition::RESUME_FAILED,
                    ..
                } | ConfigurationOutcome::ExecutionPolicy {
                    disposition: InvocationDisposition::RESUME_FAILED
                } | ConfigurationOutcome::CheckEditing {
                    resume_failed: true,
                    ..
                }
            )
        )
    }
}

/// Distinguish an actual cancellation from already-completed or absent exchange work.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "disposition", rename_all = "snake_case")]
pub(crate) enum CancellationOutcome {
    /// No current root exchange required cancellation; terminal history is unchanged.
    NoWork,
    /// Owned work stopped without cancelling an exchange. A steering interrupt scheduled its replacement attempt.
    Stopped,
    /// The selected exchange's cancelled outcome committed before cleanup.
    Cancelled {
        exchange: crate::session::provider::ExchangeId,
    },
    /// The selected output-free exchange was removed by confirmed native retraction.
    Retracted {
        exchange: crate::session::provider::ExchangeId,
    },
}

/// Preserve input/edit identities without confusing acceptance with native delivery.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "change", rename_all = "snake_case")]
pub(crate) enum InputChange {
    /// A new input was durably accepted for later internal delivery.
    Submitted { input: InputRevision },
    /// A definitely unsent input became eligible for another delivery attempt.
    RetryEligible { input: InputRevision },
    /// Reconciliation proved an earlier attempt was already accepted.
    #[serde(rename = "delivery_reconciled")]
    AlreadyAccepted { input: InputId },
    /// Delivery policy was resumed without retrying failed or uncertain input.
    #[serde(rename = "delivery_resumed")]
    Resumed,
    /// The selected input is now reserved by the returned edit identity.
    EditBegun {
        input: InputRevision,
        edit: InputEditId,
    },
    /// The complete reserved set was edited atomically.
    Edited { inputs: Vec<InputEditResult> },
    /// A reservation was released while retaining its original input content.
    EditCancelled { edit: InputEditId },
    /// The selected unsent input was removed.
    Removed { input: InputId },
}

/// Preserve the existing blank-draft removal behavior of an atomic edit commit.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "result", content = "input", rename_all = "snake_case")]
pub(crate) enum InputEditResult {
    /// The input remains queued with this new content revision.
    Updated(InputRevision),
    /// An empty draft without configuration removed this input.
    Removed(InputId),
}

/// Distinguish admission rejection, durable failure, and lost completion observation.
#[derive(Clone, Debug, thiserror::Error)]
pub(crate) enum ExecuteCommandError {
    /// No durable admission occurred because the bounded queue was full.
    #[error("session command queue is full")]
    QueueFull,
    /// The session owner has closed command admission.
    #[error("session command owner is unavailable")]
    SessionClosed,
    /// A durable identity already describes a different intent.
    #[error("command identity was reused for a different intent")]
    IdentityConflict,
    /// The command's typed failure was committed before notification.
    #[error("command failed: {0}")]
    Failed(CommandError),
    /// Storage could not establish a committed result; effects may have occurred.
    #[error("command outcome could not be committed; inspect retained state before retrying")]
    OutcomeUncommitted,
    /// Preserve the failed journal operation while retaining the uncommitted outcome class.
    #[error("command outcome could not be committed; inspect retained state before retrying")]
    OutcomeUncommittedWithCause(#[source] std::sync::Arc<super::command_records::CommandRecordError>),
    /// The response channel ended without establishing the operation outcome.
    #[error("command completion observation was lost; inspect the command by its identity")]
    ReplyLost,
}

impl From<ExecuteCommandError> for crate::error::HarnessError {
    fn from(error: ExecuteCommandError) -> Self {
        Self::External(Box::new(error))
    }
}

impl ExecuteCommandError {
    /// Encode a stable RPC failure code without requiring clients to parse reasons.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::QueueFull => "command_queue_full",
            Self::SessionClosed => "command_owner_closed",
            Self::IdentityConflict => "command_identity_conflict",
            Self::OutcomeUncommitted | Self::OutcomeUncommittedWithCause(_) => {
                "command_outcome_uncommitted"
            }
            Self::ReplyLost => "command_observation_lost",
            Self::Failed(failure) => failure.code(),
        }
    }
}
