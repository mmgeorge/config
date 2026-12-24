//! Capture task intent independently of transport aliases and native execution state.

use serde::{Deserialize, Serialize};

use super::{
    Command, PlanCancellation, PlanChangeRequest, PlanEdit, PlanExecutionSelection, PlanId,
    PlanQuestionSetSelection, PlanRevisionSelection, PlanSelection, PlanSourceGuard,
    TaskResumeRequest,
};
use crate::session::planning::PlanRecord;
use crate::session::tasks::{Task, TaskId, TaskRevision, command::SessionAction};

/// Manage the session task through the same FIFO as input and configuration.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "action", content = "request", rename_all = "snake_case")]
pub(crate) enum TaskCommand {
    /// Replace current task work and confirm initial goal-input dispatch, not goal completion.
    StartGoal(NewGoal),
    /// Replace task work and dispatch plan generation; approval and plan completion happen later.
    StartPlan(NewPlan),
    /// Attach the captured saved plan; dispatch only if its state requires model work.
    /// Reattaching the current plan preserves its task, questions, and already-owned work.
    AttachPlan(PlanSelection),
    /// Fork the captured working plan into a new lineage and dispatch its initial planning input.
    ForkPlan(PlanSelection),
    /// Replan the captured historical revision in the same workspace and dispatch its initial input.
    Replan(PlanRevisionSelection),
    /// Approve the captured revision or commit its required questions before releasing the FIFO.
    ExecutePlan(PlanExecutionSelection),
    /// Resume the captured paused task after validating its required decisions.
    Resume(TaskResumeRequest),
    /// Commit a direct revision-checked plan-document edit.
    EditPlan(PlanEdit),
    /// Revise the captured plan from explicit user feedback.
    RequestPlanChanges(PlanChangeRequest),
    /// Reject only the captured plan or proposed revision.
    CancelPlan(PlanCancellation),
    /// Collect task work and commit a paused task while preserving resumable history.
    Pause(TaskSelection),
    /// Collect task work and remove its authority while retaining historical records.
    Clear(TaskSelection),
    /// Change whether eligible plan submissions may execute automatically.
    /// Existing submissions stay in review when this policy changes.
    SetAutoAccept(PlanAcceptancePolicy),
}

impl TaskCommand {
    /// Get the committed task identity/revision that this request must not retarget.
    pub(crate) fn target(&self) -> Option<&TaskSelection> {
        match self {
            Self::StartGoal(_)
            | Self::StartPlan(_)
            | Self::AttachPlan(_)
            | Self::ForkPlan(_)
            | Self::Replan(_) => None,
            Self::ExecutePlan(selection) => selection.prior(),
            Self::Resume(request) => Some(request.target()),
            Self::EditPlan(edit) => edit.prior(),
            Self::RequestPlanChanges(request) => request.selection().prior(),
            Self::CancelPlan(request) => request.selection().prior(),
            Self::Pause(target) | Self::Clear(target) => Some(target),
            Self::SetAutoAccept(policy) => Some(&policy.target),
        }
    }

    /// Reject a command whose captured task was removed or replaced before the command runs.
    ///
    /// Pause, clear, resume, and acceptance policy act on the task as it is when they run: a
    /// stop or a turn that settled while they waited in the FIFO advances the task revision
    /// without changing what the user asked for, so only the task identity must still match.
    /// Every other command keeps its exact captured revision, because it was decided against
    /// that task state.
    pub(crate) fn validate_target(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        match self {
            Self::Pause(target) | Self::Clear(target) => target.validate_identity(current),
            Self::Resume(request) => request.target().validate_identity(current),
            Self::SetAutoAccept(policy) => policy.target.validate_identity(current),
            Self::StartGoal(_)
            | Self::StartPlan(_)
            | Self::AttachPlan(_)
            | Self::ForkPlan(_)
            | Self::Replan(_)
            | Self::ExecutePlan(_)
            | Self::EditPlan(_)
            | Self::RequestPlanChanges(_)
            | Self::CancelPlan(_) => self
                .target()
                .map_or(Ok(()), |target| target.validate(current)),
        }
    }

    /// Get a bounded intent name without logging task objectives or plan contents.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::StartGoal(_) => "task.start_goal",
            Self::StartPlan(_) => "task.start_plan",
            Self::AttachPlan(_) => "task.attach_plan",
            Self::ForkPlan(_) => "task.fork_plan",
            Self::Replan(_) => "task.replan",
            Self::ExecutePlan(_) => "task.execute_plan",
            Self::Resume(_) => "task.resume",
            Self::EditPlan(_) => "task.edit_plan",
            Self::RequestPlanChanges(_) => "task.request_plan_changes",
            Self::CancelPlan(_) => "task.cancel_plan",
            Self::Pause(_) => "task.pause",
            Self::Clear(_) => "task.clear",
            Self::SetAutoAccept(_) => "task.set_auto_accept",
        }
    }

    /// Validate that a domain commit describes this intent and its captured task identity.
    pub(crate) fn accepts_outcome(&self, outcome: &TaskCommandOutcome) -> bool {
        match outcome {
            TaskCommandOutcome::PlanEdited { source, .. } => {
                matches!(self, Self::EditPlan(edit) if edit.source().id() == source.id())
            }
            TaskCommandOutcome::PlanChangesRequested { source, .. } => {
                matches!(self, Self::RequestPlanChanges(request) if request.selection().source().id() == source.id())
            }
            TaskCommandOutcome::Resumed { task } => {
                matches!(self, Self::Resume(request) if request.target().id() == task.id())
            }
            TaskCommandOutcome::PlanCancelled { source, .. } => {
                matches!(self, Self::CancelPlan(request) if request.selection().source().id() == source.id())
            }
            TaskCommandOutcome::Continued { .. }
            | TaskCommandOutcome::ContinuationReserved { .. }
            | TaskCommandOutcome::WorkflowAwaitingInput { .. } => false,
            TaskCommandOutcome::ExecutionUpdated { source, .. }
            | TaskCommandOutcome::AwaitingInput { source, .. } => match self {
                Self::ExecutePlan(selection) => selection.source().id() == source.id(),
                Self::StartGoal(_)
                | Self::StartPlan(_)
                | Self::AttachPlan(_)
                | Self::ForkPlan(_)
                | Self::Replan(_)
                | Self::Pause(_)
                | Self::Clear(_)
                | Self::SetAutoAccept(_)
                | Self::Resume(_)
                | Self::RequestPlanChanges(_)
                | Self::CancelPlan(_)
                | Self::EditPlan(_) => false,
            },
            TaskCommandOutcome::Scheduled { .. } => matches!(
                self,
                Self::StartGoal(_)
                    | Self::StartPlan(_)
                    | Self::AttachPlan(_)
                    | Self::ForkPlan(_)
                    | Self::Replan(_)
            ),
            TaskCommandOutcome::Started { .. } => match self {
                Self::StartGoal(_)
                | Self::StartPlan(_)
                | Self::AttachPlan(_)
                | Self::ForkPlan(_)
                | Self::Replan(_)
                | Self::ExecutePlan(_)
                | Self::Resume(_)
                | Self::RequestPlanChanges(_) => true,
                Self::Pause(_)
                | Self::Clear(_)
                | Self::SetAutoAccept(_)
                | Self::CancelPlan(_)
                | Self::EditPlan(_) => false,
            },
            TaskCommandOutcome::Attached { plan, .. } => match self {
                Self::AttachPlan(source) => source.id() == plan,
                Self::StartGoal(_)
                | Self::StartPlan(_)
                | Self::ForkPlan(_)
                | Self::Replan(_)
                | Self::ExecutePlan(_)
                | Self::Pause(_)
                | Self::Clear(_)
                | Self::SetAutoAccept(_)
                | Self::Resume(_)
                | Self::RequestPlanChanges(_)
                | Self::CancelPlan(_)
                | Self::EditPlan(_) => false,
            },
            TaskCommandOutcome::Paused { task } | TaskCommandOutcome::Unchanged { task } => {
                match self {
                    Self::Pause(target) => target.id() == task.id(),
                    Self::StartGoal(_)
                    | Self::StartPlan(_)
                    | Self::AttachPlan(_)
                    | Self::ForkPlan(_)
                    | Self::Replan(_)
                    | Self::ExecutePlan(_)
                    | Self::Clear(_)
                    | Self::SetAutoAccept(_)
                    | Self::Resume(_)
                    | Self::RequestPlanChanges(_)
                    | Self::CancelPlan(_)
                    | Self::EditPlan(_) => false,
                }
            }
            TaskCommandOutcome::Cleared { task } => match self {
                Self::Clear(target) => target.id() == task,
                Self::StartGoal(_)
                | Self::StartPlan(_)
                | Self::AttachPlan(_)
                | Self::ForkPlan(_)
                | Self::Replan(_)
                | Self::ExecutePlan(_)
                | Self::Pause(_)
                | Self::SetAutoAccept(_)
                | Self::Resume(_)
                | Self::RequestPlanChanges(_)
                | Self::CancelPlan(_)
                | Self::EditPlan(_) => false,
            },
            TaskCommandOutcome::AutoAcceptChanged { task, enabled } => match self {
                Self::SetAutoAccept(policy) => {
                    policy.target.id() == task.id() && policy.enabled == *enabled
                }
                Self::StartGoal(_)
                | Self::StartPlan(_)
                | Self::AttachPlan(_)
                | Self::ForkPlan(_)
                | Self::Replan(_)
                | Self::ExecutePlan(_)
                | Self::Pause(_)
                | Self::Clear(_)
                | Self::Resume(_)
                | Self::RequestPlanChanges(_)
                | Self::CancelPlan(_)
                | Self::EditPlan(_) => false,
            },
        }
    }

    /// Get a saved-plan source and the scope permitted by this command's semantics.
    pub(crate) fn plan_source(&self) -> Option<PlanSourceGuard> {
        match self {
            Self::AttachPlan(source) | Self::ForkPlan(source) => {
                Some(PlanSourceGuard::Working(source.clone()))
            }
            Self::Replan(selection) => Some(PlanSourceGuard::Historical(selection.clone())),
            Self::ExecutePlan(selection) => {
                Some(PlanSourceGuard::Working(selection.source().clone()))
            }
            Self::RequestPlanChanges(request) => Some(PlanSourceGuard::Working(
                request.selection().source().clone(),
            )),
            Self::CancelPlan(request) => Some(PlanSourceGuard::Working(
                request.selection().source().clone(),
            )),
            Self::Resume(_) => None,
            Self::EditPlan(edit) => Some(PlanSourceGuard::Working(edit.source().clone())),
            Self::StartGoal(_)
            | Self::StartPlan(_)
            | Self::Pause(_)
            | Self::Clear(_)
            | Self::SetAutoAccept(_) => None,
        }
    }

    /// Bind the prepared task kind and source guard to this immutable creation request.
    pub(crate) fn starts_task(
        &self,
        kind: crate::session::tasks::TaskKind,
        source: Option<&PlanSourceGuard>,
    ) -> bool {
        let matches_kind = match self {
            Self::StartGoal(_) => kind == crate::session::tasks::TaskKind::Goal,
            Self::StartPlan(_) | Self::AttachPlan(_) | Self::ForkPlan(_) | Self::Replan(_) => {
                kind == crate::session::tasks::TaskKind::Plan
            }
            Self::ExecutePlan(_) | Self::RequestPlanChanges(_) => matches!(
                kind,
                crate::session::tasks::TaskKind::Plan | crate::session::tasks::TaskKind::Implement
            ),
            Self::Resume(_) => true,
            Self::Pause(_)
            | Self::Clear(_)
            | Self::SetAutoAccept(_)
            | Self::CancelPlan(_)
            | Self::EditPlan(_) => false,
        };
        matches_kind && self.plan_source().as_ref() == source
    }

    /// Identify the saved plan to capture for fresh legacy source-based commands.
    pub(crate) fn legacy_plan_id(action: &SessionAction) -> Option<&str> {
        match action {
            SessionAction::Attach { plan_id }
            | SessionAction::Fork { plan_id }
            | SessionAction::Replan { plan_id, .. } => Some(plan_id),
            SessionAction::NewGoal { .. }
            | SessionAction::NewPlan { .. }
            | SessionAction::PlanAccept { .. }
            | SessionAction::Execute { .. }
            | SessionAction::Pause
            | SessionAction::Resume { .. }
            | SessionAction::Clear
            | SessionAction::ReserveContinuation { .. }
            | SessionAction::RequestChanges { .. }
            | SessionAction::CancelPlan { .. } => None,
        }
    }

    /// Capture a normalized task alias or reuse the command journal's original authority on retry.
    pub(crate) fn from_session_action(
        action: &SessionAction,
        current: Option<&Task>,
        source_plan: Option<&PlanRecord>,
        previous: Option<&Command>,
    ) -> Result<Self, TaskCommandError> {
        match previous {
            Some(Command::Task(command)) if command.matches_session_action(action) => {
                return Ok(command.clone());
            }
            Some(_) => return Err(Self::retry_failure(action)),
            None => {}
        }
        let plan = || source_plan.ok_or(TaskCommandError::PlanMissing);
        let task = || current.ok_or(TaskCommandError::MissingTask);
        Ok(match action {
            SessionAction::NewGoal { text } => Self::StartGoal(NewGoal::new(text.clone())?),
            SessionAction::NewPlan { text } => Self::StartPlan(NewPlan::new(text.clone())?),
            SessionAction::Attach { plan_id } => {
                Self::AttachPlan(Self::capture_plan(plan_id, source_plan)?)
            }
            SessionAction::Fork { plan_id } => {
                Self::ForkPlan(Self::capture_plan(plan_id, source_plan)?)
            }
            SessionAction::Replan { plan_id, revision } => Self::Replan(
                PlanRevisionSelection::new(Self::capture_plan(plan_id, source_plan)?, *revision)?,
            ),
            SessionAction::Execute { selection } => Self::ExecutePlan(
                PlanExecutionSelection::capture(plan()?, current, selection.clone())?,
            ),
            SessionAction::Resume { request } => {
                Self::Resume(TaskResumeRequest::capture(task()?, request)?)
            }
            SessionAction::RequestChanges { review } => {
                Self::RequestPlanChanges(PlanChangeRequest::capture(plan()?, current, review)?)
            }
            SessionAction::CancelPlan { review } => {
                Self::CancelPlan(PlanCancellation::capture(plan()?, current, review)?)
            }
            SessionAction::Pause => Self::Pause(TaskSelection::capture(task()?)),
            SessionAction::Clear => Self::Clear(TaskSelection::capture(task()?)),
            SessionAction::PlanAccept { enabled } => Self::SetAutoAccept(PlanAcceptancePolicy {
                target: TaskSelection::capture(task()?),
                enabled: *enabled,
            }),
            SessionAction::ReserveContinuation { .. } => {
                return Err(Self::continuation_route_required());
            }
        })
    }

    fn matches_session_action(&self, action: &SessionAction) -> bool {
        match (action, self) {
            (SessionAction::NewGoal { text }, Self::StartGoal(goal)) => {
                goal.objective() == text.as_str()
            }
            (SessionAction::NewPlan { text }, Self::StartPlan(plan)) => {
                plan.objective() == text.as_str()
            }
            (SessionAction::Attach { plan_id }, Self::AttachPlan(source))
            | (SessionAction::Fork { plan_id }, Self::ForkPlan(source)) => {
                source.id().as_str() == plan_id.as_str()
            }
            (SessionAction::Replan { plan_id, revision }, Self::Replan(selection)) => {
                selection.source().id().as_str() == plan_id.as_str()
                    && selection.revision() == *revision
            }
            (SessionAction::Execute { selection }, Self::ExecutePlan(prior)) => {
                prior.request() == selection
            }
            (SessionAction::Resume { request }, Self::Resume(prior)) => {
                prior.matches_request(request)
            }
            (SessionAction::RequestChanges { review }, Self::RequestPlanChanges(prior)) => {
                prior.selection().matches_request(review)
            }
            (SessionAction::CancelPlan { review }, Self::CancelPlan(prior)) => {
                prior.selection().matches_request(review)
            }
            (SessionAction::Pause, Self::Pause(_)) | (SessionAction::Clear, Self::Clear(_)) => true,
            (SessionAction::PlanAccept { enabled }, Self::SetAutoAccept(policy)) => {
                policy.enabled == *enabled
            }
            _ => false,
        }
    }

    fn retry_failure(action: &SessionAction) -> TaskCommandError {
        // A matching objective or plan ID is already valid. Distinguish malformed input on a mismatch.
        let invalid = match action {
            SessionAction::NewGoal { text } | SessionAction::NewPlan { text } => {
                TaskObjective::validate(text).err()
            }
            SessionAction::Attach { plan_id }
            | SessionAction::Fork { plan_id }
            | SessionAction::Replan { plan_id, .. } => Self::parse_plan_id(plan_id).err(),
            SessionAction::ReserveContinuation { .. } => Some(Self::continuation_route_required()),
            SessionAction::PlanAccept { .. }
            | SessionAction::Execute { .. }
            | SessionAction::Pause
            | SessionAction::Resume { .. }
            | SessionAction::Clear
            | SessionAction::RequestChanges { .. }
            | SessionAction::CancelPlan { .. } => None,
        };
        invalid.unwrap_or(TaskCommandError::IdentityConflict)
    }

    fn capture_plan(
        plan_id: &str,
        source_plan: Option<&PlanRecord>,
    ) -> Result<PlanSelection, TaskCommandError> {
        let id = Self::parse_plan_id(plan_id)?;
        let plan = source_plan.ok_or(TaskCommandError::PlanMissing)?;
        if id.as_str() != plan.id {
            return Err(TaskCommandError::PlanChanged);
        }
        PlanSelection::capture(plan)
    }

    fn parse_plan_id(plan_id: &str) -> Result<PlanId, TaskCommandError> {
        PlanId::new(plan_id).map_err(|_| TaskCommandError::InvalidPlanSelection)
    }

    fn continuation_route_required() -> TaskCommandError {
        TaskCommandError::RejectedBecause {
            reason: "the continuation command requires its input route".into(),
        }
    }
}

/// Supply the objective for a new goal; the owner selects replaced work when the command starts.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct NewGoal {
    objective: TaskObjective,
}

impl NewGoal {
    /// Validate the objective once without treating its text as a protocol discriminator.
    pub(crate) fn new(objective: String) -> Result<Self, TaskCommandError> {
        Ok(Self {
            objective: TaskObjective::try_from(objective)?,
        })
    }
    /// Get the original objective for task preparation.
    pub(crate) fn objective(&self) -> &str {
        &self.objective.0
    }
}

/// Supply a new planning objective independently of approval and execution decisions.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct NewPlan {
    objective: TaskObjective,
}

impl NewPlan {
    /// Validate a planning objective before admitting task preparation.
    pub(crate) fn new(objective: String) -> Result<Self, TaskCommandError> {
        Ok(Self {
            objective: TaskObjective::try_from(objective)?,
        })
    }

    /// Get the original objective for plan generation.
    pub(crate) fn objective(&self) -> &str {
        &self.objective.0
    }
}

/// Retain nonempty user intent without interpreting its content as a protocol discriminator.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
#[serde(try_from = "String")]
struct TaskObjective(String);

impl TaskObjective {
    fn validate(objective: &str) -> Result<(), TaskCommandError> {
        if objective.trim().is_empty() {
            return Err(TaskCommandError::InvalidObjective);
        }
        Ok(())
    }
}

impl TryFrom<String> for TaskObjective {
    type Error = TaskCommandError;
    /// Validate both incoming requests and persisted task objectives at their boundary.
    fn try_from(objective: String) -> Result<Self, Self::Error> {
        Self::validate(&objective)?;
        Ok(Self(objective))
    }
}

impl Serialize for TaskObjective {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.0)
    }
}

/// Check command authority against the task revision captured at admission.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(transparent)]
pub struct TaskSelection(pub(super) forge_exchange::input::SelectedTask);

impl TaskSelection {
    /// Capture an existing task's identity and mutation revision.
    pub(crate) fn capture(task: &Task) -> Self {
        Self(forge_exchange::input::SelectedTask {
            id: task.id.clone(),
            revision: task.revision.clone(),
        })
    }

    /// Get the selected task identity for history and scope checks.
    pub(crate) fn id(&self) -> &TaskId {
        &self.0.id
    }

    /// Get the selected task revision for atomic mutation guards.
    pub(crate) fn revision(&self) -> &TaskRevision {
        &self.0.revision
    }

    /// Reject absent, replaced, or revised task authority before starting effects.
    pub(crate) fn validate(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        Self::validate_selected(&self.0, current)
    }

    pub(super) fn validate_selected(
        selected: &forge_exchange::input::SelectedTask,
        current: Option<&Task>,
    ) -> Result<(), TaskCommandError> {
        match current {
            Some(task) if task.id == selected.id && task.revision == selected.revision => Ok(()),
            Some(_) => Err(TaskCommandError::Changed),
            None => Err(TaskCommandError::MissingTask),
        }
    }

    /// Reject an absent or replaced task while accepting revisions the same task made since capture.
    pub(crate) fn validate_identity(
        &self,
        current: Option<&Task>,
    ) -> Result<(), TaskCommandError> {
        match current {
            Some(task) if task.id == self.0.id => Ok(()),
            Some(_) => Err(TaskCommandError::Changed),
            None => Err(TaskCommandError::MissingTask),
        }
    }

    /// Require the captured task revision or the continued absence of a task.
    pub(super) fn validate_prior(
        prior: Option<&Self>,
        current: Option<&Task>,
    ) -> Result<(), TaskCommandError> {
        match prior {
            Some(prior) => prior.validate(current),
            None if current.is_none() => Ok(()),
            None => Err(TaskCommandError::Changed),
        }
    }
}

/// Commit automatic approval policy against its observed task revision.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct PlanAcceptancePolicy {
    /// Planning or executing task whose policy is being changed.
    pub(crate) target: TaskSelection,
    /// Whether eligible revisions may pass the normal approval gate automatically.
    pub(crate) enabled: bool,
}

/// Preserve the actual task postcondition independently of initial input scheduling or later work.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "disposition", rename_all = "snake_case")]
pub enum TaskCommandOutcome {
    /// The captured document mutation committed without executing the plan.
    PlanEdited {
        source: PlanSelection,
        task: Option<TaskSelection>,
        plan: Box<crate::session::planning::PlanRecord>,
    },
    /// Feedback committed while the task remained paused or needed no dispatch.
    PlanChangesRequested {
        source: PlanSelection,
        task: Option<TaskSelection>,
    },
    /// Resume prerequisites committed without requiring provider work.
    Resumed { task: TaskSelection },
    /// The selected plan or proposed revision was rejected and its restore journal settled.
    PlanCancelled {
        source: PlanSelection,
        task: Option<TaskSelection>,
    },
    /// Local check work was reserved without inventing a provider dispatch.
    ContinuationReserved { task: TaskSelection },
    /// The selected workflow still requires answers; the finite command has completed.
    WorkflowAwaitingInput {
        task: Option<TaskSelection>,
        question_set: PlanQuestionSetSelection,
    },
    /// The captured workflow continuation was dispatched without waiting for its answer.
    Continued {
        task: Option<TaskSelection>,
        input: super::InputId,
        scope: crate::session::provider::InvocationScope,
        binding: forge_provider_api::BindingId,
    },
    /// Execution policy changed without requiring a fresh provider input.
    ExecutionUpdated {
        task: TaskSelection,
        source: PlanSelection,
    },
    /// Required revision-scoped questions committed without approving or dispatching execution.
    AwaitingInput {
        task: Option<TaskSelection>,
        source: PlanSelection,
        question_set: PlanQuestionSetSelection,
    },
    /// The task owns the selected plan without claiming a new model invocation was dispatched.
    Attached { task: TaskSelection, plan: PlanId },
    /// Initial input handoff was confirmed for the committed task; later workflow revisions may have advanced.
    Started {
        task: TaskSelection,
        input: crate::session::tasks::TaskInputId,
        scope: crate::session::provider::InvocationScope,
        binding: forge_provider_api::BindingId,
    },
    /// The task committed while another turn ran. That turn kept running, and the task's entry
    /// runs as the next turn once it ends.
    Scheduled {
        task: TaskSelection,
        input: crate::session::tasks::TaskInputId,
    },
    /// Active task work settled and the selected task is now paused.
    Paused { task: TaskSelection },
    /// Task authority was removed; historical records remain available.
    Cleared { task: TaskId },
    /// The selected terminal task needed no further pause or native collection.
    Unchanged { task: TaskSelection },
    /// Automatic acceptance policy committed without starting execution in this command.
    AutoAcceptChanged { task: TaskSelection, enabled: bool },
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

/// Preserve only domain facts committed before synchronization or initial input handoff completes.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(from = "StoredTaskCheckpoint", into = "StoredTaskCheckpoint")]
pub enum TaskCommandCheckpoint {
    /// A workflow input committed under captured authority before its handoff was confirmed.
    WorkflowInputPending {
        task: Option<TaskSelection>,
        input: super::InputId,
    },
    /// A finite control mutation committed; its input scheduling result is observed separately.
    Control { outcome: Box<TaskCommandOutcome> },
    /// A new task and its original input identity committed before any dispatch claim was made.
    InputPending {
        task: TaskSelection,
        input: crate::session::tasks::TaskInputId,
    },
}

impl TaskCommandCheckpoint {
    /// Get the selected task where its authority must still be validated before another effect.
    pub(crate) fn task(&self) -> Option<&TaskSelection> {
        match self {
            Self::WorkflowInputPending { task, .. } => task.as_ref(),
            Self::InputPending { task, .. } => Some(task),
            Self::Control { outcome } => match outcome.as_ref() {
                TaskCommandOutcome::PlanEdited { task, .. }
                | TaskCommandOutcome::PlanChangesRequested { task, .. }
                | TaskCommandOutcome::PlanCancelled { task, .. }
                | TaskCommandOutcome::AwaitingInput { task, .. }
                | TaskCommandOutcome::Continued { task, .. }
                | TaskCommandOutcome::WorkflowAwaitingInput { task, .. } => task.as_ref(),
                TaskCommandOutcome::Resumed { task }
                | TaskCommandOutcome::ContinuationReserved { task }
                | TaskCommandOutcome::ExecutionUpdated { task, .. }
                | TaskCommandOutcome::Started { task, .. }
                | TaskCommandOutcome::Scheduled { task, .. }
                | TaskCommandOutcome::Attached { task, .. }
                | TaskCommandOutcome::Paused { task }
                | TaskCommandOutcome::Unchanged { task }
                | TaskCommandOutcome::AutoAcceptChanged { task, .. } => Some(task),
                TaskCommandOutcome::Cleared { .. } => None,
            },
        }
    }
}

impl From<StoredTaskCheckpoint> for TaskCommandCheckpoint {
    /// Convert earlier control-only checkpoints explicitly at the persistence boundary.
    fn from(stored: StoredTaskCheckpoint) -> Self {
        match stored {
            StoredTaskCheckpoint::Legacy(outcome)
            | StoredTaskCheckpoint::Current(TaskCheckpointRecord::Control { outcome }) => {
                Self::Control { outcome }
            }
            StoredTaskCheckpoint::Current(TaskCheckpointRecord::WorkflowInputPending {
                task,
                input,
            }) => Self::WorkflowInputPending { task, input },
            StoredTaskCheckpoint::Current(TaskCheckpointRecord::InputPending { task, input }) => {
                Self::InputPending { task, input }
            }
        }
    }
}

impl From<TaskCommandCheckpoint> for StoredTaskCheckpoint {
    /// Persist only the current tagged checkpoint representation.
    fn from(checkpoint: TaskCommandCheckpoint) -> Self {
        Self::Current(match checkpoint {
            TaskCommandCheckpoint::Control { outcome } => TaskCheckpointRecord::Control { outcome },
            TaskCommandCheckpoint::WorkflowInputPending { task, input } => {
                TaskCheckpointRecord::WorkflowInputPending { task, input }
            }
            TaskCommandCheckpoint::InputPending { task, input } => {
                TaskCheckpointRecord::InputPending { task, input }
            }
        })
    }
}

impl TaskCommandError {
    /// Classify an error from a task commit.
    ///
    /// A typed failure keeps its identity and a storage failure leaves task state uncertified.
    /// Any other cause is a domain rule that refused this command while storage stayed healthy,
    /// so it rejects only this command instead of closing the session's command queue.
    pub(crate) fn from_commit_error(error: crate::error::HarnessError) -> Self {
        match error.into_kind() {
            crate::error::HarnessError::TaskCommandError(failure) => *failure,
            error if crate::session::storage_failure(&error) => Self::StateUnavailable,
            error => Self::RejectedBecause {
                reason: format!("{error:#}"),
            },
        }
    }

    /// Report the underlying cause of a rejected task operation, preserving stale plan paths.
    pub(crate) fn rejected_with_cause(error: &crate::error::HarnessError) -> Self {
        if let crate::error::HarnessError::TaskCommandError(refused) = error.kind()
            && let Self::CommandRejected { .. } = refused.as_ref()
        {
            return refused.as_ref().clone();
        }
        Self::CommandRejected {
            reason: format!("{error:#}"),
            stale_paths: Vec::new(),
        }
    }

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

/// Describe failure after task state has already committed; none of these outcomes authorizes replay.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "failure", rename_all = "snake_case")]
pub enum TaskSynchronizationError {
    /// Explicit Stop retired this task command's pending provider handoff.
    #[error("Stop retired the committed task's pending input")]
    Stopped,
    /// Task/input authority or compatibility resources prevented initial delivery after task commit.
    #[error("initial task input could not be prepared for dispatch")]
    #[serde(rename = "input_preparation_unavailable")]
    InputUnavailable,
    /// The provider worker ended before it confirmed the task input's dispatch, so the input is never resent.
    #[error("the provider did not confirm it received the task input")]
    #[serde(rename = "dispatch_lost")]
    SendUnconfirmed,
    /// The turn carrying the task input failed before its handoff began, so the provider never
    /// received the input; `cause` is that turn's failure.
    #[error("the task's turn failed before its input was sent: {cause}")]
    #[serde(rename = "dispatch_refused")]
    InputSendRefused { cause: String },
    /// Host restart ended observation after the task checkpoint committed.
    #[error("synchronization was interrupted by a host restart")]
    Interrupted,
    /// Later task authority cannot be certified as the committed postcondition.
    #[error("the task changed while its committed transition was synchronizing")]
    TargetChanged,
    /// The committed postcondition could not be read for final validation.
    #[error("committed task state is unavailable for synchronization validation")]
    StateUnavailable,
}

#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum StoredTaskCheckpoint {
    Current(TaskCheckpointRecord),
    Legacy(Box<TaskCommandOutcome>),
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "stage", rename_all = "snake_case")]
enum TaskCheckpointRecord {
    WorkflowInputPending {
        task: Option<TaskSelection>,
        input: super::InputId,
    },
    Control {
        outcome: Box<TaskCommandOutcome>,
    },
    InputPending {
        task: TaskSelection,
        input: crate::session::tasks::TaskInputId,
    },
}
