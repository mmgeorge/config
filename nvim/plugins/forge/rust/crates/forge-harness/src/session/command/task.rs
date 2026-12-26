//! Capture task intent independently of transport aliases and native execution state.

use serde::{Deserialize, Serialize};

use super::{
    PlanEdit, PlanExecutionSelection, PlanId, PlanQuestionSetSelection, PlanSelection,
    TaskCommandError, TaskSelection,
};
use crate::plan::PlanRecord;
use crate::session::tasks::command::{PlanReviewRequest, ResumeRequest, SessionAction};
use crate::task::{Task, TaskId};

/// Manage the session task through the same FIFO as input and configuration.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum TaskCommand {
    /// Replace current task work and confirm initial goal-input dispatch, not goal completion.
    StartGoal(NewTask),
    /// Replace task work and dispatch plan generation; approval and plan completion happen later.
    StartPlan(NewTask),
    /// Attach the captured saved plan; dispatch only if its state requires model work.
    /// Reattaching the current plan preserves its task, questions, and already-owned work.
    AttachPlan(PlanSelection),
    /// Fork the captured working plan into a new lineage and dispatch its initial planning input.
    ForkPlan(PlanSelection),
    /// Approve the captured revision or commit its required questions before releasing the FIFO.
    ExecutePlan(PlanExecutionSelection),
    /// Resume the captured paused task after validating its required decisions.
    Resume(TaskResumeRequest),
    /// Commit a direct revision-checked plan-document edit.
    EditPlan(PlanEdit),
    /// Revise the captured plan from explicit user feedback.
    RequestPlanChanges(PlanReviewSelection),
    /// Reject only the captured plan or proposed revision.
    CancelPlan(PlanReviewSelection),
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
            Self::StartGoal(_) | Self::StartPlan(_) | Self::AttachPlan(_) | Self::ForkPlan(_) => {
                None
            }
            Self::ExecutePlan(selection) => selection.prior(),
            Self::Resume(request) => Some(request.target()),
            Self::EditPlan(edit) => edit.prior(),
            Self::RequestPlanChanges(review) | Self::CancelPlan(review) => review.prior(),
            Self::Pause(target) | Self::Clear(target) => Some(target),
            Self::SetAutoAccept(policy) => Some(&policy.target),
        }
    }

    /// Pause, clear, resume and policy changes still apply after a turn advances.
    /// Other commands require the task revision the user selected.
    pub(crate) fn validate_target(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        let Some(target) = self.target() else {
            return Ok(());
        };
        match self {
            Self::Pause(_) | Self::Clear(_) | Self::Resume(_) | Self::SetAutoAccept(_) => {
                crate::task_selection::validate_id(target, current)
            }
            _ => crate::task_selection::validate(target, current),
        }
    }

    /// Get a bounded intent name without logging task objectives or plan contents.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::StartGoal(_) => "task.start_goal",
            Self::StartPlan(_) => "task.start_plan",
            Self::AttachPlan(_) => "task.attach_plan",
            Self::ForkPlan(_) => "task.fork_plan",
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

    /// Get a saved-plan source and the scope permitted by this command's semantics.
    pub(crate) fn plan_source(&self) -> Option<&PlanSelection> {
        match self {
            Self::AttachPlan(source) | Self::ForkPlan(source) => Some(source),
            Self::ExecutePlan(selection) => Some(selection.source()),
            Self::RequestPlanChanges(review) | Self::CancelPlan(review) => Some(review.source()),
            Self::Resume(_) => None,
            Self::EditPlan(edit) => Some(edit.source()),
            Self::StartGoal(_)
            | Self::StartPlan(_)
            | Self::Pause(_)
            | Self::Clear(_)
            | Self::SetAutoAccept(_) => None,
        }
    }

    /// Get the saved plan an action starts from.
    pub(crate) fn source_plan_id(action: &SessionAction) -> Option<&str> {
        match action {
            SessionAction::Attach { plan_id } | SessionAction::Fork { plan_id } => Some(plan_id),
            SessionAction::NewGoal { .. }
            | SessionAction::NewPlan { .. }
            | SessionAction::PlanAccept { .. }
            | SessionAction::Execute { .. }
            | SessionAction::Pause
            | SessionAction::Resume { .. }
            | SessionAction::Clear
            | SessionAction::RequestChanges { .. }
            | SessionAction::CancelPlan { .. } => None,
        }
    }

    /// Capture the current task and plan an action applies to.
    pub(crate) fn from_session_action(
        action: &SessionAction,
        current: Option<&Task>,
        source_plan: Option<&PlanRecord>,
    ) -> Result<Self, TaskCommandError> {
        let plan = || source_plan.ok_or(TaskCommandError::PlanMissing);
        let task = || current.ok_or(TaskCommandError::MissingTask);
        Ok(match action {
            SessionAction::NewGoal { text } => Self::StartGoal(NewTask::new(text.clone())?),
            SessionAction::NewPlan { text } => Self::StartPlan(NewTask::new(text.clone())?),
            SessionAction::Attach { plan_id } => {
                Self::AttachPlan(Self::capture_plan(plan_id, source_plan)?)
            }
            SessionAction::Fork { plan_id } => {
                Self::ForkPlan(Self::capture_plan(plan_id, source_plan)?)
            }
            SessionAction::Execute { selection } => Self::ExecutePlan(
                PlanExecutionSelection::capture(plan()?, current, selection.clone())?,
            ),
            SessionAction::Resume { request } => {
                Self::Resume(TaskResumeRequest::capture(task()?, request)?)
            }
            SessionAction::RequestChanges { review } => Self::RequestPlanChanges(
                PlanReviewSelection::capture_revision(plan()?, current, review)?,
            ),
            SessionAction::CancelPlan { review } => {
                Self::CancelPlan(PlanReviewSelection::capture(plan()?, current, review)?)
            }
            SessionAction::Pause => Self::Pause(task()?.selection()),
            SessionAction::Clear => Self::Clear(task()?.selection()),
            SessionAction::PlanAccept { enabled } => Self::SetAutoAccept(PlanAcceptancePolicy {
                target: task()?.selection(),
                enabled: *enabled,
            }),
        })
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
}

/// Supply the objective for a new goal or plan.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct NewTask(String);

impl NewTask {
    /// Validate the objective once without treating its text as a protocol discriminator.
    pub(crate) fn new(objective: String) -> Result<Self, TaskCommandError> {
        Self::validate(&objective)?;
        Ok(Self(objective))
    }
    /// Get the original objective.
    pub(crate) fn objective(&self) -> &str {
        &self.0
    }

    fn validate(objective: &str) -> Result<(), TaskCommandError> {
        if objective.trim().is_empty() {
            return Err(TaskCommandError::InvalidObjective);
        }
        Ok(())
    }
}

/// Commit automatic approval policy against its observed task revision.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct PlanAcceptancePolicy {
    /// Planning or executing task whose policy is being changed.
    pub(crate) target: TaskSelection,
    /// Whether eligible revisions may pass the normal approval gate automatically.
    pub(crate) enabled: bool,
}

/// Preserve the actual task postcondition independently of initial input scheduling or later work.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "disposition", rename_all = "snake_case")]
pub(crate) enum TaskCommandOutcome {
    /// The captured document mutation committed without executing the plan.
    PlanEdited {
        source: PlanSelection,
        task: Option<TaskSelection>,
        plan: Box<crate::plan::PlanRecord>,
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
        input: crate::task::TaskInputId,
        scope: crate::session::provider::InvocationScope,
        binding: forge_provider_api::BindingId,
    },
    /// The task committed while another turn ran. That turn kept running, and the task's entry
    /// runs as the next turn once it ends.
    Scheduled {
        task: TaskSelection,
        input: crate::task::TaskInputId,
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

/// Keep the saved result or the input that still needs to reach the provider.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "stage", rename_all = "snake_case")]
pub(crate) enum TaskCommandCheckpoint {
    /// The command finished without a new provider input.
    #[serde(rename = "control")]
    Finished { outcome: Box<TaskCommandOutcome> },
    /// The task is waiting for its opening input to reach the provider.
    InputPending {
        task: TaskSelection,
        input: crate::task::TaskInputId,
    },
}

impl TaskCommandCheckpoint {
    /// Finish the command with a result that needs no new provider input.
    pub(crate) fn finished(outcome: TaskCommandOutcome) -> Self {
        Self::Finished {
            outcome: Box::new(outcome),
        }
    }
}

/// Keep the selected task and the text that should resume it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct TaskResumeRequest {
    target: TaskSelection,
    pub(in crate::session) message: Option<String>,
}

impl TaskResumeRequest {
    /// Bind the resume request to the current task revision.
    pub(crate) fn capture(task: &Task, request: &ResumeRequest) -> Result<Self, TaskCommandError> {
        if request
            .message
            .as_ref()
            .is_some_and(|text| text.trim().is_empty())
        {
            return Err(TaskCommandError::InvalidObjective);
        }
        Ok(Self {
            target: task.selection(),
            message: request.message.clone(),
        })
    }
    /// Get the exact task revision selected before queue admission.
    pub(crate) fn target(&self) -> &TaskSelection {
        &self.target
    }
}

/// Keep the exact saved plan, task selection, and feedback for a review decision.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PlanReviewSelection {
    source: PlanSelection,
    prior: Option<TaskSelection>,
    request: PlanReviewRequest,
}

impl PlanReviewSelection {
    /// Capture the exact reviewed artifact, task authority, and caller feedback.
    ///
    /// A request carrying no overall comment, no inline comment, and no review edit is
    /// refused here, before any command record exists, because the planner would receive
    /// nothing to revise and could only end its turns without a submission.
    fn capture_revision(
        plan: &PlanRecord,
        current: Option<&Task>,
        request: &PlanReviewRequest,
    ) -> Result<Self, TaskCommandError> {
        let commented = request
            .comment
            .as_deref()
            .is_some_and(|comment| !comment.trim().is_empty());
        if !commented && request.annotations.is_empty() && plan.manual_changes.is_empty() {
            return Err(TaskCommandError::EmptyRevisionRequest);
        }
        Self::capture(plan, current, request)
    }

    /// Capture the source and original caller payload without requiring an executable plan.
    fn capture(
        plan: &PlanRecord,
        current: Option<&Task>,
        request: &PlanReviewRequest,
    ) -> Result<Self, TaskCommandError> {
        if request.metadata != Default::default() || !request.attachments.is_empty() {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        let source = PlanSelection::capture(plan)?;
        if request
            .plan_id
            .as_deref()
            .is_some_and(|id| id != source.id().as_str())
            || request.annotations.iter().any(|annotation| {
                annotation.start_line == 0
                    || annotation.start_line > annotation.end_line
                    || annotation.body.trim().is_empty()
            })
            || request
                .saved_source_digest
                .as_ref()
                .is_some_and(|digest| digest.trim().is_empty())
        {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        if let Some(digest) = &request.digest
            && source.review_digest() != Some(digest.as_str())
        {
            return Err(TaskCommandError::PlanChanged);
        }
        Ok(Self {
            source,
            prior: current.map(Task::selection),
            request: request.clone(),
        })
    }
    /// Get exact saved-plan content and review authority.
    pub(crate) fn source(&self) -> &PlanSelection {
        &self.source
    }
    /// Get task authority captured alongside the saved plan.
    pub(crate) fn prior(&self) -> Option<&TaskSelection> {
        self.prior.as_ref()
    }
    /// Require the same task selection before applying the review decision.
    pub(crate) fn validate_target(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        crate::task_selection::validate_prior(self.prior.as_ref(), current)
    }

    /// Name the captured plan and digest, even when the request left them to the current plan.
    pub(crate) fn normalized_request(&self) -> PlanReviewRequest {
        PlanReviewRequest {
            plan_id: Some(self.source.id().as_str().into()),
            digest: self.source.review_digest().map(str::to_owned),
            ..self.request.clone()
        }
    }
}

/// Describe failure after task state has already committed; none of these outcomes authorizes replay.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "failure", rename_all = "snake_case")]
pub(crate) enum TaskSynchronizationError {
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
    /// Later task authority cannot be certified as the committed postcondition.
    #[error("the task changed while its committed transition was synchronizing")]
    TargetChanged,
    /// The committed postcondition could not be read for final validation.
    #[error("committed task state is unavailable for synchronization validation")]
    StateUnavailable,
}
