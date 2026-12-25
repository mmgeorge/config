//! Capture task intent independently of transport aliases and native execution state.

use serde::{Deserialize, Serialize};

use super::{
    Command, PlanEdit, PlanExecutionSelection, PlanId, PlanQuestionSetSelection,
    PlanRevisionSelection, PlanSelection, PlanSourceGuard, TaskCommandError, TaskSelection,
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
    /// Replan the captured historical revision in the same workspace and dispatch its initial input.
    Replan(PlanRevisionSelection),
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
            Self::StartGoal(_)
            | Self::StartPlan(_)
            | Self::AttachPlan(_)
            | Self::ForkPlan(_)
            | Self::Replan(_) => None,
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

    /// Check that the result matches the original command and selected task or plan.
    pub(crate) fn accepts_outcome(&self, outcome: &TaskCommandOutcome) -> bool {
        use TaskCommandOutcome as Outcome;
        match (self, outcome) {
            (Self::EditPlan(edit), Outcome::PlanEdited { source, .. }) => edit.source().id() == source.id(),
            (Self::RequestPlanChanges(request), Outcome::PlanChangesRequested { source, .. }) => {
                request.source().id() == source.id()
            }
            (Self::CancelPlan(request), Outcome::PlanCancelled { source, .. }) => {
                request.source().id() == source.id()
            }
            (Self::ExecutePlan(selection), Outcome::ExecutionUpdated { source, .. }
                | Outcome::AwaitingInput { source, .. }) => selection.source().id() == source.id(),
            (Self::Resume(request), Outcome::Resumed { task }) => request.target().id == task.id,
            (Self::AttachPlan(source), Outcome::Attached { plan, .. }) => source.id() == plan,
            (Self::Pause(target), Outcome::Paused { task } | Outcome::Unchanged { task }) => {
                target.id == task.id
            }
            (Self::Clear(target), Outcome::Cleared { task }) => &target.id == task,
            (Self::SetAutoAccept(policy), Outcome::AutoAcceptChanged { task, enabled }) => {
                policy.target.id == task.id && policy.enabled == *enabled
            }
            (
                Self::StartGoal(_) | Self::StartPlan(_) | Self::AttachPlan(_)
                    | Self::ForkPlan(_) | Self::Replan(_),
                Outcome::Scheduled { .. } | Outcome::Started { .. },
            ) => true,
            (
                Self::ExecutePlan(_) | Self::Resume(_) | Self::RequestPlanChanges(_),
                Outcome::Started { .. },
            ) => true,
            _ => false,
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
            Self::RequestPlanChanges(review) | Self::CancelPlan(review) => {
                Some(PlanSourceGuard::Working(review.source().clone()))
            }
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
        kind: crate::task::TaskKind,
        source: Option<&PlanSourceGuard>,
    ) -> bool {
        let matches_kind = match self {
            Self::StartGoal(_) => kind == crate::task::TaskKind::Goal,
            Self::StartPlan(_) | Self::AttachPlan(_) | Self::ForkPlan(_) | Self::Replan(_) => {
                kind == crate::task::TaskKind::Plan
            }
            Self::ExecutePlan(_) | Self::RequestPlanChanges(_) => matches!(
                kind,
                crate::task::TaskKind::Plan | crate::task::TaskKind::Implement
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
            | SessionAction::Continue { .. }
            | SessionAction::RequestChanges { .. }
            | SessionAction::CancelPlan { .. } => None,
        }
    }

    /// Reuse the selected task and plan when a client retries the same command.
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
            SessionAction::NewGoal { text } => Self::StartGoal(NewTask::new(text.clone())?),
            SessionAction::NewPlan { text } => Self::StartPlan(NewTask::new(text.clone())?),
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
                Self::RequestPlanChanges(PlanReviewSelection::capture_revision(plan()?, current, review)?)
            }
            SessionAction::CancelPlan { review } => {
                Self::CancelPlan(PlanReviewSelection::capture(plan()?, current, review)?)
            }
            SessionAction::Pause => Self::Pause(task()?.selection()),
            SessionAction::Clear => Self::Clear(task()?.selection()),
            SessionAction::PlanAccept { enabled } => Self::SetAutoAccept(PlanAcceptancePolicy {
                target: task()?.selection(),
                enabled: *enabled,
            }),
            SessionAction::Continue { .. } => {
                return Err(Self::use_question_command());
            }
        })
    }

    fn matches_session_action(&self, action: &SessionAction) -> bool {
        match (action, self) {
            (SessionAction::NewGoal { text }, Self::StartGoal(task))
            | (SessionAction::NewPlan { text }, Self::StartPlan(task)) => {
                task.objective() == text.as_str()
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
            (SessionAction::RequestChanges { review }, Self::RequestPlanChanges(prior))
            | (SessionAction::CancelPlan { review }, Self::CancelPlan(prior)) => {
                prior.matches_request(review)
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
                NewTask::validate(text).err()
            }
            SessionAction::Attach { plan_id }
            | SessionAction::Fork { plan_id }
            | SessionAction::Replan { plan_id, .. } => Self::parse_plan_id(plan_id).err(),
            SessionAction::Continue { .. } => Some(Self::use_question_command()),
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

    fn use_question_command() -> TaskCommandError {
        TaskCommandError::RejectedBecause {
            reason: "use the question command to submit answers".into(),
        }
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
pub enum TaskCommandOutcome {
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
pub enum TaskCommandCheckpoint {
    /// The resumed workflow has saved an input for the provider.
    WorkflowInputPending {
        task: Option<TaskSelection>,
        input: super::InputId,
    },
    /// The command finished without a new provider input.
    #[serde(rename = "control")]
    Finished { outcome: Box<TaskCommandOutcome> },
    /// The task is waiting for its opening input to reach the provider.
    InputPending {
        task: TaskSelection,
        input: crate::task::TaskInputId,
    },
}

/// Keep the selected task and the text that should resume it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct TaskResumeRequest {
    target: TaskSelection,
    pub(in crate::session) message: Option<String>,
    pub(in crate::session) extra_message: Option<String>,
}

impl TaskResumeRequest {
    /// Bind the resume request to the current task revision.
    pub(crate) fn capture(
        task: &Task,
        request: &ResumeRequest,
    ) -> Result<Self, TaskCommandError> {
        if request.lifecycle.is_some() || !request.metadata.is_empty() {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        if request
            .message
            .iter()
            .chain(request.extra_message.iter())
            .any(|text| text.trim().is_empty())
        {
            return Err(TaskCommandError::InvalidObjective);
        }
        Ok(Self {
            target: task.selection(),
            message: request.message.clone(),
            extra_message: request.extra_message.clone(),
        })
    }
    /// Get the exact task revision selected before queue admission.
    pub(crate) fn target(&self) -> &TaskSelection {
        &self.target
    }

    /// Match a retry's original intent without recapturing the current task.
    pub(crate) fn matches_request(&self, request: &ResumeRequest) -> bool {
        request.lifecycle.is_none()
            && request.metadata.is_empty()
            && self.message == request.message
            && self.extra_message == request.extra_message
    }
}

/// Keep the exact saved plan, task selection, and feedback for a review decision.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PlanReviewSelection {
    source: PlanSelection,
    prior: Option<TaskSelection>,
    request: ReviewFeedback,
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
        if !request.metadata.is_empty() || !request.attachments.is_empty() {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        let source = PlanSelection::capture(plan)?;
        if request
            .plan_id
            .as_deref()
            .is_some_and(|id| id != "last" && id != source.id().as_str())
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
            request: ReviewFeedback {
                plan_id: request.plan_id.clone(),
                digest: request.digest.clone(),
                saved_source_digest: request.saved_source_digest.clone(),
                approval_mode: request.approval_mode,
                comment: request.comment.clone(),
                annotations: request.annotations.clone(),
            },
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
    /// Get original caller feedback for immutable retry normalization.
    pub(crate) fn request(&self) -> PlanReviewRequest {
        PlanReviewRequest {
            plan_id: self.request.plan_id.clone(),
            digest: self.request.digest.clone(),
            saved_source_digest: self.request.saved_source_digest.clone(),
            approval_mode: self.request.approval_mode,
            comment: self.request.comment.clone(),
            attachments: Vec::new(),
            annotations: self.request.annotations.clone(),
            metadata: Default::default(),
        }
    }

    /// Get normalized feedback for existing domain preparation without mutable source lookup.
    pub(crate) fn normalized_request(&self) -> PlanReviewRequest {
        PlanReviewRequest {
            plan_id: Some(self.source.id().as_str().into()),
            digest: self.source.review_digest().map(str::to_owned),
            saved_source_digest: self.request.saved_source_digest.clone(),
            approval_mode: self.request.approval_mode,
            comment: self.request.comment.clone(),
            attachments: Vec::new(),
            annotations: self.request.annotations.clone(),
            metadata: Default::default(),
        }
    }
    /// Match identified retry intent without consulting current plan or task state.
    pub(crate) fn matches_request(&self, request: &PlanReviewRequest) -> bool {
        request.metadata.is_empty()
            && request.attachments.is_empty()
            && self.request
                == ReviewFeedback {
                    plan_id: request.plan_id.clone(),
                    digest: request.digest.clone(),
                    saved_source_digest: request.saved_source_digest.clone(),
                    approval_mode: request.approval_mode,
                    comment: request.comment.clone(),
                    annotations: request.annotations.clone(),
                }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct ReviewFeedback {
    plan_id: Option<String>,
    digest: Option<String>,
    saved_source_digest: Option<String>,
    approval_mode: Option<crate::session::ApprovalMode>,
    comment: Option<String>,
    annotations: Vec<crate::plan::PlanAnnotationInput>,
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
    /// Later task authority cannot be certified as the committed postcondition.
    #[error("the task changed while its committed transition was synchronizing")]
    TargetChanged,
    /// The committed postcondition could not be read for final validation.
    #[error("committed task state is unavailable for synchronization validation")]
    StateUnavailable,
}

