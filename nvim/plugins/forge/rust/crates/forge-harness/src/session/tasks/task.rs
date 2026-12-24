use std::sync::Arc;

use super::TaskStatus;
use super::state::{SuspensionReason, TaskPhase, snapshot_status, suspension_reason};
use crate::error::{Context, Result, ensure};
use crate::session::continuation::ContinuationBudget;
use crate::session::goals::GoalState;
use crate::session::planning::{
    PlanExecutionRecord, PlanExecutionState, PlanPrompt, PlanRecord, PlanState,
};
use forge_provider_api::forge::TurnInput;
use serde::{Deserialize, Serialize};

pub use forge_exchange::task::{
    TaskId, TaskInputId, TaskInputIdentityError, TaskOutcome, TaskOutcomeState, TaskRevision,
    TaskTurnId,
};

/// Carries the only selected workflow in a session. Transcript entries do not own this state.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct TaskSnapshot {
    pub id: TaskId,
    pub revision: TaskRevision,
    /// Fence turn accounting across user control and explicit recovery, but not phase handoffs.
    #[serde(rename = "observation_revision")]
    pub(crate) turn_revision: TaskRevision,
    /// Accept complete plan submissions until the user disables this task policy.
    pub auto_accept_plan: bool,
    /// Preserve execution choices independently of automatic acceptance.
    pub plan_execution: Option<PlanExecutionChoice>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub entry: Option<TaskEntry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub turn: Option<TaskTurn>,
    /// Deduplicate model observations independently of local-work reservation source turns.
    #[serde(rename = "observed_turn")]
    pub last_recorded_turn: Option<TaskTurnId>,
    /// Accumulate the current exchange's progress until its close spends the allowance.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) exchange_progress: Option<super::close::TaskExchangeProgress>,
    /// Bind automatic approval to the exchange and submitted plan digest.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) submitted_approval: Option<SubmittedApproval>,
    #[serde(flatten)]
    pub workflow: WorkflowSnapshot,
}

/// Identify the exact submission approved during an open planning exchange.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct SubmittedApproval {
    pub(crate) scope: crate::session::provider::InvocationScope,
    pub(crate) digest: String,
}

/// Share a validated task snapshot and replace it only after validating edits.
#[derive(Clone, Debug, Deserialize)]
#[serde(try_from = "StoredTask")]
pub struct Task {
    snapshot: Arc<TaskSnapshot>,
}

/// Validate the persisted lifecycle summary against its complete phase payload.
#[derive(Deserialize)]
struct StoredTask {
    #[serde(flatten)]
    draft: TaskSnapshot,
    phase: super::TaskPhase,
    status: super::TaskStatus,
}

impl TryFrom<StoredTask> for Task {
    type Error = crate::error::HarnessError;

    fn try_from(stored: StoredTask) -> Result<Self> {
        let StoredTask {
            draft,
            phase,
            status,
        } = stored;
        let task = Self::try_from(draft)?;
        crate::error::ensure!(
            task.phase() == phase && task.status() == status,
            "persisted task phase or lifecycle contradicts its workflow payload"
        );
        Ok(task)
    }
}

impl Task {
    /// Check that the task, active turn and goal stayed unchanged during provider work.
    pub(in crate::session) fn matches_snapshot(current: Option<&Self>, expected: Option<&Self>) -> bool {
        match (current, expected) {
            (None, None) => true,
            (Some(current), Some(expected)) => {
                current.id == expected.id
                    && current.revision == expected.revision
                    && current.turn_revision == expected.turn_revision
                    && current.entry_accepted() == expected.entry_accepted()
                    && current.same_contract(expected)
            }
            _ => false,
        }
    }

    /// Create a goal with its own stable identity and continuation allowance.
    pub fn goal(objective: String, continuation: ContinuationBudget, now_ms: i64) -> Self {
        Self {
            snapshot: Arc::new(TaskSnapshot::goal(objective, continuation, now_ms)),
        }
    }

    /// Create a planning task around its canonical artifact.
    pub fn plan(artifact: PlanRecord, now_ms: i64) -> Result<Self> {
        Self::try_from(TaskSnapshot::plan(artifact, now_ms))
    }

    /// Create an execution task bound to an accepted artifact revision.
    pub fn execute(
        title: String,
        record: PlanExecutionRecord,
        continuation: ContinuationBudget,
        now_ms: i64,
    ) -> Result<Self> {
        Self::try_from(TaskSnapshot::execute(title, record, continuation, now_ms))
    }

    /// Get the plan selected for drafting or implementation.
    pub(crate) fn plan_id(&self) -> Option<&str> {
        match &self.workflow {
            WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id.as_str()),
            WorkflowSnapshot::Implement { execution } => Some(execution.record.plan_id.as_str()),
            WorkflowSnapshot::Goal { .. } => None,
        }
    }

    /// Get the phase preserved by active, suspended, and finished tasks.
    pub fn phase(&self) -> TaskPhase {
        match &self.snapshot.workflow {
            WorkflowSnapshot::Plan { plan } if plan.artifact.state == PlanState::AwaitingReview => {
                TaskPhase::Review
            }
            WorkflowSnapshot::Plan { .. } => TaskPhase::Draft,
            WorkflowSnapshot::Implement { .. } => TaskPhase::Implement,
            WorkflowSnapshot::Goal { .. } => TaskPhase::Work,
        }
    }

    /// Get the lifecycle condition from the canonical state.
    pub fn status(&self) -> TaskStatus {
        self.snapshot.status()
    }

    /// Explain why a blocked Goal or Execute task stopped continuing, for its status row.
    ///
    /// A goal keeps the model's report of its block; an execution's transcript row alone
    /// quotes that report, so its status names the block without the model's words.
    pub(crate) fn blocked_cause(&self) -> Option<String> {
        if self.status() != TaskStatus::Blocked {
            return None;
        }
        let reported = match &self.snapshot.workflow {
            WorkflowSnapshot::Goal { goal } => goal.reported_status.as_deref(),
            WorkflowSnapshot::Implement { .. } => None,
            WorkflowSnapshot::Plan { .. } => return None,
        };
        suspension_reason(&self.snapshot.workflow, TaskStatus::Blocked).blocked_cause(reported)
    }

    /// Get the task's initial or resumed instruction while it waits to be sent.
    pub(crate) fn pending_entry(&self) -> Option<&TaskEntry> {
        self.entry
            .as_ref()
            .filter(|entry| entry.status == TaskInputStatus::Pending)
    }

    /// Check that new work has an initial input or an existing plan waiting for the user.
    pub(in crate::session) fn validate_start(&self) -> std::result::Result<(), crate::session::command::TaskCommandError> {
        use crate::session::command::{PlanId, TaskCommandError};
        if self.status().terminal() {
            return Err(TaskCommandError::CommandUnavailable);
        }
        if self.status().can_request_turn() && self.pending_entry().is_some() {
            return Ok(());
        }
        let plan = self.plan_awaiting_decision().ok_or(TaskCommandError::CommandUnavailable)?;
        PlanId::new(plan.id.clone()).map_err(|_| TaskCommandError::InvalidPlanSelection)?;
        Ok(())
    }

    /// Get a plan waiting for review or answers without a scheduled entry.
    pub(super) fn plan_awaiting_decision(&self) -> Option<&PlanRecord> {
        if self.entry.is_some() || self.status().can_request_turn() {
            return None;
        }
        match &self.workflow {
            WorkflowSnapshot::Plan { plan }
                if matches!(plan.artifact.state, PlanState::AwaitingInput | PlanState::AwaitingReview) =>
            {
                Some(&plan.artifact)
            }
            _ => None,
        }
    }

    /// Get a continuation waiting to be sent and the turn that requested it.
    pub(crate) fn pending_continuation(&self) -> Option<(&TaskTurnId, &TaskContinuation)> {
        let turn = self.turn.as_ref()?;
        let continuation = turn
            .continuation
            .as_ref()
            .filter(|input| input.status == TaskInputStatus::Pending)?;
        Some((&turn.id, continuation))
    }

    /// Create an owned adapter draft; edits cannot affect committed state.
    pub(crate) fn draft(&self) -> TaskSnapshot {
        (*self.snapshot).clone()
    }

    /// Check whether this task has progress to settle at the exchange's close.
    pub(crate) fn owns_exchange_progress(&self, exchange_id: &str) -> bool {
        let task = self.snapshot.as_ref();
        task.exchange_progress
            .as_ref()
            .is_some_and(|progress| progress.belongs_to(task, exchange_id))
    }

    /// Check whether closing this exchange must settle the task's answer gate.
    pub(crate) fn owns_question_gate(&self, exchange_id: &str) -> bool {
        self.exchange_progress.as_ref().is_some_and(|progress| {
            progress.belongs_to(self, exchange_id) && progress.waits_for_required_answer()
        })
    }

    /// Take the snapshot for edits, cloning it if another reader still holds it.
    pub(super) fn into_snapshot(self) -> TaskSnapshot {
        Arc::unwrap_or_clone(self.snapshot)
    }

    /// Validate a complete candidate before replacing the current task value.
    pub(crate) fn edit<Output>(
        &mut self,
        edit: impl FnOnce(&mut TaskSnapshot) -> Result<Output>,
    ) -> Result<Output> {
        let mut draft = self.draft();
        let output = edit(&mut draft)?;
        *self = Self::try_from(draft)?;
        Ok(output)
    }

    /// Update the task and renew its revision when the contract changes.
    pub(super) fn update<Output>(
        &mut self,
        now_ms: i64,
        edit: impl FnOnce(&mut TaskSnapshot) -> Result<Output>,
    ) -> Result<Output> {
        let mut draft = self.draft();
        let output = edit(&mut draft)?;
        draft.record_update(self, now_ms);
        *self = Self::try_from(draft)?;
        Ok(output)
    }

    /// Renew control admission while retaining stable task identity and phase.
    pub fn renew(&mut self, now_ms: i64) {
        Arc::make_mut(&mut self.snapshot).renew(now_ms);
    }

    /// Pause this task and invalidate pending work from its previous revision.
    pub(crate) fn pause(&mut self, now_ms: i64) -> Result<()> {
        ensure!(!self.status().terminal(), "cannot pause a terminal task");
        self.edit(|task| {
            match &mut task.workflow {
                WorkflowSnapshot::Goal { goal } => goal.state = GoalState::Paused,
                WorkflowSnapshot::Plan { plan } => plan.paused = true,
                WorkflowSnapshot::Implement { execution } => {
                    execution.record.state = PlanExecutionState::Paused;
                    execution.record.resume_after_review = false;
                }
            }
            task.renew(now_ms);
            task.turn_revision = TaskRevision::fresh();
            Ok(())
        })
    }

    /// Pause restored work in memory while preserving the saved timestamp.
    pub(crate) fn pause_detached(&mut self) -> Result<()> {
        let mut draft = self.draft();
        match &mut draft.workflow {
            WorkflowSnapshot::Goal { goal }
                if goal.state == crate::session::goals::GoalState::Active =>
            {
                goal.state = crate::session::goals::GoalState::Paused;
            }
            WorkflowSnapshot::Plan { plan }
                if !plan.paused
                    && !matches!(
                        plan.artifact.state,
                        PlanState::AwaitingReview
                            | PlanState::Accepted
                            | PlanState::Cancelled
                            | PlanState::Rejected
                    ) =>
            {
                plan.paused = true;
            }
            WorkflowSnapshot::Implement { execution }
                if execution.record.state == crate::session::planning::PlanExecutionState::Active =>
            {
                execution.record.state = crate::session::planning::PlanExecutionState::Paused;
                execution.record.generation += 1;
            }
            _ => return Ok(()),
        }
        draft.renew(draft.updated_at_ms);
        *self = Self::try_from(draft)?;
        Ok(())
    }

    /// Choose the input needed to resume a task, if its existing instruction cannot be reused.
    pub(super) fn resume_input(
        &self,
        request: &super::command::ResumeRequest,
    ) -> Option<forge_provider_api::forge::TurnInput> {
        if matches!(&self.workflow, WorkflowSnapshot::Implement { execution }
            if execution.record.pending_revision_reason.is_some())
        {
            return None;
        }
        if request.message.is_none() && request.continuation.is_none() {
            if self.pending_entry().is_some()
                || matches!(&self.workflow, WorkflowSnapshot::Plan { plan }
                    if matches!(plan.artifact.state, PlanState::AwaitingInput | PlanState::AwaitingReview))
            {
                return None;
            }
            if let Some(instruction) = self.unread_entry() {
                return Some(instruction.clone());
            }
        }
        use forge_provider_api::forge::TaskStep;
        let step = match &self.workflow {
            WorkflowSnapshot::Goal { .. } => Some(TaskStep::GoalResume),
            WorkflowSnapshot::Plan { plan }
                if plan.artifact.state == PlanState::ConfiguringChecks =>
            {
                None
            }
            WorkflowSnapshot::Plan { .. } => Some(TaskStep::PlanResume),
            WorkflowSnapshot::Implement { .. } => Some(TaskStep::ExecuteContinue),
        };
        // A user message given with the resume stays the user's own input; the resume step
        // becomes a notice beside it.
        let message = request
            .message
            .iter()
            .chain(request.continuation.iter())
            .map(String::as_str)
            .collect::<Vec<_>>()
            .join("\n\n");
        let instruction = match (step, message.is_empty()) {
            (None, _) => match &self.workflow {
                WorkflowSnapshot::Plan { plan } => PlanPrompt::checks_setup(&plan.artifact.request),
                _ => unreachable!("only check setup resumes without a step"),
            },
            (Some(step), true) => crate::session::planning::task_step(step),
            (Some(step), false) => {
                let mut input = forge_provider_api::forge::TurnInput::user(
                    forge_exchange::input::parse_user_input(&message),
                );
                input.push_notice(forge_provider_api::forge::Notice::TaskResumed { step });
                input
            }
        };
        Some(instruction)
    }

    /// Resume a suspended task and assign a fresh input ID if it needs an entry.
    pub(crate) fn resume(
        &mut self,
        instruction: Option<forge_provider_api::forge::TurnInput>,
        now_ms: i64,
    ) -> Result<()> {
        if !matches!(
            self.status(),
            TaskStatus::Paused | TaskStatus::Blocked | TaskStatus::Failed
        ) {
            // A plan that stopped for acceptance questions waits on the user's answer,
            // which resuming cannot supply; name the question set so the editor opens it.
            if let WorkflowSnapshot::Plan { plan } = &self.workflow
                && let Some(questions) = plan
                    .artifact
                    .review_questions()
                    .filter(|questions| questions.has_pending_decisions())
            {
                return Err(
                    crate::session::command::TaskCommandError::AwaitingAnswer {
                        question_set: questions.question_set.id.clone(),
                    }
                    .into(),
                );
            }
            crate::error::bail!(
                "the task is not paused, blocked, or failed, so there is nothing to resume"
            );
        }
        self.edit(|task| {
            // A stop can leave the entry's earlier send in any state: unsent, sending, or
            // accepted with an acknowledgement the pause fenced out. The resume sends the
            // entry again under a fresh identity instead of deciding which it was, because
            // a task instruction the provider reads twice is harmless and one it never
            // reads strands the task.
            if let Some(entry) = task.entry.as_mut()
                && entry.status == TaskInputStatus::Pending
                && instruction.is_none()
            {
                entry.id = super::TaskInputId::fresh();
            }
            match &mut task.workflow {
                WorkflowSnapshot::Goal { goal } => {
                    goal.state = GoalState::Active;
                    goal.continuation.reset();
                }
                WorkflowSnapshot::Plan { plan } => {
                    if plan.artifact.state == PlanState::Failed {
                        crate::session::planning::state_machine::PlanStateMachine::apply(
                            &mut plan.artifact,
                            crate::session::planning::state_machine::PlanEvent::RetryRequested,
                            now_ms,
                        )?;
                    }
                    plan.artifact.generation.reset();
                    plan.paused = false;
                }
                WorkflowSnapshot::Implement { execution } => {
                    execution.record.state = PlanExecutionState::Active;
                    if execution.record.pending_revision_reason.is_some() {
                        execution.record.resume_after_review = true;
                    }
                    execution.continuation.reset();
                }
            }
            if let Some(instruction) = instruction {
                task.request_resume_entry(instruction, now_ms)?;
            } else {
                task.renew(now_ms);
            }
            task.turn_revision = TaskRevision::fresh();
            Ok(())
        })
    }

    /// Change automatic plan approval, withdrawing any unanswered automatic approval request.
    pub(crate) fn set_auto_accept(&mut self, enabled: bool, now_ms: i64) -> Result<()> {
        ensure!(
            matches!(
                self.workflow,
                WorkflowSnapshot::Plan { .. } | WorkflowSnapshot::Implement { .. }
            ),
            "plan acceptance requires a Plan or Execute task"
        );
        self.edit(|task| {
            task.auto_accept_plan = enabled;
            // Turning automatic acceptance off withdraws an acceptance still waiting for
            // its execution answers, so no question the user never asked for stays
            // pending. The plan returns to plain review at the same revision.
            if !enabled
                && let WorkflowSnapshot::Plan { plan } = &mut task.workflow
                && plan.artifact.review.as_ref().is_some_and(|review| {
                    review.execution_request.is_some()
                        && review.elicitation.has_pending_decisions()
                })
            {
                plan.artifact.review = None;
                plan.artifact.updated_at_ms = now_ms;
            }
            task.updated_at_ms = now_ms;
            Ok(())
        })
    }

    /// Validate a revision of the current task without changing its identity or kind.
    pub(in crate::session) fn revise(&self, next: Self, now_ms: i64) -> Result<Self> {
        ensure!(
            self.id == next.id,
            "task updates cannot replace task identity"
        );
        ensure!(
            self.kind() == next.kind(),
            "task updates cannot change task kind"
        );
        let keep_turn_revision = if let (
            WorkflowSnapshot::Implement {
                execution: previous,
            },
            WorkflowSnapshot::Implement {
                execution: proposed,
            },
        ) = (&self.workflow, &next.workflow)
        {
            validate_execution_update(&previous.record, &proposed.record)?;
            previous.record.generation == proposed.record.generation
        } else {
            false
        };
        let mut next = next.into_snapshot();
        if !keep_turn_revision {
            next.turn_revision = TaskRevision::fresh();
        }
        if !self.same_contract(&next) {
            let turn = next.turn.take();
            next.renew(now_ms);
            next.turn = turn;
        } else {
            next.updated_at_ms = now_ms;
        }
        Self::try_from(next)
    }

    /// Start new work or advance the current plan to its approved implementation.
    pub(crate) fn start(self, previous: Option<&Self>, now_ms: i64) -> Result<Self> {
        ensure!(!self.status().terminal(), "cannot start a terminal task");
        if let Some(previous) = previous.filter(|previous| previous.id == self.id) {
            let (
                WorkflowSnapshot::Plan { plan },
                WorkflowSnapshot::Implement { execution },
            ) = (&previous.workflow, &self.workflow)
            else {
                crate::error::bail!(
                    "retaining task identity requires the Plan to Execute handoff"
                );
            };
            ensure!(
                plan.artifact.id == execution.record.plan_id
                    && execution.record.original_revision >= plan.artifact.model_revision
                    && execution.continuation == plan.artifact.generation.budget,
                "workflow handoff must preserve its plan contract and consumed allowance"
            );
        }
        let mut next = self.into_snapshot();
        next.renew(now_ms);
        next.turn_revision = TaskRevision::fresh();
        Self::try_from(next)
    }

    /// Apply a plan answer while the task still selects its artifact.
    pub(crate) fn apply_plan_answer(&mut self, answered: PlanRecord) -> Result<()> {
        self.edit(|task| {
            let WorkflowSnapshot::Plan { plan } = &mut task.workflow else {
                crate::error::bail!("answer no longer belongs to the active planning task");
            };
            ensure!(
                plan.artifact.id == answered.id,
                "answer belongs to a replaced planning task"
            );
            plan.artifact = answered;
            Ok(())
        })
    }

    /// Reserve a provider entry without exposing task internals.
    pub(crate) fn request_entry(
        &mut self,
        instruction: forge_provider_api::forge::TurnInput,
        now_ms: i64,
    ) -> Result<()> {
        self.edit(|draft| draft.request_entry(instruction, now_ms))
    }
}

/// Reject record proposals that change ownership or bypass the execution transition graph.
pub(super) fn validate_execution_update(
    previous: &PlanExecutionRecord,
    next: &PlanExecutionRecord,
) -> Result<()> {
    ensure!(
        previous.id == next.id
            && previous.session_id == next.session_id
            && previous.plan_id == next.plan_id
            && previous.original_revision == next.original_revision,
        "execution update cannot replace its owning contract"
    );
    ensure!(
        next.generation >= previous.generation,
        "implementation generation is stale"
    );
    ensure!(
        next.revision >= previous.revision,
        "accepted execution revision cannot move backward"
    );
    ensure!(
        previous.baseline_checkpoint.is_none()
            || previous.baseline_checkpoint == next.baseline_checkpoint,
        "execution baseline cannot change after admission"
    );
    ensure!(
        previous.manual_verification == next.manual_verification
            || previous.revision != next.revision,
        "manual actions can change only with an accepted contract revision"
    );
    if next.state == PlanExecutionState::Complete {
        ensure!(
            next.pending_revision_reason.is_none(),
            "finishing implementation requires a decision on the amendment"
        );
    }
    Ok(())
}

impl std::ops::Deref for Task {
    type Target = TaskSnapshot;

    fn deref(&self) -> &Self::Target {
        self.snapshot.as_ref()
    }
}

impl TryFrom<TaskSnapshot> for Task {
    type Error = crate::error::HarnessError;

    fn try_from(draft: TaskSnapshot) -> Result<Self> {
        super::state::validate_snapshot(&draft)?;
        crate::error::ensure!(
            !draft.id.as_str().trim().is_empty(),
            "task identity is required"
        );
        crate::error::ensure!(
            !draft.revision.as_str().trim().is_empty(),
            "task revision is required"
        );
        if let Some(entry) = &draft.entry {
            crate::error::ensure!(
                !entry.instruction.label().trim().is_empty(),
                "provider entry instruction is required"
            );
        }
        if let Some(input) = draft
            .turn
            .as_ref()
            .and_then(|turn| turn.continuation.as_ref())
        {
            crate::error::ensure!(
                !input.instruction().label().trim().is_empty(),
                "provider continuation instruction is required"
            );
        }
        Ok(Self {
            snapshot: Arc::new(draft),
        })
    }
}

impl Serialize for Task {
    fn serialize<Serializer: serde::Serializer>(
        &self,
        serializer: Serializer,
    ) -> std::result::Result<Serializer::Ok, Serializer::Error> {
        #[derive(Serialize)]
        struct TaskView<'task> {
            #[serde(flatten)]
            snapshot: &'task TaskSnapshot,
            phase: super::state::TaskPhase,
            status: super::TaskStatus,
            #[serde(skip_serializing_if = "Option::is_none")]
            suspension_reason: Option<SuspensionReason>,
        }
        let status = self.status();
        let suspension_reason = matches!(
            status,
            TaskStatus::Stopping | TaskStatus::Paused | TaskStatus::Blocked | TaskStatus::Failed
        )
        .then(|| suspension_reason(&self.snapshot.workflow, status));
        TaskView {
            snapshot: self.snapshot.as_ref(),
            phase: self.phase(),
            status,
            suspension_reason,
        }
        .serialize(serializer)
    }
}

/// Record the latest task turn and the next input it requested.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TaskTurn {
    pub id: TaskTurnId,
    pub continuation: Option<TaskContinuation>,
}

impl TaskTurn {
    /// Take the unsent continuation reserved by this exchange.
    pub(super) fn take_pending(&mut self, exchange_ordinal: u64) -> Option<TaskContinuation> {
        if self.id.exchange_ordinal != exchange_ordinal {
            return None;
        }
        self.continuation
            .take()
            .filter(|input| input.status == TaskInputStatus::Pending)
    }
}

/// Keep the next provider instruction and its acceptance state.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TaskContinuation {
    pub id: TaskInputId,
    pub reason: String,
    /// Human-facing input body when the provider instruction is internal guidance.
    pub display: Option<String>,
    #[serde(rename = "delivery")]
    pub status: TaskInputStatus,
    work: TaskWork,
}

impl TaskContinuation {
    /// Get the instruction sent to the provider for the next turn.
    pub fn instruction(&self) -> &TurnInput {
        let TaskWork::Provider { instruction } = &self.work;
        instruction
    }

    /// Reserve an unsent instruction with a new input identity.
    pub(crate) fn pending(reason: String, instruction: TurnInput) -> Self {
        Self {
            id: TaskInputId::fresh(),
            reason,
            display: None,
            status: TaskInputStatus::Pending,
            work: TaskWork::Provider { instruction },
        }
    }

    /// Update the reserved instruction while retaining its identity.
    pub(super) fn instruction_mut(&mut self) -> &mut TurnInput {
        let TaskWork::Provider { instruction } = &mut self.work;
        instruction
    }
}

/// Retain the tagged work field in saved tasks.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum TaskWork {
    Provider { instruction: TurnInput },
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TaskEntry {
    pub id: TaskInputId,
    /// Typed provider input that starts or resumes the task.
    pub instruction: forge_provider_api::forge::TurnInput,
    #[serde(rename = "delivery")]
    pub status: TaskInputStatus,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub execution: Option<ExecutionEntry>,
    /// A resumed entry continues an already announced task instead of starting it.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub resumed: bool,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ExecutionEntry {
    pub approval_mode: crate::session::ApprovalMode,
    pub executor: crate::session::PlanExecutor,
}

/// Retain the user's execution settings and review context during planning.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanExecutionChoice {
    /// Settings selected for entering implementation.
    pub execution: ExecutionEntry,
    /// Reviewer context carried into execution prompts.
    pub comment: Option<String>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TaskInputStatus {
    Pending,
    Accepted,
    Cancelled,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum WorkflowSnapshot {
    Goal { goal: GoalSnapshot },
    Plan { plan: Box<PlanSnapshot> },
    Implement { execution: Box<ExecutionSnapshot> },
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct GoalSnapshot {
    pub objective: String,
    pub state: GoalState,
    pub continuation: ContinuationBudget,
    /// Compare actual workspace content instead of treating tool activity as progress.
    #[serde(rename = "observed_checkpoint")]
    pub workspace_checkpoint: Option<String>,
    /// Preserve the latest explicit explanation for a blocked logical goal.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reported_status: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanSnapshot {
    pub artifact: PlanRecord,
    pub paused: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ExecutionSnapshot {
    pub title: String,
    pub record: PlanExecutionRecord,
    pub continuation: ContinuationBudget,
}

/// Binds a task-specific control call to the contract that admitted it.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct TaskPermit {
    id: TaskId,
    revision: TaskRevision,
    #[serde(rename = "observation_revision")]
    turn_revision: TaskRevision,
}

/// Select the task input acknowledged by the provider.
#[derive(Clone, Copy, Debug)]
pub(crate) enum TaskReceiptInput {
    Entry,
    Continuation,
}

/// Keep the task and turn revision associated with an input acknowledgement.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct TaskReceiptPermit {
    id: TaskId,
    #[serde(rename = "observation_revision")]
    turn_revision: TaskRevision,
}

impl TaskReceiptPermit {
    /// Keep the turn fence only while user control has left the invocation current.
    pub(super) fn turn_permit(&self, task: &Task) -> Option<TaskPermit> {
        (self.is_for_task(task) && task.turn_revision == self.turn_revision).then(|| task.permit())
    }

    /// Report whether this receipt belongs to `task`, whatever control has changed since.
    pub(super) fn is_for_task(&self, task: &Task) -> bool {
        task.id == self.id
    }
}

#[derive(Debug)]
pub struct StaleTaskError;

impl std::fmt::Display for StaleTaskError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("task changed before the control operation completed")
    }
}

impl std::error::Error for StaleTaskError {}

impl TaskPermit {
    /// Validate a task callback against the revision captured at turn start.
    pub(crate) fn validate_callback(&self, task: &Task, kind: super::TaskKind) -> Result<()> {
        self.validate(Some(task))?;
        ensure!(
            task.kind() == kind,
            "operation does not belong to the task for this turn"
        );
        ensure!(
            matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting),
            "task for this turn does not currently admit control operations"
        );
        Ok(())
    }

    /// Validate a goal callback while preserving the task's phase and completion rules.
    pub(crate) fn validate_goal_callback(&self, task: &Task, completing: bool) -> Result<()> {
        self.validate(Some(task))?;
        ensure!(
            task.status() == TaskStatus::Running
                && matches!(task.kind(), super::TaskKind::Goal | super::TaskKind::Implement),
            "goal control requires an active goal on this turn"
        );
        ensure!(
            !completing || task.kind() == super::TaskKind::Goal,
            "Implement completes only through plan_complete"
        );
        Ok(())
    }

    /// Capture the task turn that can acknowledge this input.
    pub(crate) fn receipt(&self) -> TaskReceiptPermit {
        TaskReceiptPermit {
            id: self.id.clone(),
            turn_revision: self.turn_revision.clone(),
        }
    }

    /// Attribute a completed model turn after its own legal phase transition.
    /// User control rotates this fence, so a late completion cannot affect resumed work.
    pub(crate) fn validate_turn(&self, task: Option<&Task>) -> Result<()> {
        if task.is_none_or(|task| {
            task.id != self.id || task.turn_revision != self.turn_revision
        }) {
            return Err(StaleTaskError.into());
        }
        Ok(())
    }

    /// Get the task ID retained across revisions.
    pub(crate) fn task_id(&self) -> &TaskId {
        &self.id
    }
    pub(crate) fn revision(&self) -> &TaskRevision {
        &self.revision
    }

    pub fn validate(&self, task: Option<&Task>) -> Result<()> {
        if task.is_none_or(|task| task.id != self.id || task.revision != self.revision) {
            return Err(StaleTaskError.into());
        }
        Ok(())
    }
}

impl TaskSnapshot {
    /// Apply a provider event to the current task draft.
    pub(super) fn apply_event(
        &mut self,
        event: super::TaskEvent,
        now_ms: i64,
    ) -> Result<()> {
        match event {
            super::TaskEvent::PlanSubmitted { artifact, approval } => {
                self.record_plan_artifact(*artifact)?;
                self.submitted_approval = approval;
            }
            super::TaskEvent::PlanArtifactUpdated(artifact) => {
                self.record_plan_artifact(*artifact)?;
            }
            super::TaskEvent::PlanGenerationFailed => {
                let WorkflowSnapshot::Plan { plan } = &mut self.workflow else {
                    crate::error::bail!("planning failure requires a planning task");
                };
                if matches!(
                    plan.artifact.state,
                    PlanState::Generating
                        | PlanState::Revising
                        | PlanState::AwaitingInput
                ) {
                    crate::session::planning::state_machine::PlanStateMachine::apply(
                        &mut plan.artifact,
                        crate::session::planning::state_machine::PlanEvent::TransitionFailed,
                        now_ms,
                    )?;
                }
            }
            super::TaskEvent::ExecutionUpdated(record) => {
                let WorkflowSnapshot::Implement { execution } = &mut self.workflow else {
                    crate::error::bail!("execution update requires an execution task");
                };
                ensure!(
                    execution.record.state == PlanExecutionState::Active
                        || execution.record.state == record.state,
                    "execution observations cannot resume suspended work"
                );
                ensure!(
                    record.state != PlanExecutionState::Complete
                        || execution.record.state == PlanExecutionState::Complete,
                    "only a settled completion request can finish implementation"
                );
                validate_execution_update(&execution.record, &record)?;
                execution.record = *record;
            }
            super::TaskEvent::ExecutionBaselineCaptured(checkpoint) => {
                let WorkflowSnapshot::Implement { execution } = &mut self.workflow else {
                    crate::error::bail!("baseline capture requires an execution task");
                };
                ensure!(
                    execution
                        .record
                        .baseline_checkpoint
                        .as_ref()
                        .is_none_or(|baseline| baseline == &checkpoint),
                    "execution baseline cannot change after admission"
                );
                execution.record.baseline_checkpoint = Some(checkpoint);
            }
            super::TaskEvent::GoalWorkspaceCaptured(checkpoint) => {
                let WorkflowSnapshot::Goal { goal } = &mut self.workflow else {
                    crate::error::bail!("goal workspace observation requires Goal");
                };
                goal.workspace_checkpoint = Some(checkpoint);
            }
            super::TaskEvent::EntryReady => {
                self.entry
                    .as_mut()
                    .context("execution entry disappeared")?
                    .execution = None;
            }
        }
        Ok(())
    }

    fn record_plan_artifact(&mut self, artifact: PlanRecord) -> Result<()> {
        let WorkflowSnapshot::Plan { plan } = &mut self.workflow else {
            crate::error::bail!("plan update requires the current planning task");
        };
        ensure!(plan.artifact.id == artifact.id, "planning task changed");
        ensure!(
            artifact.document_version >= plan.artifact.document_version
                && artifact.model_revision >= plan.artifact.model_revision,
            "planning updates cannot roll back the saved artifact"
        );
        plan.artifact = artifact;
        Ok(())
    }

    /// Create a snapshot for a goal with its own continuation allowance.
    pub fn goal(objective: String, continuation: ContinuationBudget, now_ms: i64) -> Self {
        Self::new(
            WorkflowSnapshot::Goal {
                goal: GoalSnapshot {
                    objective,
                    state: GoalState::Active,
                    continuation,
                    workspace_checkpoint: None,
                    reported_status: None,
                },
            },
            now_ms,
        )
    }

    /// Create a snapshot for the selected plan artifact.
    pub fn plan(artifact: PlanRecord, now_ms: i64) -> Self {
        Self::new(
            WorkflowSnapshot::Plan {
                plan: Box::new(PlanSnapshot { artifact, paused: false }),
            },
            now_ms,
        )
    }

    /// Create a snapshot for the accepted plan revision.
    pub fn execute(
        title: String,
        record: PlanExecutionRecord,
        continuation: ContinuationBudget,
        now_ms: i64,
    ) -> Self {
        Self::new(
            WorkflowSnapshot::Implement {
                execution: Box::new(ExecutionSnapshot { title, record, continuation }),
            },
            now_ms,
        )
    }

    fn new(workflow: WorkflowSnapshot, now_ms: i64) -> Self {
        Self {
            id: TaskId::fresh(),
            revision: TaskRevision::fresh(),
            turn_revision: TaskRevision::fresh(),
            auto_accept_plan: false,
            plan_execution: None,
            created_at_ms: now_ms,
            updated_at_ms: now_ms,
            entry: None,
            turn: None,
            last_recorded_turn: None,
            exchange_progress: None,
            submitted_approval: None,
            workflow,
        }
    }

    pub fn permit(&self) -> TaskPermit {
        TaskPermit {
            id: self.id.clone(),
            revision: self.revision.clone(),
            turn_revision: self.turn_revision.clone(),
        }
    }

    /// Retains entry intent until the matching provider receipt activates control admission.
    pub(crate) fn request_entry(
        &mut self,
        instruction: forge_provider_api::forge::TurnInput,
        now_ms: i64,
    ) -> Result<()> {
        crate::error::ensure!(
            !instruction.label().trim().is_empty(),
            "task entry instruction is required"
        );
        self.renew(now_ms);
        self.entry = Some(TaskEntry {
            id: TaskInputId::fresh(),
            instruction,
            status: TaskInputStatus::Pending,
            execution: None,
            resumed: false,
        });
        Ok(())
    }

    /// Retain a resumption's entry intent without re-announcing the task start.
    pub(crate) fn request_resume_entry(
        &mut self,
        instruction: forge_provider_api::forge::TurnInput,
        now_ms: i64,
    ) -> Result<()> {
        self.request_entry(instruction, now_ms)?;
        if let Some(entry) = self.entry.as_mut() {
            entry.resumed = true;
        }
        Ok(())
    }

    /// Get the task's first instruction until the task has a recorded turn.
    ///
    /// A provider can accept an entry and lose it to a Stop before it acts on it: Claude Code,
    /// interrupted two seconds into a plan's first turn, kept no record of the request. A
    /// resume that sent only its resume step then left the model asking which plan to
    /// continue, until planning stopped for lack of progress. Until the session records a turn, the
    /// resume sends this instruction again, because a request delivered twice costs less than
    /// one the model never saw. A resume's own entry is not the first instruction.
    pub(crate) fn unread_entry(&self) -> Option<&forge_provider_api::forge::TurnInput> {
        if self.turn.is_some() || self.last_recorded_turn.is_some() {
            return None;
        }
        self.entry
            .as_ref()
            .filter(|entry| !entry.resumed && entry.status == TaskInputStatus::Accepted)
            .map(|entry| &entry.instruction)
    }

    /// Accept the exact input, including one whose send raced a cancellation.
    pub(super) fn acknowledge_input(
        &mut self,
        kind: TaskReceiptInput,
        id: &TaskInputId,
        now_ms: i64,
        refresh_timestamp: bool,
    ) -> bool {
        let input = match kind {
            TaskReceiptInput::Entry => self
                .entry
                .as_mut()
                .map(|entry| (&entry.id, &mut entry.status)),
            TaskReceiptInput::Continuation => self
                .turn
                .as_mut()
                .and_then(|turn| turn.continuation.as_mut())
                .map(|input| (&input.id, &mut input.status)),
        };
        let Some((_, status)) = input.filter(|(input_id, _)| *input_id == id) else {
            return false;
        };
        if refresh_timestamp || *status != TaskInputStatus::Accepted {
            *status = TaskInputStatus::Accepted;
            self.updated_at_ms = now_ms;
        }
        true
    }

    pub(crate) fn entry_accepted(&self) -> bool {
        self.entry
            .as_ref()
            .is_none_or(|entry| entry.status == TaskInputStatus::Accepted)
    }

    pub fn title(&self) -> &str {
        match &self.workflow {
            WorkflowSnapshot::Goal { goal } => &goal.objective,
            WorkflowSnapshot::Plan { plan } => &plan.artifact.title,
            WorkflowSnapshot::Implement { execution } => &execution.title,
        }
    }

    pub fn kind(&self) -> super::TaskKind {
        match &self.workflow {
            WorkflowSnapshot::Goal { .. } => super::TaskKind::Goal,
            WorkflowSnapshot::Plan { .. } => super::TaskKind::Plan,
            WorkflowSnapshot::Implement { .. } => super::TaskKind::Implement,
        }
    }

    /// Get the lifecycle condition represented by this adapter snapshot.
    pub fn status(&self) -> super::TaskStatus {
        snapshot_status(&self.workflow)
    }

    pub(crate) fn same_contract(&self, other: &Self) -> bool {
        match (&self.workflow, &other.workflow) {
            (WorkflowSnapshot::Goal { goal }, WorkflowSnapshot::Goal { goal: other }) => {
                goal.objective == other.objective
                    && goal.state == other.state
                    && goal.continuation.max_turn_count == other.continuation.max_turn_count
                    && goal.continuation.max_consecutive_no_progress
                        == other.continuation.max_consecutive_no_progress
            }
            (WorkflowSnapshot::Plan { plan }, WorkflowSnapshot::Plan { plan: other }) => {
                plan.artifact.id == other.artifact.id
                    && plan.artifact.state == other.artifact.state
                    && plan.paused == other.paused
            }
            (
                WorkflowSnapshot::Implement { execution },
                WorkflowSnapshot::Implement { execution: other },
            ) => {
                execution.record.id == other.record.id
                    && execution.record.plan_id == other.record.plan_id
                    && execution.record.revision == other.record.revision
                    && execution.record.generation == other.record.generation
                    && execution.record.state == other.record.state
                    && execution.record.resume_after_review == other.record.resume_after_review
            }
            _ => false,
        }
    }

    /// Record observation time and renew a changed contract that still has its prior revision.
    pub(super) fn record_update(&mut self, previous: &Self, now_ms: i64) {
        if self.revision == previous.revision && !self.same_contract(previous) {
            self.renew(now_ms);
        } else {
            self.updated_at_ms = now_ms;
        }
    }

    /// Change admission identity whenever the task's allowed operations change.
    pub fn renew(&mut self, now_ms: i64) {
        self.revision = TaskRevision::fresh();
        self.updated_at_ms = now_ms;
        if let Some(continuation) = self
            .turn
            .as_mut()
            .and_then(|turn| turn.continuation.as_mut())
        {
            continuation.status = TaskInputStatus::Cancelled;
        }
    }
}
