//! Validate task state and apply lifecycle transitions shared by sessions and history.

use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use crate::plan::{
    ExchangeAnchor, PlanExecutionRecord, PlanExecutionState, PlanPrompt, PlanRecord, PlanState,
};
use forge_provider_api::forge::TurnInput;
use forge_plan::ExecutionRevisionApproval;
use serde::{Deserialize, Serialize};
use state::snapshot_status;

mod turn_budget;
pub use turn_budget::TurnBudget;
mod event;
pub(crate) use event::TaskEvent;
mod execute_selection;
pub use execute_selection::ExecuteSelection;
pub(crate) use execute_selection::ReviewMetadata;
pub(crate) use execute_selection::specified;
mod goal;
pub(crate) use goal::{GoalRequest, GoalTermination};
mod state;
pub(crate) use state::{TaskPhase, suspension_reason};

pub use forge_exchange::task::TaskId;
pub(crate) use forge_exchange::task::{TaskInputId, TaskOutcome};
pub use forge_exchange::task::{TaskKind, TaskOutcomeState, TaskRevision, TaskTurnId};

/// Record whether a workflow can admit another attempt.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum TaskStatus {
    /// Owns an admitted provider attempt.
    Running,
    /// Requires an explicit resume intent.
    Paused,
    /// Requires an answer or plan review.
    Waiting,
    /// Cannot advance without resolving a recorded constraint.
    Blocked,
    /// Satisfied its completion gates and cannot resume.
    Completed,
    /// Was cleared and cannot resume.
    Cancelled,
    /// Retains a failure for inspection before explicit retry.
    Failed,
}

impl TaskStatus {
    /// Check whether the task status allows a request for another model turn.
    pub(crate) fn can_request_turn(self) -> bool {
        self == Self::Running
    }

    /// Check whether the user can resume the task.
    pub(crate) fn can_resume(self) -> bool {
        matches!(self, Self::Paused | Self::Blocked | Self::Failed)
    }

    /// Check whether the task retains history and cannot admit new attempts.
    pub fn terminal(self) -> bool {
        matches!(self, Self::Completed | Self::Cancelled)
    }
}

/// Carries the only selected workflow in a session. Transcript entries do not own this state.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct TaskSnapshot {
    pub id: TaskId,
    pub revision: TaskRevision,
    /// Fence turn accounting across user control and explicit recovery, but not phase handoffs.
    #[serde(rename = "observation_revision")]
    pub(crate) turn_revision: TaskRevision,
    /// Accept complete plan submissions until the user disables this task policy.
    pub(crate) auto_accept_plan: bool,
    /// Preserve execution choices independently of automatic acceptance.
    pub(crate) plan_execution: Option<PlanExecutionChoice>,
    pub(crate) created_at_ms: i64,
    pub(crate) updated_at_ms: i64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub entry: Option<TaskEntry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) turn: Option<TaskTurn>,
    /// Deduplicate model observations independently of local-work reservation source turns.
    /// An open exchange advances it in memory, and the next task commit saves it.
    #[serde(rename = "observed_turn")]
    pub(crate) last_recorded_turn: Option<TaskTurnId>,
    /// Accumulate the current exchange's progress until its close spends the allowance.
    #[serde(skip)]
    pub(crate) exchange_progress: Option<TaskExchangeProgress>,
    /// Goal workspace that the next task commit saves with the ID referring to it.
    #[serde(skip)]
    pub(crate) unsaved_checkpoint: Option<Arc<forge_checkpoint::CheckpointRecord>>,
    /// Bind automatic approval to the exchange and submitted plan digest.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) submitted_approval: Option<SubmittedApproval>,
    #[serde(flatten)]
    pub workflow: WorkflowSnapshot,
}

/// Retain progress across all turns that contribute to one task-owned exchange.
#[derive(Clone, Debug)]
pub(crate) struct TaskExchangeProgress {
    exchange_id: String,
    turn_revision: TaskRevision,
    task_kind: TaskKind,
    pub(crate) progressed: bool,
    /// Why Harness declined the latest request to finish the task.
    pub(crate) refusal: Option<String>,
    pub(crate) goal_request: Option<(TaskTurnId, GoalRequest)>,
}

impl TaskExchangeProgress {
    /// Check the exchange and task turn that observed the progress.
    pub(crate) fn belongs_to(&self, task: &TaskSnapshot, exchange_id: &str) -> bool {
        self.exchange_id == exchange_id
            && self.turn_revision == task.turn_revision
            && self.task_kind == task.kind()
    }
}

/// Evidence that one finished turn adds to its exchange.
#[derive(Default)]
pub(crate) struct TaskTurnEvidence<'turn> {
    pub(crate) progressed: bool,
    pub(crate) goal_request: Option<&'turn GoalRequest>,
    /// Why Harness declined `goal_request`. The goal then stays active, and its next turn carries
    /// the reason to the model.
    pub(crate) refusal: Option<String>,
    /// Workspace that the goal's next turn compares against.
    pub(crate) workspace: Option<Arc<forge_checkpoint::CheckpointRecord>>,
}

/// Identify the exact submission approved during an open planning exchange.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct SubmittedApproval {
    pub(crate) scope: forge_provider_api::InvocationScope,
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
    phase: TaskPhase,
    status: TaskStatus,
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
    /// Capture the current task revision for a queued command or question.
    pub(crate) fn selection(&self) -> forge_exchange::input::TaskSelection {
        forge_exchange::input::TaskSelection {
            id: self.id.clone(),
            revision: self.revision.clone(),
        }
    }

    /// Check that the task, active turn and goal stayed unchanged during provider work.
    pub(crate) fn matches_snapshot(current: Option<&Self>, expected: Option<&Self>) -> bool {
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

    /// Create a goal with its own ID and turn budget.
    pub fn goal(objective: String, budget: TurnBudget, now_ms: i64) -> Self {
        Self {
            snapshot: Arc::new(TaskSnapshot::goal(objective, budget, now_ms)),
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
        budget: TurnBudget,
        now_ms: i64,
    ) -> Result<Self> {
        Self::try_from(TaskSnapshot::execute(title, record, budget, now_ms))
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
    pub(crate) fn phase(&self) -> TaskPhase {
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

    /// Get a plan waiting for review or answers without a scheduled entry.
    pub(crate) fn plan_awaiting_decision(&self) -> Option<&PlanRecord> {
        if self.entry.is_some() || self.status().can_request_turn() {
            return None;
        }
        match &self.workflow {
            WorkflowSnapshot::Plan { plan }
                if matches!(plan.artifact.state, PlanState::AwaitingReview) =>
            {
                Some(&plan.artifact)
            }
            _ => None,
        }
    }

    /// Get the next unsent task input and the turn that requested it.
    pub(crate) fn pending_follow_up(&self) -> Option<(&TaskTurnId, &TaskFollowUp)> {
        let turn = self.turn.as_ref()?;
        let follow_up = turn
            .follow_up
            .as_ref()
            .filter(|input| input.status == TaskInputStatus::Pending)?;
        Some((&turn.id, follow_up))
    }

    /// Create an owned adapter draft; edits cannot affect committed state.
    pub fn draft(&self) -> TaskSnapshot {
        (*self.snapshot).clone()
    }

    /// Check whether this task has progress to settle at the exchange's close.
    pub(crate) fn owns_exchange_progress(&self, exchange_id: &str) -> bool {
        let task = self.snapshot.as_ref();
        task.exchange_progress
            .as_ref()
            .is_some_and(|progress| progress.belongs_to(task, exchange_id))
    }

    /// Take the snapshot for edits, cloning it if another reader still holds it.
    fn into_snapshot(self) -> TaskSnapshot {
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

    /// Take the goal workspace that the next task commit must save with the task.
    pub(crate) fn take_unsaved_checkpoint(
        &mut self,
    ) -> Option<Arc<forge_checkpoint::CheckpointRecord>> {
        self.unsaved_checkpoint.as_ref()?;
        Arc::make_mut(&mut self.snapshot).unsaved_checkpoint.take()
    }

    /// Update the task and renew its revision when the contract changes.
    pub(crate) fn update<Output>(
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

    /// Pause this task and invalidate pending work from its previous revision.
    pub(crate) fn pause(&mut self, now_ms: i64) -> Result<()> {
        ensure!(!self.status().terminal(), "cannot pause a terminal task");
        self.edit(|task| {
            match &mut task.workflow {
                WorkflowSnapshot::Goal { goal } => goal.state = PlanExecutionState::Paused,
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
            WorkflowSnapshot::Goal { goal } if goal.state == PlanExecutionState::Active => {
                goal.state = PlanExecutionState::Paused;
            }
            WorkflowSnapshot::Plan { plan }
                if !plan.paused
                    && !matches!(
                        plan.artifact.state,
                        PlanState::AwaitingReview | PlanState::Accepted | PlanState::Cancelled
                    ) =>
            {
                plan.paused = true;
            }
            WorkflowSnapshot::Implement { execution }
                if execution.record.state == crate::plan::PlanExecutionState::Active =>
            {
                execution.record.state = crate::plan::PlanExecutionState::Paused;
                execution.record.generation += 1;
            }
            _ => return Ok(()),
        }
        draft.renew(draft.updated_at_ms);
        *self = Self::try_from(draft)?;
        Ok(())
    }

    /// Choose the input needed to resume a task, if its existing instruction cannot be reused.
    pub(crate) fn resume_input(
        &self,
        message: Option<&str>,
    ) -> Option<forge_provider_api::forge::TurnInput> {
        if matches!(&self.workflow, WorkflowSnapshot::Implement { execution }
            if execution.record.pending_revision_reason.is_some())
        {
            return None;
        }
        if message.is_none() {
            if self.pending_entry().is_some()
                || matches!(&self.workflow, WorkflowSnapshot::Plan { plan }
                    if matches!(plan.artifact.state, PlanState::AwaitingReview))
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
        let instruction = match (step, message) {
            (None, _) => match &self.workflow {
                WorkflowSnapshot::Plan { plan } => PlanPrompt::checks_setup(&plan.artifact.request),
                _ => unreachable!("only check setup resumes without a step"),
            },
            (Some(step), None) => crate::plan::task_step(step),
            (Some(step), Some(message)) => {
                let mut input = forge_provider_api::forge::TurnInput::user(
                    forge_exchange::input::parse_user_input(message),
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
        ensure!(
            self.status().can_resume(),
            "the task is not paused, blocked, or failed, so there is nothing to resume"
        );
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
                entry.id = TaskInputId::fresh();
            }
            match &mut task.workflow {
                WorkflowSnapshot::Goal { goal } => {
                    goal.state = PlanExecutionState::Active;
                    goal.budget.reset();
                }
                WorkflowSnapshot::Plan { plan } => {
                    if plan.artifact.state == PlanState::Failed {
                        crate::plan::state_machine::PlanStateMachine::apply(
                            &mut plan.artifact,
                            crate::plan::state_machine::PlanEvent::RetryRequested,
                            now_ms,
                        )?;
                    }
                    plan.artifact.generation.budget.reset();
                    plan.paused = false;
                }
                WorkflowSnapshot::Implement { execution } => {
                    execution.record.state = PlanExecutionState::Active;
                    if execution.record.pending_revision_reason.is_some() {
                        execution.record.resume_after_review = true;
                    }
                    execution.budget.reset();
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
                    review.execution_request.is_some() && review.elicitation.has_pending_decisions()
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
    pub fn revise(&self, next: Self, now_ms: i64) -> Result<Self> {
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
            let (WorkflowSnapshot::Plan { plan }, WorkflowSnapshot::Implement { execution }) =
                (&previous.workflow, &self.workflow)
            else {
                crate::error::bail!("retaining task identity requires the Plan to Execute handoff");
            };
            ensure!(
                plan.artifact.id == execution.record.plan_id
                    && execution.record.original_revision >= plan.artifact.model_revision
                    && execution.budget == plan.artifact.generation.budget,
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
pub(crate) fn validate_execution_update(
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
        state::validate_snapshot(&draft)?;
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
        if let Some(input) = draft.turn.as_ref().and_then(|turn| turn.follow_up.as_ref()) {
            crate::error::ensure!(
                !input.instruction().label().trim().is_empty(),
                "a follow-up instruction is required"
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
            phase: state::TaskPhase,
            status: TaskStatus,
        }
        TaskView {
            snapshot: self.snapshot.as_ref(),
            phase: self.phase(),
            status: self.status(),
        }
        .serialize(serializer)
    }
}

/// Record the latest task turn and the next input it requested.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct TaskTurn {
    pub(crate) id: TaskTurnId,
    #[serde(rename = "continuation")]
    pub(crate) follow_up: Option<TaskFollowUp>,
}

impl TaskTurn {
    /// Take the unsent follow-up reserved by this exchange.
    pub(crate) fn take_pending(&mut self, exchange_ordinal: u64) -> Option<TaskFollowUp> {
        if self.id.exchange_ordinal != exchange_ordinal {
            return None;
        }
        self.follow_up
            .take()
            .filter(|input| input.status == TaskInputStatus::Pending)
    }
}

/// Keep the next provider instruction and its acceptance state.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct TaskFollowUp {
    pub(crate) id: TaskInputId,
    pub(crate) reason: String,
    /// Human-facing input body when the provider instruction is internal guidance.
    pub(crate) display: Option<String>,
    #[serde(rename = "delivery")]
    pub(crate) status: TaskInputStatus,
    work: TaskWork,
}

impl TaskFollowUp {
    /// Get the instruction sent to the provider for the next turn.
    pub(crate) fn instruction(&self) -> &TurnInput {
        &self.work.instruction
    }

    /// Reserve an unsent instruction with a new input identity.
    pub(crate) fn pending(reason: String, instruction: TurnInput) -> Self {
        Self {
            id: TaskInputId::fresh(),
            reason,
            display: None,
            status: TaskInputStatus::Pending,
            work: TaskWork { instruction },
        }
    }

    /// Update the reserved instruction while retaining its identity.
    pub(crate) fn instruction_mut(&mut self) -> &mut TurnInput {
        &mut self.work.instruction
    }
}

/// Nest the instruction where saved tasks keep it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct TaskWork {
    instruction: TurnInput,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TaskEntry {
    pub(crate) id: TaskInputId,
    /// Typed provider input that starts or resumes the task.
    pub(crate) instruction: forge_provider_api::forge::TurnInput,
    #[serde(rename = "delivery")]
    pub status: TaskInputStatus,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) execution: Option<ExecutionEntry>,
    /// A resumed entry continues an already announced task instead of starting it.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(crate) resumed: bool,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ExecutionEntry {
    pub(crate) approval_mode: forge_provider_api::approval::ApprovalMode,
    pub(crate) executor: crate::session_info::PlanExecutor,
}

/// Retain the user's execution settings and review context during planning.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct PlanExecutionChoice {
    /// Settings selected for entering implementation.
    pub(crate) execution: ExecutionEntry,
    /// Reviewer context carried into execution prompts.
    pub(crate) comment: Option<String>,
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
    pub(crate) objective: String,
    pub(crate) state: PlanExecutionState,
    #[serde(rename = "continuation")]
    pub(crate) budget: TurnBudget,
    /// Compare actual workspace content instead of treating tool activity as progress.
    #[serde(rename = "observed_checkpoint")]
    pub workspace_checkpoint: Option<String>,
    /// Preserve the latest explicit explanation for a blocked logical goal.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) reported_status: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanSnapshot {
    pub(crate) artifact: PlanRecord,
    pub(crate) paused: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ExecutionSnapshot {
    pub(crate) title: String,
    pub(crate) record: PlanExecutionRecord,
    #[serde(rename = "continuation")]
    pub(crate) budget: TurnBudget,
}

/// Binds a task-specific control call to the contract that admitted it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct TaskPermit {
    id: TaskId,
    revision: TaskRevision,
    #[serde(rename = "observation_revision")]
    turn_revision: TaskRevision,
}

/// Select the task input acknowledged by the provider.
#[derive(Clone, Copy, Debug)]
pub(crate) enum TaskInputKind {
    Entry,
    FollowUp,
}

pub(crate) use crate::error::StaleTaskError;

impl TaskPermit {
    /// Validate a task callback against the revision captured at turn start.
    pub(crate) fn validate_callback(&self, task: &Task, kind: TaskKind) -> Result<()> {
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
                && matches!(task.kind(), TaskKind::Goal | TaskKind::Implement),
            "goal tool requires an active goal on this turn"
        );
        ensure!(
            !completing || task.kind() == TaskKind::Goal,
            "Implement completes only through plan_complete"
        );
        Ok(())
    }

    /// Report whether this permit belongs to `task`, whatever user control has changed since.
    pub(crate) fn is_for_task(&self, task: &Task) -> bool {
        task.id == self.id
    }

    /// Report whether both permits belong to the same task turn, whatever revision each holds.
    pub(crate) fn same_turn(&self, other: &Self) -> bool {
        self.id == other.id && self.turn_revision == other.turn_revision
    }

    /// Attribute a completed model turn after its own legal phase transition.
    /// User control rotates this fence, so a late completion cannot affect resumed work.
    pub(crate) fn validate_turn(&self, task: Option<&Task>) -> Result<()> {
        if task.is_none_or(|task| task.id != self.id || task.turn_revision != self.turn_revision) {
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

    pub(crate) fn validate(&self, task: Option<&Task>) -> Result<()> {
        if task.is_none_or(|task| task.id != self.id || task.revision != self.revision) {
            return Err(StaleTaskError.into());
        }
        Ok(())
    }
}

impl TaskSnapshot {
    /// Adopt a submitted amendment and record its handoff in the same task update.
    pub(crate) fn accept_execution_revision(
        &mut self,
        plan: &mut PlanRecord,
        digest: String,
        manual_verification: Vec<String>,
        approval: ExecutionRevisionApproval,
        anchor: Option<ExchangeAnchor>,
        now_ms: i64,
    ) -> Result<()> {
        let WorkflowSnapshot::Implement { execution } = &mut self.workflow else {
            crate::error::bail!("revision acceptance requires the current execution task");
        };
        let record = &mut execution.record;
        ensure!(
            record.plan_id == plan.id
                && plan.state == PlanState::AwaitingReview
                && plan.model_revision > record.revision,
            "execution revision is no longer awaiting acceptance"
        );
        let edits = match &approval {
            ExecutionRevisionApproval::Automatic => Vec::new(),
            ExecutionRevisionApproval::Manual { .. } => {
                // Manual review settles a separately committed submission.
                if record.state == PlanExecutionState::Paused {
                    execution.budget.reset();
                }
                plan.user_revision += 1;
                plan.manual_changes.clone()
            }
        };
        // Bind implementation work to the accepted artifact and retire prior evidence.
        plan.accept(digest, now_ms)?;
        let resume = record.accept_amendment(
            plan.model_revision,
            manual_verification,
            approval,
            anchor,
            now_ms,
        )?;

        // Adoption consumes the approval, including when a reviewer accepts a failed submission.
        self.submitted_approval = None;
        self.turn_revision = TaskRevision::fresh();
        if resume {
            self.request_resume_entry(PlanPrompt::accepted(plan.model_revision, edits), now_ms)?;
        }
        Ok(())
    }

    /// Apply a provider event to the current task draft.
    pub(crate) fn apply_event(&mut self, event: TaskEvent, now_ms: i64) -> Result<()> {
        match event {
            TaskEvent::PlanSubmitted { artifact, approval } => {
                self.record_plan_artifact(*artifact)?;
                self.submitted_approval = approval;
            }
            TaskEvent::PlanArtifactUpdated(artifact) => {
                self.record_plan_artifact(*artifact)?;
            }
            TaskEvent::PlanGenerationFailed => {
                let WorkflowSnapshot::Plan { plan } = &mut self.workflow else {
                    crate::error::bail!("planning failure requires a planning task");
                };
                if matches!(
                    plan.artifact.state,
                    PlanState::Generating | PlanState::Revising
                ) {
                    crate::plan::state_machine::PlanStateMachine::apply(
                        &mut plan.artifact,
                        crate::plan::state_machine::PlanEvent::TransitionFailed,
                        now_ms,
                    )?;
                }
            }
            TaskEvent::ExecutionUpdated(record) => {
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
            TaskEvent::ExecutionBaselineCaptured(checkpoint) => {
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
            TaskEvent::GoalWorkspaceCaptured(checkpoint) => {
                let WorkflowSnapshot::Goal { goal } = &mut self.workflow else {
                    crate::error::bail!("goal workspace observation requires Goal");
                };
                goal.workspace_checkpoint = Some(checkpoint);
            }
            TaskEvent::EntryReady => {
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
    pub(crate) fn goal(objective: String, budget: TurnBudget, now_ms: i64) -> Self {
        Self::new(
            WorkflowSnapshot::Goal {
                goal: GoalSnapshot {
                    objective,
                    state: PlanExecutionState::Active,
                    budget,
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
                plan: Box::new(PlanSnapshot {
                    artifact,
                    paused: false,
                }),
            },
            now_ms,
        )
    }

    /// Create a snapshot for the accepted plan revision.
    pub(crate) fn execute(
        title: String,
        record: PlanExecutionRecord,
        budget: TurnBudget,
        now_ms: i64,
    ) -> Self {
        Self::new(
            WorkflowSnapshot::Implement {
                execution: Box::new(ExecutionSnapshot {
                    title,
                    record,
                    budget,
                }),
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
            unsaved_checkpoint: None,
            submitted_approval: None,
            workflow,
        }
    }

    pub(crate) fn permit(&self) -> TaskPermit {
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
    pub(crate) fn acknowledge_input(
        &mut self,
        kind: TaskInputKind,
        id: &TaskInputId,
        now_ms: i64,
        refresh_timestamp: bool,
    ) -> bool {
        let input = match kind {
            TaskInputKind::Entry => self
                .entry
                .as_mut()
                .map(|entry| (&entry.id, &mut entry.status)),
            TaskInputKind::FollowUp => self
                .turn
                .as_mut()
                .and_then(|turn| turn.follow_up.as_mut())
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

    /// Get the exchange's progress, starting it when another exchange or task turn owns the last one.
    pub(crate) fn exchange_progress_mut(&mut self, exchange_id: &str) -> &mut TaskExchangeProgress {
        let current = self
            .exchange_progress
            .take()
            .filter(|progress| progress.belongs_to(self, exchange_id));
        let started = current.unwrap_or_else(|| TaskExchangeProgress {
            exchange_id: exchange_id.to_owned(),
            turn_revision: self.turn_revision.clone(),
            task_kind: self.kind(),
            progressed: false,
            refusal: None,
            goal_request: None,
        });
        self.exchange_progress.insert(started)
    }

    /// Add a finished turn's evidence without spending the exchange's turn allowance.
    pub(crate) fn record_turn_evidence(
        &mut self,
        exchange_id: &str,
        turn: TaskTurnId,
        evidence: TaskTurnEvidence<'_>,
    ) -> Result<()> {
        if let Some(checkpoint) = evidence.workspace {
            let WorkflowSnapshot::Goal { goal } = &mut self.workflow else {
                crate::error::bail!("workspace evidence requires a Goal task");
            };
            goal.workspace_checkpoint = Some(checkpoint.id.clone());
            self.unsaved_checkpoint = Some(checkpoint);
        }
        let progress = self.exchange_progress_mut(exchange_id);
        progress.progressed |= evidence.progressed;
        if let Some(request) = evidence.goal_request {
            // An accepted request also replaces the refusal of an earlier one.
            progress.goal_request = Some((turn.clone(), request.clone()));
            progress.refusal = evidence.refusal;
        }
        self.last_recorded_turn = Some(turn);
        Ok(())
    }

    /// Keep evidence that no commit saved yet when the saved task is loaded again.
    pub(crate) fn retain_unsaved_evidence(&mut self, previous: &Self) {
        if self.id != previous.id {
            return;
        }
        self.last_recorded_turn
            .clone_from(&previous.last_recorded_turn);
        self.exchange_progress
            .clone_from(&previous.exchange_progress);
        if let (Some(checkpoint), WorkflowSnapshot::Goal { goal }) =
            (&previous.unsaved_checkpoint, &mut self.workflow)
        {
            goal.workspace_checkpoint = Some(checkpoint.id.clone());
            self.unsaved_checkpoint = Some(Arc::clone(checkpoint));
        }
    }

    /// Check whether evidence from this turn or a later one was already recorded.
    pub(crate) fn turn_recorded(&self, turn: &TaskTurnId) -> bool {
        self.last_recorded_turn
            .as_ref()
            .is_some_and(|last| last >= turn)
    }

    pub(crate) fn entry_accepted(&self) -> bool {
        self.entry
            .as_ref()
            .is_none_or(|entry| entry.status == TaskInputStatus::Accepted)
    }

    pub(crate) fn title(&self) -> &str {
        match &self.workflow {
            WorkflowSnapshot::Goal { goal } => &goal.objective,
            WorkflowSnapshot::Plan { plan } => &plan.artifact.title,
            WorkflowSnapshot::Implement { execution } => &execution.title,
        }
    }

    pub fn kind(&self) -> TaskKind {
        match &self.workflow {
            WorkflowSnapshot::Goal { .. } => TaskKind::Goal,
            WorkflowSnapshot::Plan { .. } => TaskKind::Plan,
            WorkflowSnapshot::Implement { .. } => TaskKind::Implement,
        }
    }

    /// Get the lifecycle condition represented by this adapter snapshot.
    pub(crate) fn status(&self) -> TaskStatus {
        snapshot_status(&self.workflow)
    }

    pub(crate) fn same_contract(&self, other: &Self) -> bool {
        match (&self.workflow, &other.workflow) {
            (WorkflowSnapshot::Goal { goal }, WorkflowSnapshot::Goal { goal: other }) => {
                goal.objective == other.objective
                    && goal.state == other.state
                    && goal.budget.max_turn_count == other.budget.max_turn_count
                    && goal.budget.max_consecutive_no_progress
                        == other.budget.max_consecutive_no_progress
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
    pub(crate) fn record_update(&mut self, previous: &Self, now_ms: i64) {
        if self.revision == previous.revision && !self.same_contract(previous) {
            self.renew(now_ms);
        } else {
            self.updated_at_ms = now_ms;
        }
    }

    /// Change admission identity whenever the task's allowed operations change.
    pub(crate) fn renew(&mut self, now_ms: i64) {
        self.revision = TaskRevision::fresh();
        self.updated_at_ms = now_ms;
        if let Some(follow_up) = self.turn.as_mut().and_then(|turn| turn.follow_up.as_mut()) {
            follow_up.status = TaskInputStatus::Cancelled;
        }
    }
}
