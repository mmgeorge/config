use crate::error::{Context, Result};
use serde::{Deserialize, Serialize};

use crate::history::TaskEffects;
use crate::session::goals::{
    ContinuationDecision, GoalControl, GoalState, GoalTermination, TurnEvidence,
};
use crate::session::planning::state_machine::{PlanEvent, PlanStateMachine};
use crate::session::planning::{
    ExchangeAnchor, PlanExecutionPromptKind, PlanExecutionRecord, PlanExecutionState,
    PlanLifecycleKind, PlanLifecycleRecord, PlanPrompt, PlanState,
};
use crate::session::updates::{SessionEventKind, SessionEventRecord, TimelineOwner};
use crate::session::{Exchange, ExchangeState};

use super::{
    Task, TaskContinuation, TaskInputDelivery, TaskInputId, TaskKind, TaskNextAction, TaskRevision,
    TaskSnapshot, TaskStatus, TaskTurn, TaskTurnId, TaskWork, WorkflowSnapshot,
};

/// Carry the prepared implementation task and accepted revision into exchange close.
pub(crate) struct ApprovedPlanClose {
    /// Fence the handoff against changes to the planning task.
    pub(crate) permit: super::TaskPermit,
    /// Implementation task prepared from the approved submission.
    pub(crate) next: Task,
    /// Plan records, notices, and receipts to commit with the new task.
    pub(crate) effects: TaskEffects<'static>,
}

/// Hold the checked implementation result until the owning exchange closes.
pub(crate) struct PreparedPhaseClose {
    /// Task revision that requested completion.
    pub(crate) permit: super::TaskPermit,
    /// Host invocation that requested completion.
    pub(crate) scope: crate::session::provider::InvocationScope,
    /// Exact retained terminal request to commit.
    pub(crate) request_id: String,
    /// Verified implementation state after completion.
    pub(crate) execution: PlanExecutionRecord,
    /// Label for the implementation completion notice.
    pub(crate) title: String,
    /// Implementation report to publish with the close.
    pub(crate) report: Option<crate::session::ExchangeNode>,
}

impl PreparedPhaseClose {
    /// Construct the completion row for the persisted and live views of this close.
    pub(crate) fn completion_row(
        &self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> crate::session::planning::execution::PlanExecutionLifecycleRecord {
        let mut anchor = ExchangeAnchor::capture(exchange);
        // The report is written by the close transaction and appended to the live exchange after it commits.
        if self
            .report
            .as_ref()
            .is_some_and(|report| !exchange.has_content_node(report.id()))
        {
            anchor.node_count += 1;
        }
        crate::session::planning::execution::PlanExecutionLifecycleRecord {
            anchor: Some(anchor),
            sequence: self
                .execution
                .lifecycle
                .last()
                .map_or(1, |record| record.sequence + 1),
            after_exchange_id: None,
            occurred_at_ms: now_ms,
            event: crate::session::planning::PlanExecutionLifecycleEvent::Completed {
                title: self.title.clone(),
            },
        }
    }
}

/// Retain progress across all turns that contribute to one task-owned exchange.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct TaskExchangeProgress {
    exchange_id: String,
    observation_revision: TaskRevision,
    task_kind: TaskKind,
    progressed: bool,
    refusal: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    goal_request: Option<(TaskTurnId, GoalControl)>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    required_answer: bool,
}

impl TaskExchangeProgress {
    /// Check whether the exchange requested a required answer.
    pub(super) fn waits_for_required_answer(&self) -> bool {
        self.required_answer
    }

    pub(super) fn belongs_to(&self, task: &TaskSnapshot, exchange_id: &str) -> bool {
        self.exchange_id == exchange_id
            && self.observation_revision == task.observation_revision
            && self.task_kind == task.kind()
    }
}

/// Record progress without spending the exchange's continuation allowance.
pub(super) fn exchange_progress_record(
    task: &mut TaskSnapshot,
    exchange_id: &str,
    progressed: bool,
    refusal: Option<&str>,
) {
    if task
        .exchange_progress
        .as_ref()
        .is_none_or(|prior| !prior.belongs_to(task, exchange_id))
    {
        task.exchange_progress = Some(TaskExchangeProgress {
            exchange_id: exchange_id.to_owned(),
            observation_revision: task.observation_revision.clone(),
            task_kind: task.kind(),
            progressed: false,
            refusal: None,
            goal_request: None,
            required_answer: false,
        });
    }
    let progress = task
        .exchange_progress
        .as_mut()
        .expect("task exchange has progress evidence");
    progress.progressed |= progressed;
    if let Some(refusal) = refusal {
        progress.refusal = Some(refusal.to_owned());
    }
}

/// Record the answer gate for this task's exchange without reserving input.
pub(super) fn question_gate_record(task: &mut TaskSnapshot, exchange_id: &str) {
    exchange_progress_record(task, exchange_id, false, None);
    if let Some(progress) = task.exchange_progress.as_mut() {
        progress.required_answer = true;
    }
}

/// Record a checked completion or blocking request for this exchange.
pub(super) fn goal_request_record(
    task: &mut TaskSnapshot,
    turn: &TaskTurnId,
    request: &GoalControl,
) {
    if let Some(progress) = task.exchange_progress.as_mut() {
        progress.goal_request = Some((turn.clone(), request.clone()));
    }
}

/// Decide the current task's successor inside the owning exchange's close transaction.
pub(crate) fn task_outcome_apply<'exchange>(
    active: &mut Option<Task>,
    exchange: &'exchange Exchange,
    workspace_changed: Option<bool>,
    indexed: bool,
    approval: Option<ApprovedPlanClose>,
    phase: Option<&'exchange PreparedPhaseClose>,
) -> Result<(Option<TaskKind>, TaskEffects<'exchange>)> {
    if exchange.state() == ExchangeState::Complete
        && let Some(phase) = phase
        && phase.permit.validate(active.as_ref()).is_ok()
    {
        return phase_completion_apply(active, exchange, phase);
    }
    if exchange.state() == ExchangeState::Complete
        && let Some(approval) = approval
        && approval.permit.validate(active.as_ref()).is_ok()
    {
        let kind = approval.next.kind();
        *active = Some(approval.next);
        return Ok((Some(kind), approval.effects));
    }

    /// Apply a verified implementation result and record its report with exchange close.
    fn phase_completion_apply<'exchange>(
        active: &mut Option<Task>,
        exchange: &'exchange Exchange,
        phase: &'exchange PreparedPhaseClose,
    ) -> Result<(Option<TaskKind>, TaskEffects<'exchange>)> {
        let current = active
            .as_ref()
            .context("implementation completion has no task")?;
        let mut draft = current.draft();
        let WorkflowSnapshot::Implement { execution } = &mut draft.workflow else {
            crate::error::bail!("implementation completion requires an Implement task");
        };
        super::controller::validate_execution_update(&execution.record, &phase.execution)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("exchange did not close")?;
        let title = phase.title.clone();
        let mut record = phase.execution.clone();
        record.completed_at_ms = Some(now_ms);
        record
            .lifecycle
            .push(phase.completion_row(exchange, now_ms));
        if let WorkflowSnapshot::Implement { execution } = &mut draft.workflow {
            execution.record = record.clone();
        }
        draft.record_observation(current, now_ms);
        let owner = TimelineOwner::exchange(exchange);
        let mut effects = super::controller::outcome_effect(
            owner,
            &draft,
            super::TaskOutcome {
                id: draft.id.clone(),
                kind: TaskKind::Implement,
                title,
                state: super::TaskOutcomeState::Complete,
                summary: "Accepted plan completed".into(),
            },
            now_ms,
        );
        effects.terminal_commit = Some(crate::history::TerminalCommit {
            id: phase.request_id.clone(),
            result: crate::history::TerminalResult::Execution(record.status_response()),
        });
        effects.implementation_report =
            phase
                .report
                .as_ref()
                .map(|node| crate::history::ImplementationReportHistory {
                    exchange,
                    turn_id: phase.scope.turn_id.as_str(),
                    node,
                });
        *active = None;
        Ok((Some(TaskKind::Implement), effects))
    }
    let Some(task) = active.as_mut() else {
        return Ok((None, TaskEffects::default()));
    };
    let previous = task.draft();
    if previous
        .exchange_progress
        .as_ref()
        .is_none_or(|progress| !progress.belongs_to(&previous, &exchange.id))
    {
        return Ok((None, TaskEffects::default()));
    }
    let now_ms = exchange
        .completed_at_ms()
        .context("task exchange has no close time")?;
    let completed = TaskTurnId {
        exchange_ordinal: exchange.ordinal,
        turn_ordinal: exchange.turn.len(),
    };
    let goal_request = previous
        .exchange_progress
        .as_ref()
        .and_then(|progress| progress.goal_request.as_ref())
        .filter(|(turn, request)| {
            request.permit.validate_observation(Some(task)).is_ok()
                && turn.exchange_ordinal == exchange.ordinal
                && turn
                    .turn_ordinal
                    .checked_sub(1)
                    .and_then(|index| exchange.turn.get(index))
                    .is_some_and(super::controller::turn_completed_normally)
        })
        .map(|(_, request)| request);
    if exchange.state() == ExchangeState::Complete
        && super::latest_turn_completed_normally(exchange)
        && matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
        && task.entry_accepted()
        && previous
            .exchange_progress
            .as_ref()
            .is_some_and(|progress| progress.refusal.is_none())
        && let Some(request) = goal_request
    {
        return goal_request_apply(active, exchange, request, now_ms);
    }
    let model_next = task.next_action() == TaskNextAction::Model;
    task.edit(|task| {
        let progress = task
            .exchange_progress
            .take()
            .expect("exchange close owns progress");
        if exchange.state() != ExchangeState::Complete
            || !super::latest_turn_completed_normally(exchange)
            || !matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
            || !task.entry_accepted()
        {
            return Ok((None, TaskEffects::default()));
        }
        if progress.required_answer {
            let kind = task.kind();
            if model_next
                && task.turn.as_ref().is_none_or(|turn| {
                    turn.id < completed && turn.id.exchange_ordinal != completed.exchange_ordinal
                        || turn.id <= completed && turn.continuation.is_none()
                })
            {
                task.turn = Some(TaskTurn {
                    id: completed,
                    continuation: Some(TaskContinuation {
                        id: TaskInputId::fresh(),
                        reason: "Continue after required questions are resolved".into(),
                        display: None,
                        delivery: TaskInputDelivery::Pending,
                        work: TaskWork::Provider {
                            instruction: if kind == TaskKind::Implement {
                                PlanPrompt::execution(PlanExecutionPromptKind::Continue)
                            } else {
                                crate::session::planning::task_step(
                                    forge_provider_api::forge::TaskStep::AnswersResolved,
                                )
                            },
                        },
                    }),
                });
            }
            return Ok((Some(kind), TaskEffects::default()));
        }
        if task.kind() == TaskKind::Plan {
            return plan_continuation_decide(task, exchange, progress.progressed);
        }
        let evidence = TurnEvidence {
            workspace_changed: workspace_changed.unwrap_or(progress.progressed),
            ..Default::default()
        };
        let decision = match &mut task.workflow {
            WorkflowSnapshot::Goal { goal } => {
                crate::session::goals::observe(&mut goal.state, &mut goal.continuation, evidence)
            }
            WorkflowSnapshot::Implement { execution } => {
                if execution.record.state != PlanExecutionState::Active {
                    return Ok((None, TaskEffects::default()));
                }
                let mut state = GoalState::Active;
                let decision = crate::session::goals::observe(
                    &mut state,
                    &mut execution.continuation,
                    evidence,
                );
                if state == GoalState::Stalled {
                    execution.record.state = PlanExecutionState::Stalled;
                }
                decision
            }
            WorkflowSnapshot::Plan { .. } => unreachable!("plan observations settle separately"),
        };
        task.record_observation(&previous, now_ms);
        let kind = task.kind();
        let refused = progress.refusal.is_some();
        let continuation = if matches!(
            decision,
            ContinuationDecision::Continue | ContinuationDecision::RetryNoProgress
        ) && model_next
        {
            let existing = task
                .turn
                .as_mut()
                .filter(|turn| turn.id.exchange_ordinal == exchange.ordinal)
                .and_then(|turn| turn.continuation.take())
                .filter(|continuation| continuation.delivery == TaskInputDelivery::Pending);
            Some(match existing {
                Some(mut next) => {
                    continuation_refusal_record(&mut next, kind, progress.refusal);
                    next
                }
                None => continuation(kind, progress.refusal),
            })
        } else {
            None
        };
        task.turn = Some(TaskTurn {
            id: completed,
            continuation,
        });
        let mut effects = TaskEffects::default();
        if refused
            && super::latest_turn_completed_normally(exchange)
            && let Some(request) = goal_request
        {
            effects.terminal_commit = Some(goal_request_receipt(
                task, exchange, request, decision, now_ms,
            )?);
        }
        if let Some(message) = super::controller::blocked_notice(task, decision, None) {
            let owner = if indexed {
                TimelineOwner::exchange(exchange)
            } else {
                TimelineOwner::session(&exchange.session_id)
            };
            effects.event.push(SessionEventRecord {
                id: uuid::Uuid::new_v4().to_string(),
                session_id: exchange.session_id.clone(),
                owner,
                created_at_ms: now_ms,
                detail: SessionEventKind::TaskAdvancement { message },
            });
        }
        Ok((Some(kind), effects))
    })
}

/// Commit a Goal or Implement terminal request without creating a successor.
fn goal_request_apply(
    active: &mut Option<Task>,
    exchange: &Exchange,
    request: &GoalControl,
    now_ms: i64,
) -> Result<(Option<TaskKind>, TaskEffects<'static>)> {
    let current = active.as_ref().context("goal request has no task")?;
    let kind = current.kind();
    let mut task = current.draft();
    task.exchange_progress = None;
    let decision = match (&mut task.workflow, request.termination) {
        (WorkflowSnapshot::Goal { goal }, termination) => {
            goal.reported_status = Some(request.message.clone());
            match termination {
                GoalTermination::Complete => {
                    goal.state = GoalState::Complete;
                    ContinuationDecision::Complete
                }
                GoalTermination::Blocked => {
                    goal.state = GoalState::Blocked;
                    ContinuationDecision::Blocked
                }
            }
        }
        (WorkflowSnapshot::Implement { execution }, GoalTermination::Blocked) => {
            execution.record.state = PlanExecutionState::Blocked;
            if !execution.record.findings.contains(&request.message) {
                execution.record.findings.push(request.message.clone());
            }
            ContinuationDecision::Blocked
        }
        (WorkflowSnapshot::Plan { .. } | WorkflowSnapshot::Implement { .. }, _) => {
            crate::error::bail!("terminal request does not match the task workflow");
        }
    };
    task.record_observation(current, now_ms);
    task.turn = None;
    let owner = TimelineOwner::exchange(exchange);
    let mut effects = if decision == ContinuationDecision::Complete {
        super::controller::outcome_effect(
            owner,
            &task,
            super::TaskOutcome {
                id: task.id.clone(),
                kind,
                title: task.title().into(),
                state: super::TaskOutcomeState::Complete,
                summary: request.message.clone(),
            },
            now_ms,
        )
    } else {
        let mut effects = TaskEffects::default();
        if let Some(message) = super::controller::blocked_notice(&task, decision, Some(request)) {
            effects.event.push(SessionEventRecord {
                id: format!(
                    "{}:task-blocked:{}",
                    exchange.session_id, request.request_id
                ),
                session_id: exchange.session_id.clone(),
                owner,
                created_at_ms: now_ms,
                detail: SessionEventKind::TaskAdvancement { message },
            });
        }
        effects
    };
    effects.terminal_commit = Some(goal_request_receipt(
        &task, exchange, request, decision, now_ms,
    )?);
    *active = if decision == ContinuationDecision::Complete {
        None
    } else {
        Some(Task::try_from(task)?)
    };
    Ok((Some(kind), effects))
}

/// Store the result that exact retries of the terminal request observe.
fn goal_request_receipt(
    task: &TaskSnapshot,
    exchange: &Exchange,
    request: &GoalControl,
    decision: ContinuationDecision,
    now_ms: i64,
) -> Result<crate::history::TerminalCommit> {
    let summary = super::controller::goal_view(task)?;
    Ok(crate::history::TerminalCommit {
        id: request.request_id.clone(),
        result: crate::history::TerminalResult::Goal(Box::new((
            summary.clone(),
            decision,
            crate::session::goals::GoalRecord {
                id: task.id.as_str().into(),
                session_id: exchange.session_id.clone(),
                objective: summary.objective.clone(),
                state: summary.state,
                continuation: summary.continuation.clone(),
                created_at_ms: task.created_at_ms,
                updated_at_ms: now_ms,
            },
        ))),
    })
}

fn continuation(kind: TaskKind, refusal: Option<String>) -> TaskContinuation {
    let (instruction, reason) = match kind {
        TaskKind::Goal => (
            crate::session::planning::task_step(forge_provider_api::forge::TaskStep::GoalContinue),
            "The active task requires another exchange",
        ),
        TaskKind::Implement => (
            PlanPrompt::execution(PlanExecutionPromptKind::Continue),
            "The accepted plan requires another execution phase",
        ),
        TaskKind::Plan => unreachable!("plan observations settle separately"),
    };
    let mut next = TaskContinuation {
        id: TaskInputId::fresh(),
        reason: reason.into(),
        display: None,
        delivery: TaskInputDelivery::Pending,
        work: TaskWork::Provider { instruction },
    };
    continuation_refusal_record(&mut next, kind, refusal);
    next
}

/// Attach the refusal without replacing an already reserved successor.
fn continuation_refusal_record(
    next: &mut TaskContinuation,
    kind: TaskKind,
    refusal: Option<String>,
) {
    let Some(reason) = refusal else {
        return;
    };
    let TaskWork::Provider { instruction } = &mut next.work;
    match kind {
        TaskKind::Goal => {
            instruction
                .push_notice(forge_provider_api::forge::Notice::GoalCompletionRefused { reason });
        }
        TaskKind::Implement => instruction.plan_completion_refusal_record(reason),
        TaskKind::Plan => unreachable!("plan observations settle separately"),
    }
}

/// Continue an unfinished draft or return it to review when its allowance runs out.
fn plan_continuation_decide(
    task: &mut TaskSnapshot,
    exchange: &Exchange,
    progressed: bool,
) -> Result<(Option<TaskKind>, TaskEffects<'static>)> {
    let now_ms = exchange
        .completed_at_ms()
        .context("task exchange has no close time")?;
    let completed = TaskTurnId {
        exchange_ordinal: exchange.ordinal,
        turn_ordinal: exchange.turn.len(),
    };
    let WorkflowSnapshot::Plan { plan } = &mut task.workflow else {
        crate::error::bail!("planning progress requires a Plan task");
    };
    crate::error::ensure!(!plan.paused, "planning task is paused");
    let mut effects = TaskEffects::default();
    let artifact = &mut plan.artifact;

    // Charge the exchange once and resolve an exhausted drafting allowance.
    if progressed {
        artifact.generation.canonical_revision =
            artifact.generation.canonical_revision.saturating_add(1);
    }
    let budget_allows = artifact.generation.observe(progressed);
    let generating = matches!(
        artifact.state,
        PlanState::ConfiguringChecks | PlanState::Generating | PlanState::Revising
    );
    if generating && !budget_allows {
        match artifact.state {
            PlanState::ConfiguringChecks => plan.paused = true,
            PlanState::Revising
                if artifact.model_revision > 0 && artifact.review_digest.is_some() =>
            {
                PlanStateMachine::apply(artifact, PlanEvent::RevisionAbandoned, now_ms)?;
                artifact.generation.reset_no_progress();
                effects.lifecycle.push(PlanLifecycleRecord {
                    title: artifact.title.clone(),
                    anchor: Some(ExchangeAnchor::capture(exchange)),
                    id: uuid::Uuid::new_v4().to_string(),
                    session_id: exchange.session_id.clone(),
                    plan_id: artifact.id.clone(),
                    kind: PlanLifecycleKind::RevisionStopped,
                    model_revision: artifact.model_revision,
                    user_revision: artifact.user_revision,
                    overall_comment: Some(
                        "The planner completed its allowance without resubmitting, so the plan returned to review unchanged."
                            .into(),
                    ),
                    annotation: Vec::new(),
                    question: None,
                    answer: None,
                    created_at_ms: now_ms,
                });
            }
            PlanState::Revising | PlanState::Generating => {
                PlanStateMachine::apply(artifact, PlanEvent::TransitionFailed, now_ms)?;
            }
            PlanState::AwaitingInput
            | PlanState::AwaitingReview
            | PlanState::Accepted
            | PlanState::Rejected
            | PlanState::Cancelled
            | PlanState::Failed => {}
        }
    }

    // Record the next planning input only while drafting can continue.
    let continuation = (generating && budget_allows).then(|| {
        task.turn
            .as_mut()
            .filter(|turn| turn.id.exchange_ordinal == completed.exchange_ordinal)
            .and_then(|turn| turn.continuation.take())
            .filter(|input| input.delivery == TaskInputDelivery::Pending)
            .unwrap_or_else(|| TaskContinuation {
                display: None,
                id: TaskInputId::fresh(),
                work: TaskWork::Provider {
                    instruction: if artifact.state == PlanState::ConfiguringChecks {
                        PlanPrompt::checks_setup(&artifact.request)
                    } else {
                        PlanPrompt::continuation(
                            artifact.generation.budget.turn_count + 1,
                            artifact.generation.budget.max_turn_count,
                        )
                    },
                },
                reason: "The planning exchange ended without submitting a plan".into(),
                delivery: TaskInputDelivery::Pending,
            })
    });
    task.observed_turn = Some(completed.clone());
    task.turn = Some(TaskTurn {
        id: completed,
        continuation,
    });
    if generating && !budget_allows {
        task.renew(now_ms);
    } else {
        task.updated_at_ms = now_ms;
    }
    Ok((Some(TaskKind::Plan), effects))
}
