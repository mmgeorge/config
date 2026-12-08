use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};

use crate::exchange::{Exchange, ExchangeState};
use crate::goal::{ContinuationDecision, GoalState, TurnEvidence};
use crate::plan::{PlanExecutionPromptKind, PlanExecutionState, PlanPrompt};
use crate::storage::TaskEffects;
use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};

use super::{
    Task, TaskContinuation, TaskInputDelivery, TaskInputId, TaskKind, TaskNextAction, TaskRevision,
    TaskSnapshot, TaskStatus, TaskTurn, TaskTurnId, TaskWork, WorkflowSnapshot,
};

/// Retain progress across all turns that contribute to one task-owned exchange.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct TaskExchangeProgress {
    exchange_id: String,
    observation_revision: TaskRevision,
    task_kind: TaskKind,
    progressed: bool,
    refusal: Option<String>,
}

impl TaskExchangeProgress {
    pub(super) fn belongs_to(&self, task: &TaskSnapshot, exchange_id: &str) -> bool {
        self.exchange_id == exchange_id
            && self.observation_revision == task.observation_revision
            && self.task_kind == task.kind()
    }
}

/// Record progress without spending the exchange's continuation allowance.
pub(super) fn retain_progress(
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

/// Decide the current task's successor inside the owning exchange's close transaction.
pub(crate) fn settle_automatic_exchange(
    active: &mut Option<Task>,
    exchange: &Exchange,
    workspace_changed: Option<bool>,
    indexed: bool,
) -> Result<(Option<TaskKind>, TaskEffects<'static>)> {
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
    let model_next = task.next_action() == TaskNextAction::Model;
    task.edit(|task| {
        let progress = task
            .exchange_progress
            .take()
            .expect("exchange close owns progress");
        if exchange.state() != ExchangeState::Complete
            || !matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
            || !task.entry_accepted()
        {
            return Ok((None, TaskEffects::default()));
        }
        if task.kind() == TaskKind::Plan {
            let (_, _, effects) = super::controller::apply_plan_observation(
                task,
                &completed,
                exchange,
                progress.progressed,
                now_ms,
            )?;
            return Ok((Some(TaskKind::Plan), effects));
        }
        let evidence = TurnEvidence {
            workspace_changed: workspace_changed.unwrap_or(progress.progressed),
            ..Default::default()
        };
        let decision = match &mut task.workflow {
            WorkflowSnapshot::Goal { goal } => {
                crate::goal::observe(&mut goal.state, &mut goal.continuation, evidence)
            }
            WorkflowSnapshot::Implement { execution } => {
                if execution.record.state != PlanExecutionState::Active {
                    return Ok((None, TaskEffects::default()));
                }
                let mut state = GoalState::Active;
                let decision =
                    crate::goal::observe(&mut state, &mut execution.continuation, evidence);
                if state == GoalState::Stalled {
                    execution.record.state = PlanExecutionState::Stalled;
                }
                decision
            }
            WorkflowSnapshot::Plan { .. } => unreachable!("plan observations settle separately"),
        };
        task.record_observation(&previous, now_ms);
        let kind = task.kind();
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
            Some(existing.unwrap_or_else(|| continuation(kind, progress.refusal)))
        } else {
            None
        };
        task.turn = Some(TaskTurn {
            id: completed,
            continuation,
        });
        let mut effects = TaskEffects::default();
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

fn continuation(kind: TaskKind, refusal: Option<String>) -> TaskContinuation {
    let (mut instruction, reason) = match kind {
        TaskKind::Goal => (
            crate::plan::task_step(forge_provider_api::forge::TaskStep::GoalContinue),
            "The active task requires another exchange",
        ),
        TaskKind::Implement => (
            PlanPrompt::execution(PlanExecutionPromptKind::Continue),
            "The accepted plan requires another execution phase",
        ),
        TaskKind::Plan => unreachable!("plan observations settle separately"),
    };
    if let Some(reason) = refusal {
        instruction
            .push_notice(forge_provider_api::forge::Notice::GoalCompletionRefused { reason });
    }
    TaskContinuation {
        id: TaskInputId::fresh(),
        reason: reason.into(),
        display: None,
        delivery: TaskInputDelivery::Pending,
        work: TaskWork::Provider { instruction },
    }
}
