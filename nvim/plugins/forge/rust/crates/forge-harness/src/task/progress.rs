use serde::{Deserialize, Serialize};

use super::{GoalRequest, TaskKind, TaskRevision, TaskSnapshot, TaskTurnId};

/// Retain progress across all turns that contribute to one task-owned exchange.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct TaskExchangeProgress {
    exchange_id: String,
    #[serde(rename = "observation_revision")]
    turn_revision: TaskRevision,
    task_kind: TaskKind,
    pub(crate) progressed: bool,
    pub(crate) refusal: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) goal_request: Option<(TaskTurnId, GoalRequest)>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(crate) required_answer: bool,
}

impl TaskExchangeProgress {
    /// Check the exchange and task turn that observed the progress.
    pub(crate) fn belongs_to(&self, task: &TaskSnapshot, exchange_id: &str) -> bool {
        self.exchange_id == exchange_id
            && self.turn_revision == task.turn_revision
            && self.task_kind == task.kind()
    }
}

/// Record progress without spending the exchange's continuation allowance.
pub(crate) fn exchange_progress_record(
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
            turn_revision: task.turn_revision.clone(),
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
pub(crate) fn question_gate_record(task: &mut TaskSnapshot, exchange_id: &str) {
    exchange_progress_record(task, exchange_id, false, None);
    if let Some(progress) = task.exchange_progress.as_mut() {
        progress.required_answer = true;
    }
}

/// Record a checked completion or blocking request for this exchange.
pub(crate) fn goal_request_record(
    task: &mut TaskSnapshot,
    turn: &TaskTurnId,
    request: &GoalRequest,
) {
    if let Some(progress) = task.exchange_progress.as_mut() {
        progress.goal_request = Some((turn.clone(), request.clone()));
    }
}
