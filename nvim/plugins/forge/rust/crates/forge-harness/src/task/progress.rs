//! Track an open exchange's task progress in memory until the exchange closes.

use std::sync::Arc;

use forge_checkpoint::CheckpointRecord;

use super::{GoalRequest, TaskKind, TaskRevision, TaskSnapshot, TaskTurnId, WorkflowSnapshot};
use crate::error::Result;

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
    pub(crate) workspace: Option<Arc<CheckpointRecord>>,
}

impl TaskSnapshot {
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
}
