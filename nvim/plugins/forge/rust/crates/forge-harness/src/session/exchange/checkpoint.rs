//! Save the opening workspace baseline before the provider can run tools.

use super::start::Opening;
use super::*;
use crate::session::checkpoints::{CheckpointRecord, CheckpointTask};
use crate::task::{Task, TaskEvent, TaskPermit, WorkflowSnapshot};

pub(crate) struct OpeningCheckpointJob {
    session_id: String,
    workspace: String,
    exchange_id: forge_provider_api::ExchangeId,
    capture: Capture,
}

enum Capture {
    Initial(CheckpointTask),
    Task(Box<plan_execution::WorkspaceCaptureJob>, TaskPermit),
}

pub(crate) struct OpeningCheckpoint {
    session_id: String,
    workspace: String,
    exchange_id: forge_provider_api::ExchangeId,
    task: Option<TaskPermit>,
    checkpoint: Result<CheckpointRecord>,
}

impl Session {
    /// Reuse the exchange's pending capture for the task's first checkpoint.
    pub(super) fn opening_checkpoint(
        &mut self,
        opening: &Opening<'_>,
    ) -> Result<Option<OpeningCheckpointJob>> {
        let staged = opening
            .draft
            .prepared_prompt
            .as_ref()
            .context("checkpoint has no exchange")?;
        let active = self.exchange.as_mut().context("checkpoint has no active")?;
        crate::error::ensure!(
            active.exchange_id == staged.exchange_id,
            "checkpoint belongs to a different exchange"
        );
        let executing = staged.mode == PromptMode::ExecutePlan;
        let task = self
            .tasks
            .current()?
            .filter(|task| baseline_event(task, executing).is_some());
        let capture = if (executing || task.is_some())
            && let Some(job) = active.checkpoint.take()
        {
            Capture::Initial(job)
        } else if let Some(task) = task {
            Capture::Task(Box::new(self.prepare_workspace_capture()), task.permit())
        } else {
            return Ok(None);
        };
        Ok(Some(OpeningCheckpointJob {
            session_id: self.info.id.clone(),
            workspace: self.info.workspace.clone(),
            exchange_id: staged.exchange_id.clone(),
            capture,
        }))
    }

    pub(super) fn save_opening_checkpoint(
        &mut self,
        opening: &mut Opening<'_>,
        result: OpeningCheckpoint,
    ) -> Result<()> {
        let staged = opening
            .draft
            .prepared_prompt
            .as_ref()
            .context("checkpoint has no exchange")?;
        crate::error::ensure!(
            result.session_id == self.info.id
                && result.workspace == self.info.workspace
                && result.exchange_id == staged.exchange_id,
            "session or exchange changed during checkpoint capture"
        );
        if let Some(permit) = result.task {
            return self.save_task_checkpoint(permit, result.checkpoint?);
        }
        crate::error::ensure!(
            self.waiting_exchange_id() == Some(result.exchange_id.as_str()),
            "exchange changed during checkpoint capture"
        );
        self.update_waiting_exchange(|session, active| {
            let checkpoint = result.checkpoint.and_then(|checkpoint| {
                if let Some(permit) = &active.task_permit {
                    permit.validate(session.tasks.current()?.as_ref())?;
                }
                Ok(checkpoint)
            });
            session.save_active_checkpoint(active, checkpoint)
        })
    }

    fn save_task_checkpoint(
        &mut self,
        permit: TaskPermit,
        checkpoint: CheckpointRecord,
    ) -> Result<()> {
        let task = self
            .tasks
            .current()?
            .context("workspace task was removed")?;
        permit.validate(Some(&task))?;
        let event = baseline_event(&task, true).context("task baseline changed during capture")?;
        let id = self.store.checkpoint_identity(&checkpoint)?;
        let event = event(id.clone());
        let saved = Arc::new(CheckpointRecord {
            id,
            ..checkpoint.clone()
        });
        self.tasks.apply_with_records(
            &mut self.store,
            &permit,
            event,
            crate::history::TaskRecords {
                checkpoint: vec![checkpoint],
                ..Default::default()
            },
            self.clock.now_ms(),
        )?;
        self.task_checkpoint = Some(saved);
        Ok(())
    }

    /// Release waiting tools on both success and failure.
    pub(in crate::session) fn save_active_checkpoint(
        &mut self,
        active: &mut ActiveExchange,
        result: Result<CheckpointRecord>,
    ) -> Result<()> {
        let permit = active.task_permit.clone();
        let saved = result.and_then(|checkpoint| {
            self.save_exchange_checkpoint(active.record_mut(), permit.as_ref(), checkpoint)
        });
        active.release_tools(&saved);
        saved
    }

    fn save_exchange_checkpoint(
        &mut self,
        exchange: &mut Exchange,
        permit: Option<&TaskPermit>,
        mut checkpoint: CheckpointRecord,
    ) -> Result<()> {
        crate::error::ensure!(
            crate::workspace::same(&checkpoint.workspace, &self.info.workspace),
            "initial checkpoint crossed a worktree boundary"
        );
        // Keep the task's change baseline even while its first input awaits provider acceptance.
        let task = self.tasks.current()?;
        let scope = exchange
            .check_scope_id
            .as_deref()
            .or_else(|| task.as_ref().map(|task| task.id.as_str()))
            .unwrap_or(&exchange.id)
            .to_owned();
        checkpoint.id = self.store.checkpoint_identity(&checkpoint)?;
        let id = self
            .store
            .save_initial_checkpoint(&checkpoint, exchange, &scope)?;
        let checkpoint = Arc::new(checkpoint);
        if let Some(edits) = &mut self.edits {
            edits.baseline = Some(Arc::clone(&checkpoint));
        }
        exchange.check_scope_id = Some(scope);
        exchange.checkpoint_before = Some(id.clone());
        let Some(task) = task else { return Ok(()) };
        // A pending implementation entry has no callback permit until the provider accepts it.
        // Its unique input ID already ties this opening checkpoint to the task.
        let for_task = permit.is_some_and(|permit| permit.task_id() == &task.id)
            || task.pending_entry().is_some_and(|entry| {
                exchange.input_message_id.as_deref() == Some(entry.id.as_str())
            });
        if let Some(event) = baseline_event(&task, for_task) {
            self.tasks.apply(
                &mut self.store,
                &task.permit(),
                event(id),
                self.clock.now_ms(),
            )?;
            self.task_checkpoint = Some(checkpoint);
        }
        Ok(())
    }
}

impl OpeningCheckpointJob {
    pub(super) async fn run(self) -> OpeningCheckpoint {
        let (task, checkpoint) = match self.capture {
            Capture::Initial(job) => (
                None,
                job.finish().await.context("initial checkpoint failed"),
            ),
            Capture::Task(capture, permit) => (Some(permit), capture.run().await),
        };
        OpeningCheckpoint {
            session_id: self.session_id,
            workspace: self.workspace,
            exchange_id: self.exchange_id,
            task,
            checkpoint,
        }
    }
}

fn baseline_event(task: &Task, executing: bool) -> Option<fn(String) -> TaskEvent> {
    match &task.workflow {
        WorkflowSnapshot::Implement { execution }
            if executing && execution.record.baseline_checkpoint.is_none() =>
        {
            Some(TaskEvent::ExecutionBaselineCaptured)
        }
        WorkflowSnapshot::Goal { goal } if goal.workspace_checkpoint.is_none() => {
            Some(TaskEvent::GoalWorkspaceCaptured)
        }
        _ => None,
    }
}
