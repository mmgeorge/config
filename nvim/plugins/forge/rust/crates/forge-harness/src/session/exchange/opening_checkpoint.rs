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

/// Reuse the exchange's pending capture for the task's first checkpoint.
pub(super) fn opening_checkpoint(
    session: &mut Session,
    opening: &Opening<'_>,
) -> Result<Option<OpeningCheckpointJob>> {
    let staged = opening
        .draft
        .prepared_prompt
        .as_ref()
        .context("checkpoint has no exchange")?;
    let active = session.exchange.as_mut().context("checkpoint has no active")?;
    crate::error::ensure!(
        active.exchange_id == staged.exchange_id,
        "checkpoint belongs to a different exchange"
    );
    let executing = staged.mode == PromptMode::ExecutePlan;
    let task = session
        .tasks
        .current()?
        .filter(|task| baseline_event(task, executing).is_some());
    let capture = if (executing || task.is_some())
        && let Some(job) = active.checkpoint.take()
    {
        Capture::Initial(job)
    } else if let Some(task) = task {
        Capture::Task(Box::new(crate::session::plan_execution::prepare_workspace_capture(session)), task.permit())
    } else {
        return Ok(None);
    };
    Ok(Some(OpeningCheckpointJob {
        session_id: session.info.id.clone(),
        workspace: session.info.workspace.clone(),
        exchange_id: staged.exchange_id.clone(),
        capture,
    }))
}

pub(super) fn save_opening_checkpoint(
    session: &mut Session,
    opening: &mut Opening<'_>,
    result: OpeningCheckpoint,
) -> Result<()> {
    let staged = opening
        .draft
        .prepared_prompt
        .as_ref()
        .context("checkpoint has no exchange")?;
    crate::error::ensure!(
        result.session_id == session.info.id
            && result.workspace == session.info.workspace
            && result.exchange_id == staged.exchange_id,
        "session or exchange changed during checkpoint capture"
    );
    if let Some(permit) = result.task {
        return save_task_checkpoint(session, permit, result.checkpoint?);
    }
    crate::error::ensure!(
        super::open_exchange::waiting_exchange_id(session) == Some(result.exchange_id.as_str()),
        "exchange changed during checkpoint capture"
    );
    super::open_exchange::update_waiting_exchange(session, |session, active| {
        let checkpoint = result.checkpoint.and_then(|checkpoint| {
            if let Some(permit) = &active.task_permit {
                permit.validate(session.tasks.current()?.as_ref())?;
            }
            Ok(checkpoint)
        });
        save_active_checkpoint(session, active, checkpoint)
    })
}

fn save_task_checkpoint(
    session: &mut Session,
    permit: TaskPermit,
    checkpoint: CheckpointRecord,
) -> Result<()> {
    let task = session
        .tasks
        .current()?
        .context("workspace task was removed")?;
    permit.validate(Some(&task))?;
    let event = baseline_event(&task, true).context("task baseline changed during capture")?;
    let id = forge_history::artifact::checkpoint_identity(&checkpoint)?;
    let event = event(id.clone());
    let saved = Arc::new(CheckpointRecord {
        id,
        ..checkpoint.clone()
    });
    session.tasks.apply_with_records(
        &mut session.store,
        &permit,
        event,
        crate::history::TaskRecords {
            checkpoint: vec![checkpoint],
            ..Default::default()
        },
        session.clock.now_ms(),
    )?;
    session.task_checkpoint = Some(saved);
    Ok(())
}

/// Release waiting tools on both success and failure.
pub(in crate::session) fn save_active_checkpoint(
    session: &mut Session,
    active: &mut ActiveExchange,
    result: Result<CheckpointRecord>,
) -> Result<()> {
    let permit = active.task_permit.clone();
    let saved = result.and_then(|checkpoint| {
        save_exchange_checkpoint(session, active.record_mut(), permit.as_ref(), checkpoint)
    });
    active.release_tools(&saved);
    saved
}

fn save_exchange_checkpoint(
    session: &mut Session,
    exchange: &mut Exchange,
    permit: Option<&TaskPermit>,
    mut checkpoint: CheckpointRecord,
) -> Result<()> {
    crate::error::ensure!(
        crate::workspace::same(&checkpoint.workspace, &session.info.workspace),
        "initial checkpoint crossed a worktree boundary"
    );
    // Keep the task's change baseline even while its first input awaits provider acceptance.
    let task = session.tasks.current()?;
    let scope = exchange
        .check_scope_id
        .as_deref()
        .or_else(|| task.as_ref().map(|task| task.id.as_str()))
        .unwrap_or(&exchange.id)
        .to_owned();
    checkpoint.id = forge_history::artifact::checkpoint_identity(&checkpoint)?;
    let id = session
        .store
        .save_initial_checkpoint(&checkpoint, exchange, &scope)?;
    let checkpoint = Arc::new(checkpoint);
    if let Some(edits) = &mut session.edits {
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
        session.tasks.apply(
            &mut session.store,
            &task.permit(),
            event(id),
            session.clock.now_ms(),
        )?;
        session.task_checkpoint = Some(checkpoint);
    }
    Ok(())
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

/// Transfer an uncollected baseline to the registry if its request waiter disappears.
pub(super) struct AbortedCheckpoint {
    task: Option<CheckpointTask>,
    registry: Arc<crate::session::provider::ProviderRuntime>,
}

impl AbortedCheckpoint {
    /// Stop the baseline while retaining its handle until an explicit join.
    pub(super) fn new(
        task: CheckpointTask,
        registry: Arc<crate::session::provider::ProviderRuntime>,
    ) -> Self {
        task.abort();
        Self { task: Some(task), registry }
    }

    /// Bound request waiting while leaving incomplete work owned for drop recovery.
    pub(super) async fn collect(mut self) -> Result<()> {
        let task = self.task.as_mut().expect("checkpoint capture is still owned");
        match tokio::time::timeout(std::time::Duration::from_secs(30), task.join()).await {
            Ok(result) => {
                self.task.take();
                result.map_err(Into::into)
            }
            Err(source) => Err(
                crate::session::checkpoints::CheckpointCaptureError::CollectionDeadline { source }.into(),
            ),
        }
    }
}

impl Drop for AbortedCheckpoint {
    fn drop(&mut self) {
        let Some(mut task) = self.task.take() else {
            return;
        };
        if let Err(error) = self
            .registry
            .retain_work(async move { task.join().await.map_err(crate::session::provider::threads::RetainedWorkError::Checkpoint) })
        {
            self.registry.record_work_failure(error);
        }
    }
}
