//! Capture execution progress without borrowing the session state and commit only current evidence.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use super::{Session, plan_execution};
use crate::error::{Context, Result};
use crate::session::Exchange;

/// Own the accepted design, observation fence, and workspace inputs for a completed turn.
pub(crate) struct PlanProgressJob {
    files: Arc<crate::session::planning::PlanFileStore>,
    session_id: String,
    workspace: PathBuf,
    before: crate::session::planning::PlanExecutionRecord,
    permit: crate::session::tasks::TaskPermit,
}

/// Retain the captured authority with a fully computed progress observation.
pub(crate) struct PlanProgressResult {
    session_id: String,
    workspace: PathBuf,
    before: crate::session::planning::PlanExecutionRecord,
    execution: crate::session::planning::PlanExecutionRecord,
    permit: crate::session::tasks::TaskPermit,
    document: crate::session::planning::PlanDocument,
    changed: bool,
}

impl PlanProgressJob {
    /// Scan the accepted design and command evidence independently of session state ownership.
    pub(crate) async fn run(self) -> Result<PlanProgressResult> {
        tokio::task::spawn_blocking(move || self.scan())
            .await
            .context("execution progress scan worker failed")?
    }

    fn scan(self) -> Result<PlanProgressResult> {
        let Self {
            files,
            session_id,
            workspace,
            before,
            permit,
        } = self;
        let submitted =
            files.read_submitted_document(&session_id, &before.plan_id, before.revision)?;
        let design = submitted.design.context("execution requires a semantic design")?;
        let progress = crate::session::planning::comparison::scan_progress(&design, &workspace)?;
        let document = files.read_working_document(&session_id, &before.plan_id)?;
        let mut execution = before.clone();
        let changed = execution.scanned_sources != progress.source_digest;
        execution.scanned_sources = progress.source_digest.clone();
        execution.scanned_draft_version = document.version;
        execution.progress = progress;
        if execution.baseline_checkpoint.is_none() {
            execution
                .progress
                .warning
                .push(plan_execution::CHECKPOINT_WARNING.into());
        }
        Ok(PlanProgressResult {
            session_id,
            workspace,
            before,
            execution,
            permit,
            document,
            changed,
        })
    }
}

impl Session {
    /// Capture the exact execution observation before scanning a completed turn.
    pub(crate) fn prepare_plan_progress(
        &self,
        _interaction: &Exchange,
    ) -> Result<Option<PlanProgressJob>> {
        let Some(task) = self.tasks.current()? else {
            return Ok(None);
        };
        let Some(record) = self.execution_record(&task)? else {
            return Ok(None);
        };
        Ok(Some(PlanProgressJob {
            files: self.observer.plan_file.clone(),
            session_id: self.info.id.clone(),
            workspace: PathBuf::from(&self.info.workspace),
            before: record.clone(),
            permit: task.permit(),
        }))
    }

    /// Commit progress only while task, execution observations, and working document remain current.
    pub(crate) fn commit_plan_progress(&mut self, result: PlanProgressResult) -> Result<bool> {
        let PlanProgressResult {
            session_id,
            workspace,
            before,
            execution,
            permit,
            document,
            changed,
        } = result;
        crate::error::ensure!(
            session_id == self.info.id
                && workspace.as_path() == Path::new(&self.info.workspace),
            "execution progress crossed session ownership"
        );
        let task = self
            .tasks
            .current()?
            .context("execution disappeared during progress capture")?;
        let record = self
            .execution_record(&task)?
            .context("execution disappeared during progress capture")?;
        permit.validate(Some(&task))?;
        if !(record.id == before.id
            && record.generation == before.generation
            && record.revision == before.revision
            && record.state == before.state
            && record.baseline_checkpoint == before.baseline_checkpoint
            && record.workspace_checkpoint == before.workspace_checkpoint
            && record.scanned_draft_version == before.scanned_draft_version
            && record.scanned_sources == before.scanned_sources)
        {
            return Err(crate::session::tasks::StaleTaskError.into());
        }
        self.tasks.apply_with_plan_document(
            &mut self.store,
            &permit,
            self.observer.plan_file.guard_working_document(&document),
            crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(execution)),
            crate::history::TaskRecords::default(),
            self.clock.now_ms(),
        )?;
        Ok(changed)
    }
}
