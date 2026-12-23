//! Capture admission checkpoints outside session state ownership and commit under task authority.

use crate::session::state::*;

/// Own the initial barrier or the task's first workspace observation.
pub(crate) struct AdmissionWorkspaceJob {
    session_id: String,
    workspace: String,
    exchange_id: String,
    work: WorkspaceWork,
}

enum WorkspaceWork {
    Initial(crate::session::checkpoints::CheckpointTask),
    Task {
        capture: Box<plan_execution::WorkspaceCaptureJob>,
        permit: crate::session::tasks::TaskPermit,
        purpose: WorkspacePurpose,
    },
}

enum WorkspacePurpose {
    ExecutionBaseline { execution_id: String },
    GoalObservation,
}

/// Retain capture identity even when checkpoint acquisition fails.
pub(crate) struct AdmissionWorkspaceResult {
    session_id: String,
    workspace: String,
    exchange_id: String,
    owner: WorkspaceOwner,
    checkpoint: Result<crate::session::checkpoints::CheckpointRecord>,
}

enum WorkspaceOwner {
    Initial,
    Task {
        permit: crate::session::tasks::TaskPermit,
        purpose: WorkspacePurpose,
    },
}

impl AdmissionWorkspaceJob {
    /// Collect the owned capture before returning its identity and outcome to the session state.
    pub(crate) async fn run(self) -> AdmissionWorkspaceResult {
        let Self {
            session_id,
            workspace,
            exchange_id,
            work,
        } = self;
        let (owner, checkpoint) = match work {
            WorkspaceWork::Initial(mut task) => {
                let checkpoint = (&mut task.0)
                    .await
                    .context("initial checkpoint worker failed")
                    .and_then(|result| result.map_err(crate::error::HarnessError::from));
                (WorkspaceOwner::Initial, checkpoint)
            }
            WorkspaceWork::Task {
                capture,
                permit,
                purpose,
            } => (
                WorkspaceOwner::Task { permit, purpose },
                capture.run().await,
            ),
        };
        AdmissionWorkspaceResult {
            session_id,
            workspace,
            exchange_id,
            owner,
            checkpoint,
        }
    }
}

impl SessionState {
    /// Prepare the next required workspace barrier before provider submission.
    pub(crate) fn prepare_foreground_workspace(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<ForegroundAction>> {
        if admission.workspace_prepared {
            return Ok(None);
        }
        let staged = admission
            .staged_interaction
            .as_ref()
            .context("workspace preparation has no exchange")?;
        let runtime = self
            .exchange_runtime
            .as_mut()
            .context("workspace preparation has no runtime")?;
        crate::error::ensure!(
            runtime.exchange_id == staged.exchange.id,
            "workspace preparation crosses exchange ownership"
        );
        let goal_needs_baseline = matches!(
            self.task_controller.current()?.as_ref().map(|task| &task.workflow),
            Some(crate::session::tasks::WorkflowSnapshot::Goal { goal }) if goal.observed_checkpoint.is_none()
        );
        let work = if (staged.mode == PromptMode::ExecutePlan || goal_needs_baseline)
            && runtime.checkpoint.is_some()
        {
            WorkspaceWork::Initial(runtime.checkpoint.take().expect("checkpoint checked above"))
        } else {
            let Some(task) = self.task_controller.current()? else {
                return Ok(None);
            };
            let purpose = match &task.workflow {
                crate::session::tasks::WorkflowSnapshot::Implement { execution }
                    if staged.mode == PromptMode::ExecutePlan
                        && execution.record.baseline_checkpoint.is_none() =>
                {
                    WorkspacePurpose::ExecutionBaseline {
                        execution_id: execution.record.id.clone(),
                    }
                }
                crate::session::tasks::WorkflowSnapshot::Goal { goal }
                    if goal.observed_checkpoint.is_none() =>
                {
                    WorkspacePurpose::GoalObservation
                }
                crate::session::tasks::WorkflowSnapshot::Implement { .. }
                | crate::session::tasks::WorkflowSnapshot::Goal { .. }
                | crate::session::tasks::WorkflowSnapshot::Plan { .. } => return Ok(None),
            };
            WorkspaceWork::Task {
                capture: Box::new(self.prepare_workspace_capture()),
                permit: task.permit(),
                purpose,
            }
        };
        let job = AdmissionWorkspaceJob {
            session_id: self.session.id.clone(),
            workspace: self.session.workspace.clone(),
            exchange_id: staged.exchange.id.clone(),
            work,
        };
        Ok(Some(ForegroundAction::Effect(
            ForegroundJob::AdmissionWorkspace(job),
        )))
    }

    /// Commit one capture only while its session, exchange, and admitting task remain current.
    pub(crate) fn complete_foreground_workspace(
        &mut self,
        admission: &mut ForegroundAdmission,
        result: AdmissionWorkspaceResult,
    ) -> Result<()> {
        let AdmissionWorkspaceResult {
            session_id,
            workspace,
            exchange_id,
            owner,
            checkpoint,
        } = result;
        let staged = admission
            .staged_interaction
            .as_mut()
            .context("workspace completion has no exchange")?;
        crate::error::ensure!(
            session_id == self.session.id
                && workspace == self.session.workspace
                && exchange_id == staged.exchange.id,
            "workspace capture authority changed before commit"
        );
        match owner {
            WorkspaceOwner::Initial => {
                let mut runtime = self
                    .exchange_runtime
                    .take()
                    .context("initial checkpoint runtime is missing")?;
                let result = if runtime.exchange_id == exchange_id {
                    let checkpoint = (|| {
                        if let Some(permit) = &runtime.task_permit {
                            permit.validate(self.task_controller.current()?.as_ref())?;
                        }
                        checkpoint
                    })();
                    self.finish_initial_checkpoint(&mut runtime, &mut staged.exchange, checkpoint)
                } else {
                    Err(crate::error::HarnessError::Rejected(
                        "initial checkpoint owner changed before commit".to_string(),
                    ))
                };
                self.exchange_runtime = Some(runtime);
                result
            }
            WorkspaceOwner::Task { permit, purpose } => {
                let task = self
                    .task_controller
                    .current()?
                    .context("workspace task was removed")?;
                permit.validate(Some(&task))?;
                let event: fn(String) -> crate::session::tasks::TaskEvent = match purpose {
                    WorkspacePurpose::ExecutionBaseline { execution_id } => {
                        let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
                            &task.workflow
                        else {
                            return Err(crate::session::tasks::StaleTask.into());
                        };
                        crate::error::ensure!(
                            execution.record.id == execution_id
                                && execution.record.baseline_checkpoint.is_none(),
                            "execution baseline changed during capture"
                        );
                        crate::session::tasks::TaskEvent::ExecutionBaselineCaptured
                    }
                    WorkspacePurpose::GoalObservation => {
                        crate::error::ensure!(
                            matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Goal { goal }
                            if goal.observed_checkpoint.is_none()),
                            "goal observation changed during capture"
                        );
                        crate::session::tasks::TaskEvent::GoalWorkspaceObserved
                    }
                };
                let checkpoint = checkpoint?;
                let checkpoint_id = self.store.checkpoint_identity(&checkpoint)?;
                let event = event(checkpoint_id.clone());
                let committed = Arc::new(crate::session::checkpoints::CheckpointRecord {
                    id: checkpoint_id,
                    ..checkpoint.clone()
                });
                self.task_controller.apply_with_effects(
                    &mut self.store,
                    &permit,
                    event,
                    crate::history::TaskEffects {
                        checkpoint: vec![checkpoint],
                        ..Default::default()
                    },
                    self.clock.now_ms(),
                )?;
                self.resident_task_checkpoint = Some(committed);
                admission.workspace_prepared = true;
                Ok(())
            }
        }
    }
}
