//! Record what a finished turn achieved for its goal or plan execution.

use super::session_changes::SessionChanges;
use super::*;
use crate::task::progress::TaskTurnEvidence;
use crate::task::{
    GoalRequest, GoalTermination, Task, TaskKind, TaskPermit, TaskTurnId, WorkflowSnapshot,
};
use task_progress::{
    GOAL_WORKSPACE_BUSY, GoalProgressJob, GoalProgressResult, GoalWorkspace, PlannedSourcesJob,
};

/// What remains before the turn's report is complete.
pub(super) enum ReportStep {
    /// Refuse further tool changes. Nothing else is owed.
    Seal,
    /// Show the recorded progress.
    Send(PendingUpdates),
    CaptureGoal(Box<GoalProgressJob>),
    CapturePlannedSources {
        job: PlannedSourcesJob,
        permit: TaskPermit,
    },
}

/// Run the remaining capture, show its result, then refuse further tool changes.
pub(super) async fn finish_report(session: &SessionChanges, step: ReportStep) -> Result<()> {
    let updates = match step {
        ReportStep::Seal => None,
        ReportStep::Send(updates) => Some(updates),
        ReportStep::CaptureGoal(capture) => {
            let progress = capture.run().await?;
            session
                .finish(move |session, finishing| {
                    commit_workspace_progress(session, finishing, progress)
                })
                .await?
        }
        ReportStep::CapturePlannedSources { job, permit } => {
            let sources = job.run().await?;
            session
                .finish(move |session, finishing| {
                    record_implementation_turn(session, finishing, &permit, sources)
                })
                .await?
        }
    };
    if let Some(updates) = updates {
        session.send(updates).await?;
    }
    session.finish(seal_report).await
}

fn seal_report(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<()> {
    let staged = finishing
        .finished
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    save_metadata_and_seal(
        session,
        &finishing.running.turn.settlement(),
        &staged.expected_mutations,
    )
}

/// Choose the evidence to capture, or wait for the answer a goal request depends on.
pub(super) fn next_report_step(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
) -> Result<Option<ReportStep>> {
    if finishing.finished.waiting_for_answer && !session.goal_answer_arrived(finishing)? {
        return Ok(None);
    }
    let Finishing {
        active,
        running,
        finished,
        ..
    } = finishing;
    let exchange = active.record();
    let staged = finished
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    let plans_without_changes =
        matches!(staged.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            && staged.expected_mutations.is_empty()
            && staged.output.goal_request.is_none();
    // A stopped turn has no goal evidence. A configuration restart also keeps the same
    // remaining turn count.
    if finished.goal_request_rejected
        || plans_without_changes
        || running.turn.pausing()
        || finished.outcome.is_err()
    {
        return Ok(Some(ReportStep::Seal));
    }
    if waits_for_user(session, exchange) {
        if staged.output.goal_request.is_some() && !exchange.requires_user_input() {
            finished.waiting_for_answer = true;
            running.questions.enabled = true;
            return Ok(None);
        }
        return Ok(Some(ReportStep::Seal));
    }
    let permit = staged
        .output
        .goal_request
        .as_ref()
        .map(|goal_request| &goal_request.permit)
        .or_else(|| running.plan.task.as_ref().map(|task| &task.permit));
    let Some(permit) = permit.cloned() else {
        return Ok(Some(ReportStep::Seal));
    };
    let task = session.tasks.current()?.filter(|task| {
        task.kind() != TaskKind::Plan
            && permit.validate_turn(Some(task)).is_ok()
            // A newer provider result repeats these steps for the same turn.
            && !task.turn_recorded(&latest_turn(exchange))
    });
    match task {
        Some(task) => capture_progress(session, finishing, &task, permit).map(Some),
        None => Ok(Some(ReportStep::Seal)),
    }
}

/// Get the ID of the exchange's latest turn.
pub(super) fn latest_turn(exchange: &Exchange) -> TaskTurnId {
    TaskTurnId {
        exchange_ordinal: exchange.ordinal,
        turn_ordinal: exchange.turn.len(),
    }
}

impl Session {
    /// Check whether every question that holds the goal request has its answer.
    fn goal_answer_arrived(&mut self, finishing: &mut Finishing<'_>) -> Result<bool> {
        if let Some(discussion) = finishing.input.question_discussion.take() {
            self.finish_question_discussion(discussion)?;
        }
        self.restore_question_state(finishing.active.record_mut())?;
        let exchange = finishing.active.record();
        if self.view.questions.snapshot().required_pending()
            || exchange.awaiting_input()
            || self.question_model.is_some()
        {
            finishing.running.questions.enabled = true;
            return Ok(false);
        }
        finishing.finished.waiting_for_answer = false;
        Ok(true)
    }
}

fn waits_for_user(session: &Session, exchange: &Exchange) -> bool {
    exchange.requires_user_input()
        || exchange.awaiting_input()
        || session.view.questions.snapshot().required_pending()
        || session.question_model.is_some()
}

fn capture_progress(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
    task: &Task,
    permit: TaskPermit,
) -> Result<ReportStep> {
    match &task.workflow {
        // The exchange close compares its Git checkpoints to measure progress.
        WorkflowSnapshot::Goal { .. }
            if session.checkpoint.is_some() && goal_request(finishing).is_none() => {}
        WorkflowSnapshot::Implement { .. } if session.checkpoint.is_some() => {}
        WorkflowSnapshot::Goal { goal } => {
            let previous = goal
                .workspace_checkpoint
                .as_ref()
                .map(|id| {
                    session
                        .task_checkpoint
                        .as_ref()
                        .filter(|checkpoint| checkpoint.id == *id)
                        .cloned()
                        .context("goal workspace checkpoint is missing from the session")
                })
                .transpose()?;
            return Ok(ReportStep::CaptureGoal(Box::new(GoalProgressJob {
                capture: session.prepare_workspace_capture(),
                unprotected_capture: session.prepare_workspace_capture(),
                previous,
                permit,
            })));
        }
        WorkflowSnapshot::Implement { execution } => {
            return Ok(ReportStep::CapturePlannedSources {
                job: PlannedSourcesJob {
                    files: Arc::clone(&session.view.plan_file),
                    session_id: session.info.id.clone(),
                    workspace: PathBuf::from(&session.info.workspace),
                    plan_id: execution.record.plan_id.clone(),
                    revision: execution.record.revision,
                },
                permit,
            });
        }
        WorkflowSnapshot::Plan { .. } => return Ok(ReportStep::Seal),
    }
    let evidence = TaskTurnEvidence {
        // Used only when the closing checkpoint fails. An unmeasured turn must not count as stalled.
        progressed: matches!(task.workflow, WorkflowSnapshot::Implement { .. }),
        goal_request: goal_request(finishing),
        ..Default::default()
    };
    let updates = record_turn(session, finishing, &permit, evidence)?;
    Ok(updates.map_or(ReportStep::Seal, ReportStep::Send))
}

fn goal_request<'finished>(finishing: &'finished Finishing<'_>) -> Option<&'finished GoalRequest> {
    finishing
        .finished
        .staged
        .as_ref()?
        .output
        .goal_request
        .as_ref()
}

/// Record whether an implementation turn changed the planned files.
fn record_implementation_turn(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
    permit: &TaskPermit,
    sources: HashMap<String, String>,
) -> Result<Option<PendingUpdates>> {
    // A task the user replaced while this turn ran no longer owns its evidence, and the turn
    // settles normally without it.
    if permit
        .validate_turn(session.tasks.current()?.as_ref())
        .is_err()
    {
        return Ok(None);
    }
    let progressed = session.planned_sources != sources;
    session.planned_sources = sources;
    record_turn(
        session,
        finishing,
        permit,
        TaskTurnEvidence {
            progressed,
            goal_request: goal_request(finishing),
            ..Default::default()
        },
    )
}

/// Apply captured workspace and goal evidence only to the still-current task owner.
fn commit_workspace_progress(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
    progress: GoalProgressResult,
) -> Result<Option<PendingUpdates>> {
    let GoalProgressResult {
        workspace,
        changed,
        permit,
    } = progress;
    // The task changed while the workspace was captured; the turn settles without evidence.
    if permit
        .validate_turn(session.tasks.current()?.as_ref())
        .is_err()
    {
        return Ok(None);
    }
    let goal_request = goal_request(finishing);
    let refusal = goal_request
        .filter(|request| {
            request.termination == GoalTermination::Complete
                && matches!(workspace, GoalWorkspace::Unprotected { .. })
        })
        .map(|_| GOAL_WORKSPACE_BUSY.to_owned());
    let mut checkpoint = workspace.checkpoint().clone();
    checkpoint.id = session.store.checkpoint_identity(&checkpoint)?;
    let checkpoint = Arc::new(checkpoint);
    let updates = record_turn(
        session,
        finishing,
        &permit,
        TaskTurnEvidence {
            progressed: changed,
            goal_request,
            refusal,
            workspace: Some(Arc::clone(&checkpoint)),
        },
    )?;
    if updates.is_some() {
        session.task_checkpoint = Some(checkpoint);
    }
    Ok(updates)
}

/// Keep the turn's evidence for the exchange close, unless the task changed first.
fn record_turn(
    session: &mut Session,
    finishing: &Finishing<'_>,
    permit: &TaskPermit,
    evidence: TaskTurnEvidence<'_>,
) -> Result<Option<PendingUpdates>> {
    let exchange = finishing.active.record();
    let recorded =
        session
            .tasks
            .record_task_turn(permit, &exchange.id, latest_turn(exchange), evidence);
    match recorded {
        Ok(()) => {}
        Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
            return Ok(None);
        }
        Err(error) => return Err(error),
    }
    let event = session.state_changed()?;
    session
        .pending_updates_with_events(Vec::new(), vec![event])
        .map(Some)
}
