use super::*;
use crate::history::{TerminalDisposition, TerminalResult};
use crate::session::goals::GoalRequest;
use crate::session::provider::threads::{
    CommittedMutation, MutationAdmission, SettlementCell, TurnMutationGuard,
};
use crate::session::questions::{AnswerRoute, QuestionRequirement};
use crate::task::{Task, TaskKind, TaskPermit, TaskStatus, WorkflowSnapshot};


/// Capture goal evidence outside the session state and retain its per-turn receipt.
pub(super) fn schedule_progress(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    interaction: &Exchange,
    prompt: Option<&PromptTask>,
) -> Result<ExchangeAction> {
    if finalization.goal_request_rejected {
        return seal_host_mutations(session, finalization);
    }
    let staged = finalization.staged.as_mut().context("turn report was not applied")?;
    // Interrupted turns and cancelled turns without a report have no goal evidence.
    // Configuration restarts also keep the same remaining turn count.
    if finalization.collection == Some(StopReason::Pause)
        || matches!(finalization.outcome, Err(ProviderError::Interrupted))
        || (matches!(finalization.outcome, Err(ProviderError::Cancelled))
            && staged.last_batch_revision.is_none())
    {
        return seal_host_mutations(session, finalization);
    }
    if wait_for_questions(session, interaction)? {
        if staged.output.goal_request.is_some() && !interaction.requires_user_input() {
            finalization.goal_waiting_questions = true;
            return Ok(ExchangeAction::Wait);
        }
        return seal_host_mutations(session, finalization);
    }
    let permit = staged.output.goal_request.as_ref().map(|goal_request| &goal_request.permit)
        .or_else(|| prompt.map(|task| &task.permit));
    let Some(permit) = permit.cloned() else {
        return seal_host_mutations(session, finalization);
    };
    let task = session.tasks.current()?.filter(|task| {
        task.kind() != TaskKind::Plan
            && permit.validate_turn(Some(task)).is_ok()
    });
    if task.is_none() && staged.output.goal_request.is_none() {
        return seal_host_mutations(session, finalization);
    }
    let id = staged.goal_evidence_id()?;
    if let Some(goal_request) = &staged.output.goal_request {
        reconcile_goal_request(session, &finalization.settlement, goal_request, id)?;
    }
    let mutation = if task.is_some() {
        finalization.settlement.reserve_mutation(id)?
    } else if let Some(output) = finalization.settlement.committed_mutation(id)? {
        MutationAdmission::Applied(output)
    } else {
        return seal_host_mutations(session, finalization);
    };
    if !staged.expected_mutations.contains(&id) {
        staged.expected_mutations.push(id);
    }
    match mutation {
        MutationAdmission::Applied(output) => {
            if !output.editor_updated {
                return send_task_update(session, finalization, id, output.events);
            }
            seal_host_mutations(session, finalization)
        }
        MutationAdmission::Apply(guard) => capture_progress(
            session,
            finalization,
            interaction,
            task.context("goal task disappeared")?,
            permit,
            guard,
        ),
    }
}

fn wait_for_questions(session: &mut Session, exchange: &Exchange) -> Result<bool> {
    let snapshot = session.view.questions.snapshot();
    let required_here = snapshot.required_in_exchange(&exchange.id) && !session.question_discussion;
    if required_here
        && !exchange.requires_user_input()
        && let Some(task) = session.tasks.current()?
        && task.status() == TaskStatus::Running
        && task.entry_accepted()
        && snapshot.questions.iter().any(|question| {
            question.exchange_id == exchange.id
                && question.task_id.as_deref() == Some(task.id.as_str())
                && question.requirement == QuestionRequirement::Required
                && question.answer_route == AnswerRoute::Message
        })
    {
        session.tasks.question_gate_record(
            &mut session.store,
            &task.permit(),
            &exchange.id,
            session.clock.now_ms(),
        )?;
    }
    Ok(exchange.requires_user_input()
        || exchange.awaiting_input()
        || snapshot.required_pending()
        || required_here
        || session.question_discussion)
}

fn reconcile_goal_request(
    session: &Session,
    settlement: &SettlementCell,
    goal_request: &GoalRequest,
    id: TurnMutationId,
) -> Result<()> {
    if !settlement.mutation_is_uncertain(id)? {
        return Ok(());
    }
    match session.store.terminal_disposition(&session.info.id, &goal_request.request_id)? {
        Some(TerminalDisposition::Committed { result: TerminalResult::Goal(result) }) => {
            let (_, _, goal) = *result;
            let event = session.event(forge_protocol::contract::SessionEventName::GoalChanged, goal)?;
            settlement.reconcile_mutation(id, Some(goal_update(vec![event])))?;
        }
        Some(TerminalDisposition::Pending) => settlement.reconcile_mutation(id, None)?,
        _ => {}
    }
    Ok(())
}

fn capture_progress(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    exchange: &Exchange,
    task: Task,
    permit: TaskPermit,
    guard: TurnMutationGuard,
) -> Result<ExchangeAction> {
    let staged = finalization.staged.as_ref().context("turn report was not applied")?;
    let progress = match &task.workflow {
        WorkflowSnapshot::Goal { .. }
            if session.checkpoint.is_some() && staged.output.goal_request.is_none() =>
        {
            None
        }
        WorkflowSnapshot::Goal { goal } => {
            let previous_id = goal.workspace_checkpoint.clone();
            let previous = previous_id.as_ref().map(|id| {
                session.task_checkpoint.as_ref().filter(|checkpoint| checkpoint.id == *id)
                    .cloned().context("goal workspace checkpoint is missing from the session")
            }).transpose()?;
            let job = task_progress::GoalProgressJob {
                capture: session.prepare_workspace_capture(),
                unprotected_capture: session.prepare_workspace_capture(),
                previous,
                previous_id,
                permit,
                guard,
            };
            return Ok(ExchangeAction::Run(ExchangeJob::GoalProgress(Box::new(job))));
        }
        WorkflowSnapshot::Implement { .. } => session.prepare_plan_progress(exchange)?,
        WorkflowSnapshot::Plan { .. } => {
            guard.cancel_definite()?;
            return seal_host_mutations(session, finalization);
        }
    };
    if let Some(progress) = progress {
        let job = task_progress::ExecutionProgressJob { progress, permit, guard };
        return Ok(ExchangeAction::Run(ExchangeJob::ExecutionProgress(Box::new(job))));
    }
    commit_execution_progress(session, finalization, exchange, permit, guard, None)
}

/// Commit Execute-plan progress and its goal evidence under the retained effect receipt.
pub(super) fn commit_execution_progress(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    interaction: &Exchange,
    permit: TaskPermit,
    mut guard: TurnMutationGuard,
    progress: Option<execution_progress::PlanProgressResult>,
) -> Result<ExchangeAction> {
    // A task the user replaced while this turn ran no longer owns its evidence, and the turn
    // settles normally without it.
    if permit
        .validate_turn(session.tasks.current()?.as_ref())
        .is_err()
    {
        guard.cancel_definite()?;
        return seal_host_mutations(session, finalization);
    }
    let has_progress = progress.is_some();
    guard.begin_mutation();
    let changed = match progress {
        Some(progress) => match session.commit_plan_progress(progress) {
            Ok(changed) => changed,
            Err(error) => {
                if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_))
                    || matches!(
                        error.kind(),
                        crate::error::HarnessError::WorkingDocumentChangedError(_)
                    )
                {
                    guard.cancel_definite()?;
                }
                return Err(error);
            }
        },
        None => false,
    };
    let staged = finalization
        .staged
        .as_mut()
        .context("turn report was not applied")?;
    staged.output.evidence.tool_called = false;
    staged.output.evidence.workspace_changed = changed;
    let event = match record_goal_turn(session, interaction, &permit, &staged.output, None) {
        Ok(event) => event,
        Err(error)
            if !has_progress
                && matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) =>
        {
            guard.cancel_definite()?;
            return seal_host_mutations(session, finalization);
        }
        Err(error) => return Err(error),
    };
    send_goal_update(session, finalization, guard, event)
}

/// Apply captured workspace and goal evidence only to the still-current task owner.
pub(super) fn commit_workspace_progress(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    interaction: &Exchange,
    result: super::task_progress::GoalProgressResult,
) -> Result<ExchangeAction> {
    let super::task_progress::GoalProgressResult {
        workspace,
        changed,
        previous_id,
        permit,
        mut guard,
    } = result;
    // The task changed while the workspace was captured; the turn settles without evidence.
    if permit
        .validate_turn(session.tasks.current()?.as_ref())
        .is_err()
    {
        guard.cancel_definite()?;
        return seal_host_mutations(session, finalization);
    }
    guard.begin_mutation();
    let staged = finalization
        .staged
        .as_mut()
        .context("turn report was not applied")?;
    staged.output.evidence.workspace_changed = changed;
    let event = match record_goal_turn(session,
        interaction,
        &permit,
        &staged.output,
        Some((&workspace, previous_id.as_deref())),
    ) {
        Ok(event) => event,
        Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
            guard.cancel_definite()?;
            return seal_host_mutations(session, finalization);
        }
        Err(error) => {
            if matches!(
                error.kind(),
                crate::error::HarnessError::TaskProgressRolledBack(_)
            ) {
                guard.cancel_definite()?;
            }
            return Err(error);
        }
    };
    send_goal_update(session, finalization, guard, event)
}

fn send_goal_update(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    guard: TurnMutationGuard,
    event: Option<SessionEvent>,
) -> Result<ExchangeAction> {
    let events: Vec<_> = event.into_iter().collect();
    let staged = finalization
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    let id = staged.goal_evidence_id()?;
    guard.record_output(goal_update(events.clone()))?;
    send_task_update(session, finalization, id, events)
}


/// Record goal progress after verifying any completion request's workspace.
fn record_goal_turn(
    session: &mut Session,
    exchange: &Exchange,
    permit: &TaskPermit,
    output: &TurnReport,
    workspace: Option<(&super::task_progress::GoalWorkspace, Option<&str>)>,
) -> Result<Option<SessionEvent>> {
    use crate::session::goals::GoalTermination;
    use crate::task::StaleTaskError;
    use super::task_progress::{GOAL_WORKSPACE_BUSY, GoalWorkspace};

    let task = session.tasks.current()?.ok_or(StaleTaskError)?;
    let kind = task.kind();
    if kind == TaskKind::Plan {
        return Err(StaleTaskError.into());
    }
    let mut refused = None;
    if kind == TaskKind::Goal
        && let Some(goal_request) = output.goal_request.as_ref()
        && goal_request.termination == GoalTermination::Complete
    {
        let (workspace, _) =
            workspace.context("goal completion requires reserved workspace evidence")?;
        if matches!(workspace, GoalWorkspace::Unprotected { .. }) {
            refused = Some(GoalRequest {
                refusal: Some(GOAL_WORKSPACE_BUSY.to_owned()),
                ..goal_request.clone()
            });
        }
    }
    let workspace = workspace.map(|(workspace, prior)| (workspace.checkpoint(), prior));
    let Some(progress) = session.tasks.record_task_turn(
        &mut session.store,
        permit,
        exchange,
        output.evidence.workspace_changed,
        refused.as_ref().or(output.goal_request.as_ref()),
        workspace,
        session.clock.now_ms(),
    )?
    else {
        return Ok(None);
    };
    if let Some((checkpoint, _)) = workspace {
        match session.tasks.current()? {
            Some(active)
                if active.id == task.id
                    && active.last_recorded_turn.as_ref().is_some_and(|turn| {
                        turn.exchange_ordinal == exchange.ordinal
                            && turn.turn_ordinal == exchange.turn.len()
                    }) =>
            {
                if let WorkflowSnapshot::Goal { goal } = &active.workflow
                    && let Some(id) = &goal.workspace_checkpoint
                    && session
                        .task_checkpoint
                        .as_ref()
                        .is_none_or(|checkpoint| checkpoint.id != *id)
                {
                    session.task_checkpoint =
                        Some(Arc::new(crate::session::checkpoints::CheckpointRecord {
                            id: id.clone(),
                            ..checkpoint.clone()
                        }));
                }
            }
            None => session.task_checkpoint = None,
            Some(_) => {}
        }
    }
    let goal = GoalRecord {
        id: task.id.as_str().into(),
        session_id: session.info.id.clone(),
        objective: progress.objective,
        state: progress.state,
        budget: progress.budget,
        created_at_ms: task.created_at_ms,
        updated_at_ms: session.clock.now_ms(),
    };
    let event = if kind == TaskKind::Goal {
        forge_protocol::contract::SessionEventName::GoalChanged
    } else {
        forge_protocol::contract::SessionEventName::GoalContinueRequested
    };
    Ok(Some(session.event(event, &goal)?))
}

fn goal_update(events: Vec<SessionEvent>) -> CommittedMutation {
    CommittedMutation {
        nodes: Vec::new(),
        events,
        elicitation: None,
        awaiting_input: false,
        editor_updated: false,
        plan_document: None,
        plan_record: None,
    }
}
