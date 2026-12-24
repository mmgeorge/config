use super::*;
use crate::session::tasks::{TaskKind, TaskTurnId, WorkflowSnapshot};

/// Retain progress from the recorded planning response for exchange close.
pub(super) fn retain_progress(
    session: &mut Session,
    context: &super::start::PlanningContext,
    interaction: &Exchange,
) -> Result<()> {
    let Some(current) = session.tasks.current()? else {
        return Ok(());
    };
    let WorkflowSnapshot::Plan { plan } = &current.workflow else {
        return Ok(());
    };
    if plan.artifact.id != context.plan_id || plan.paused
        || context.permit.validate_turn(Some(&current)).is_err()
    {
        return Ok(());
    }
    if context.discussion && plan.artifact.state == PlanState::AwaitingReview {
        return Ok(());
    }
    let snapshot = session.observer.questions.snapshot();
    if snapshot.required_pending() || snapshot.required_in_exchange(&interaction.id) {
        return Ok(());
    }
    // Incomplete turns cannot advance check setup or planning.
    if !crate::session::tasks::latest_turn_completed_normally(interaction) {
        return Ok(());
    }
    let progressed = if context.configures_checks {
        // A saved configuration advances setup even if its digest matches the prior configuration.
        session.advance_configured_plan_now(Some(TaskTurnId {
            exchange_ordinal: interaction.ordinal,
            turn_ordinal: interaction.turn.len(),
        }))? || !session.plan_is_configuring_checks()?
    } else {
        session.observer.plan_file
            .read_working_document(&session.info.id, &context.plan_id)?
            .version
            != context.before_version
    };
    let Some(current) = session.tasks.current()? else {
        return Ok(());
    };
    let document = session
        .observer.plan_file
        .read_working_document(&session.info.id, &context.plan_id)?;
    let (draft_changed, _) = session
        .observer.plan_file
        .authoring_progress(&session.info.id, &document)?;
    match session.tasks.retain_plan_progress(
        &mut session.store,
        &current.permit(),
        interaction,
        progressed || draft_changed,
        session.clock.now_ms(),
    ) {
        Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
            Ok(())
        }
        result => result,
    }
}

/// Schedule the terminal plan revision for the current planning task.
pub(super) fn schedule_submission(
    session: &Session,
    finalization: &mut ForegroundFinalization,
    context: &TurnContext,
) -> Result<Option<ForegroundAction>> {
    let staged = finalization
        .staged
        .as_mut()
        .context("turn report was not applied")?;
    let Some(request) = staged.output.plan_submit.take() else {
        return Ok(None);
    };
    let id = staged
        .mutation_id(crate::session::provider::threads::TurnMutationKind::PlanSubmit)
        .context("plan submission has no batch provenance")?;
    let task = context.task.as_ref().context("plan submission has no task")?;
    task.permit.validate(session.tasks.current()?.as_ref())?;
    let job = super::plan_submission::PlanSubmissionJob {
        store: session.observer.plan_file.clone(),
        session_id: session.info.id.clone(),
        workspace: PathBuf::from(&session.info.workspace),
        plan: session.foreground_plan()?,
        request,
        id,
        cell: finalization.settlement.clone(),
        tasks: session.tasks.clone(),
        permit: task.permit.clone(),
    };
    Ok(Some(ForegroundAction::Run(
        ForegroundJob::PlanSubmission(Box::new(job)),
    )))
}

/// Apply the planned revision and publish the task's new review state.
pub(super) fn commit_submission(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    context: &mut TurnContext,
    result: Result<plan_submission::PlanSubmissionResult>,
) -> Result<ForegroundAction> {
    let id = finalization.staged.as_ref()
        .and_then(|report| report.mutation_id(TurnMutationKind::PlanSubmit))
        .context("plan submission is missing")?;
    let task = context.task.as_mut().context("plan submission has no task")?;
    let events = session.commit_plan_submission(
        context.exchange.record_mut(),
        &context.scope,
        &task.permit,
        task.entry_id.as_ref(),
        result?,
    )?;
    let current = session.tasks.current()?.context("planning task disappeared")?;
    task.permit.validate_turn(Some(&current))?;
    task.permit = current.permit();
    if !finalization.settlement.mutation_published(id)? {
        return publish_task_update(session, finalization, id, events);
    }
    finish_submission(session, finalization)
}

/// Seal turn mutations after the plan submission has published its notifications.
pub(super) fn finish_submission(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
) -> Result<ForegroundAction> {
    let staged = finalization
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    if staged.output.goal_control.is_some() {
        return Ok(ForegroundAction::Wait);
    }
    let task = session
        .tasks
        .current()?
        .context("planning task disappeared")?;
    crate::error::ensure!(
        task.kind() == TaskKind::Plan,
        "plan submission task changed"
    );
    seal_host_mutations(session, finalization)
}
