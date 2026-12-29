//! Record the progress of a planning turn.

use crate::{
  plan::PlanFileStore,
  session::questions::SessionQuestions,
};
use super::*;

/// Record a planning turn's progress once, even if a newer provider result
/// repeats the steps.
pub(super) fn record_planning_progress(
  session: &mut Session,
  finishing: &mut Finishing<'_>,
) -> Result<()> {
  let Some(planning) = finishing.input.planning.as_ref()
  else {
    return Ok(());
  };
  record_plan_progress(session, planning, finishing.active.record())
}

/// Retain progress from the recorded planning response for exchange close.
fn record_plan_progress(
  session: &mut Session,
  context: &start::PlanningContext,
  exchange: &Exchange,
) -> Result<()> {
  let turn = goal::latest_turn(exchange);
  let Some(current) = session.view.get::<crate::session::tasks::SessionTasks>().current()?
  else {
    return Ok(());
  };
  let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow
  else {
    return Ok(());
  };
  if plan.artifact.id != context.plan_id
    || plan.paused
    || context.permit.validate_turn(Some(&current)).is_err()
    || !current.entry_accepted()
    || current.turn_recorded(&turn)
  {
    return Ok(());
  }
  if context.discussion && plan.artifact.state == PlanState::AwaitingReview {
    return Ok(());
  }
  if session.view.get::<SessionQuestions>().snapshot().required_pending() {
    return Ok(());
  }
  // Incomplete turns cannot advance check setup or planning.
  if !crate::session::tasks::latest_turn_completed_normally(exchange) {
    return Ok(());
  }
  let configured = context.configures_checks
    && (crate::session::project_checks::advance_configured_plan_now(session, Some(turn.clone()))?
      || !crate::session::project_checks::plan_is_configuring_checks(session)?);
  let Some(current) = session.view.get::<crate::session::tasks::SessionTasks>().current()?
  else {
    return Ok(());
  };
  let plan_file = session.view.get::<PlanFileStore>();
  let document = plan_file.read_working_document(&session.info.id, &context.plan_id)?;
  let progressed =
    configured || (!context.configures_checks && document.version != context.before_version);
  let (draft_changed, _) = plan_file.authoring_progress(&session.info.id, &document)?;
  match session.view.get::<crate::session::tasks::SessionTasks>().record_task_turn(
    &current.permit(),
    &exchange.id,
    turn,
    crate::task::TaskTurnEvidence {
      progressed: progressed || draft_changed,
      ..Default::default()
    },
  ) {
    Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => Ok(()),
    result => result,
  }
}
