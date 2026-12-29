use crate::session::checks::CheckSupervisor;
use crate::session::questions::SessionQuestions;
use super::*;

/// Report whether an ordinary follow-up continues unfinished check setup from
/// the last exchange.
pub(super) fn continued_check_setup(session: &Session) -> Result<bool> {
  if session.view.get::<crate::session::tasks::SessionTasks>().current()?.is_some() {
    return Ok(false);
  }
  let active = super::exchange::open_exchange::current_exchange(session)?;
  let opened_at_ms = session.view.get::<SharedTimeline>().read(|timeline| {
    let previous = active.as_deref().or_else(|| timeline.latest_exchange());
    match previous {
      Some(exchange)
        if !exchange.cancellation_requested
          && exchange.state() != ExchangeState::Cancelled
          && exchange.disposition() == crate::session::HistoryDisposition::Current =>
      {
        exchange.check_setup.then_some(exchange.created_at_ms)
      },
      Some(_) => None,
      None => session.cold_check_setup,
    }
  })?;
  let Some(opened_at_ms) = opened_at_ms
  else {
    return Ok(false);
  };
  let published = session
    .view
    .get::<CheckSupervisor>()
    .has_configuration_evidence(opened_at_ms, None)?;
  Ok(!published)
}

pub(super) fn plan_is_configuring_checks(session: &Session) -> Result<bool> {
  Ok(session.view.get::<crate::session::tasks::SessionTasks>().current()?.is_some_and(|task| {
    matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
            if plan.artifact.state == PlanState::ConfiguringChecks)
  }))
}

/// Start the retained plan once this session publishes the matching
/// configuration.
pub(super) fn advance_configured_plan_now(
  session: &mut Session,
  owning_turn: Option<crate::task::TaskTurnId>,
) -> Result<bool> {
  let Some(task) = session.view.get::<crate::session::tasks::SessionTasks>().current()?
  else {
    return Ok(false);
  };
  let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
  else {
    return Ok(false);
  };
  if plan.artifact.state != PlanState::ConfiguringChecks
    || !matches!(
      task.status(),
      crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
    )
    || session.view.get::<SessionQuestions>().snapshot().required_pending()
  {
    return Ok(false);
  }
  let Ok(snapshot) =
    crate::session::checks::ConfigSnapshot::load(Path::new(&session.info.workspace))
  else {
    return Ok(false);
  };
  let published = session
    .view
    .get::<CheckSupervisor>()
    .has_configuration_evidence(plan.artifact.created_at_ms, Some(&snapshot.digest))?;
  if !published {
    return Ok(false);
  }
  let turn_id = match owning_turn {
    Some(turn_id) => turn_id,
    None => {
      let active = super::exchange::open_exchange::current_exchange(session)?;
      session.view.get::<SharedTimeline>().read(|timeline| {
        active
          .as_deref()
          .or_else(|| timeline.latest_exchange())
          .map(|exchange| crate::task::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
          })
          .or_else(|| task.turn.as_ref().map(|turn| turn.id.clone()))
          .or_else(|| task.last_recorded_turn.clone())
          .context("check setup exchange is missing")
      })??
    },
  };
  let mut plan = plan.artifact.clone();
  let plan_id = plan.id.clone();
  let document = session
    .view
    .get::<PlanFileStore>()
    .read_working_document(&session.info.id, &plan_id)?;
  if !session
    .view
    .get::<PlanFileStore>()
    .authoring_directory(&session.info.id, &plan_id)
    .exists()
  {
    session
      .view
      .get::<PlanFileStore>()
      .authoring_create(&session.info.id, &document)?;
  }
  PlanStateMachine::apply(&mut plan, PlanEvent::ChecksConfigured, session.clock.now_ms())?;
  let now_ms = session.clock.now_ms();
  // The plan task section names the request; the step only says that setup
  // finished.
  let instruction = PlanPrompt::checks_saved(&snapshot.digest);
  session.view.get::<crate::session::tasks::SessionTasks>().apply(
    &mut session.store,
    &task.permit(),
    crate::task::TaskEvent::PlanArtifactUpdated(Box::new(plan)),
    now_ms,
  )?;
  let task = session
    .view
    .get::<crate::session::tasks::SessionTasks>()
    .current()?
    .context("pending plan task is missing")?;
  session.view.get::<crate::session::tasks::SessionTasks>().reserve_follow_up(
    &mut session.store,
    &task.permit(),
    turn_id,
    instruction,
    "Project check setup completed".into(),
    now_ms,
  )?;
  Ok(true)
}
