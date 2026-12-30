//! Apply provider acknowledgments to the exchange that sent the input.

use {
  super::*,
  crate::session::{
    PreparedInput,
    input::UserInputContent,
    provider::{
      events::AcceptedInput,
      submission::{SubmissionRecord, SubmissionStatus},
    },
    questions::SessionQuestions,
  },
  forge_history::turn::TurnKey,
  std::ops::ControlFlow,
};

/// A refused steer can arrive as the opening prompt of a successor invocation.
pub(in crate::session) fn accept_input(
  session: &mut SessionRuntime,
  active: &mut ActiveExchange,
  running: &RunningTurn,
  input: &AcceptedInput,
) -> Result<Vec<SessionUpdate>> {
  crate::error::ensure!(
    input.scope == *running.turn.scope()
      || running
        .turn
        .thread()
        .admitted_inputs(running.turn.scope(), &input.scope)?
        .is_some(),
    "acceptance receipt crosses provider invocation"
  );
  active.can_restore_prompt = false;
  if *input.receipt.input_appended().borrow() {
    return Ok(Vec::new());
  }
  let patch = record_live_input(session, active, input)?;
  Ok(vec![SessionUpdate::DocumentChanged(patch)])
}

/// Finish an acknowledgement after its provider invocation has closed.
pub(super) fn accept_late_input(
  session: &mut SessionRuntime,
  input: &AcceptedInput,
) -> Result<Option<TimelineChange>> {
  let id = input.scope.exchange_id.as_str();
  if crate::session::exchange::open_exchange::waiting_exchange(session)?
    .is_some_and(|exchange| exchange.id == id)
  {
    return crate::session::exchange::open_exchange::update_waiting_exchange(
      session,
      |session, active| record_live_input(session, active, input).map(Some),
    );
  }

  let live = crate::session::exchange::open_exchange::timeline_exchange(session, id)?;
  let saved;
  let exchange = match live.as_deref() {
    Some(exchange) => exchange,
    None => {
      saved = session
        .store
        .load_exchange(id)?
        .context("accepted input has no original exchange")?;
      &saved
    },
  };
  let now_ms = session.clock.now_ms();
  let (prepared, _) = save_input(session, exchange, input, now_ms)?;
  input.receipt.mark_input_appended();
  // Finished exchanges only accept duplicates. Redrawing one would replace its
  // successor's status.
  if exchange.is_finished() {
    return Ok(None);
  }
  let patch = if let Some(mut exchange) = live {
    std::sync::Arc::make_mut(&mut exchange).apply_accepted_input(prepared);
    crate::session::exchange::timeline_updates::update_shared_exchange(session, &mut exchange)
  }
  else if session.store.has_exchange_summary(&session.info.id, id)? {
    crate::session::exchange::timeline_updates::refresh_saved_exchange(session, id)
  }
  else {
    crate::session::exchange::timeline_updates::check_history_writer(session)?;
    crate::session::exchange::timeline_updates::reconcile_timeline(session)
  }?;
  Ok(Some(patch))
}

fn record_live_input(
  session: &mut SessionRuntime,
  active: &mut ActiveExchange,
  input: &AcceptedInput,
) -> Result<TimelineChange> {
  let now_ms = session.clock.now_ms();
  let (prepared, incremental) = save_input(session, active.record(), input, now_ms)?;
  let placement = session.view.get::<SharedTimeline>().update(|timeline| {
    if !incremental || !timeline.can_append_input(active.record()) {
      return Ok(ControlFlow::Continue(prepared));
    }
    let (id, changed) = active.update(timeline, |exchange| {
      let (prompt, changed) = exchange.apply_accepted_input(prepared);
      Ok((prompt.id.clone(), changed))
    })?;
    input.receipt.mark_input_appended();
    let exchange = active.record();
    let prompt = exchange.input_node(&id).expect("accepted input");
    let status = session.view.exchange_status(Some(exchange))?;
    let patch = timeline.append_input(&exchange.id, prompt, changed, &status)?;
    Ok(ControlFlow::Break(patch))
  })?;
  let prepared = match placement {
    ControlFlow::Break(patch) => return Ok(patch),
    ControlFlow::Continue(prepared) => prepared,
  };
  // Placement handles belong to this record, so install before merging any
  // changed rows.
  active.record_mut().apply_accepted_input(prepared);
  input.receipt.mark_input_appended();
  let patch = crate::session::exchange::timeline_updates::update_shared_exchange(
    session,
    active.shared_mut(),
  );
  if patch.is_err() {
    crate::session::exchange::timeline_updates::retain_exchange(session, active)?;
  }
  patch
}

/// Commit the receipt before changing the live exchange, outside the timeline
/// lock.
fn save_input(
  session: &mut SessionRuntime,
  exchange: &Exchange,
  input: &AcceptedInput,
  now_ms: i64,
) -> Result<(PreparedInput, bool)> {
  let submission = input.receipt.record()?;
  let receipt = input.receipt.receipt_id();
  let id = submission
    .input_message_id
    .clone()
    .unwrap_or_else(|| receipt.as_str().to_owned());
  let questions = session.view.get::<SessionQuestions>();
  let content = questions.input_content(submission.request.input.turn(), &input.text)?;
  let incremental = matches!(
    content,
    UserInputContent::UserText { .. } | UserInputContent::CheckResult { .. }
  ) && !questions.has_exchange_questions(&exchange.id);
  let mut prepared = exchange.prepare_accepted_input(
    &input.scope,
    id,
    receipt.clone(),
    content.clone(),
    input.route,
    now_ms,
  )?;
  prepared.retain_steering_attachments(input.route, submission.request.input.attachments());
  let prompt = prepared.prompt(exchange);
  let consumed = prompt.consumption.is_consumed();
  validate_accepted_input(exchange, input, &submission, prompt, consumed)?;
  session.store.save_accepted_input(
    TurnKey {
      session_id: &exchange.session_id,
      exchange_id: &exchange.id,
      turn_id: input.scope.turn_id.as_str(),
    },
    &prompt.id,
    submission.prompt_id(),
    receipt,
    consumed,
    prepared.display_at_ms(exchange, now_ms),
  )?;
  Ok((prepared, incremental))
}

fn validate_accepted_input(
  exchange: &Exchange,
  input: &AcceptedInput,
  submission: &SubmissionRecord,
  prompt: &forge_exchange::ExchangeInput,
  consumed: bool,
) -> Result<()> {
  let scope = &input.scope;
  let thread = scope.thread();
  crate::error::ensure!(
    scope.exchange_id.as_str() == exchange.id
      && thread.session_id().as_str() == exchange.session_id
      && thread.agent_id().as_str() == exchange.agent_id,
    "accepted input crosses original ownership"
  );
  crate::error::ensure!(
    prompt.submission_id.as_ref() == Some(input.receipt.receipt_id()),
    "acceptance belongs to another receipt"
  );
  crate::error::ensure!(
    submission.request.thread()? == thread
      && submission
        .input_message_id
        .as_deref()
        .is_none_or(|id| id == prompt.id.as_str())
      && submission
        .current_steering_attempt()
        .is_some_and(|(target, _)| target == scope),
    "input receipt crosses original ownership"
  );
  crate::error::ensure!(
    matches!(submission.send_state, SubmissionStatus::Accepted)
      || consumed
        && (matches!(submission.send_state, SubmissionStatus::Sending)
          || submission.retired_for_stop()
            && matches!(submission.send_state, SubmissionStatus::Discarded)),
    "steering receipt has no provider acceptance"
  );
  Ok(())
}
