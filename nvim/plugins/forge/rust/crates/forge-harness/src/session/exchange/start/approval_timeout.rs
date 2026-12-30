//! Route expired approval replies back to the active task or next chat turn.

use {
  super::{super::InputRequest, ExchangeDraft, Input},
  crate::{
    error::Result,
    session::{
      Exchange, ExchangeAdmission, ExchangeOpening, ExchangeState, PendingUpdates, Execution,
      TurnTarget,
      provider::{PromptMode, ProviderInput, ThreadIdentity},
      tasks::latest_turn_completed_normally,
      updates::{SessionUpdate, SessionUpdateSink},
    },
    task::{TaskStatus, TaskTurnId},
  },
};

/// Drop approval-timeout feedback that a normally completed exchange already
/// answered.
///
/// The provider receives an expiry as the tool's rejection inside the running
/// turn. When that turn then completes normally, the model has already answered
/// it, and a continuation would start a second exchange that repeats the
/// answer. The exchange's own transcript keeps the timed-out request beside its
/// tool row.
pub(in crate::session::exchange) fn discard_answered_timeout_feedback(
  session: &Execution,
  exchange: &Exchange,
) -> Result<()> {
  if exchange.state() != ExchangeState::Complete || !latest_turn_completed_normally(exchange) {
    return Ok(());
  }
  session
    .state.approvals
    .discard_settled_timeout_feedback(&ThreadIdentity::root(&session.info.id), exchange)
}

/// Stage approval-timeout feedback without borrowing session state across
/// provider work.
pub(in crate::session) fn begin_timeout_turn(
  session: &mut Execution,
  sink: SessionUpdateSink,
) -> Result<(Option<InputRequest>, PendingUpdates)> {
  let root_thread = ThreadIdentity::root(&session.info.id);
  let feedback = session.state.approvals.take_timeout_feedback(&root_thread)?;
  let input_request = if let Some(feedback) = feedback {
    // Normal settlement discards this feedback. When a different turn starts
    // first, that turn takes it, so automatic dispatch uses the latest executed
    // exchange.
    let (display, completed_turn) = session.state.timeline.read(|timeline| {
      let exchange = timeline.latest_executed_root_exchange();
      (
        feedback.display(exchange),
        exchange
          .filter(|exchange| exchange.is_finished() && feedback.belongs_to_exchange(exchange))
          .map(|exchange| TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
          }),
      )
    })?;
    let display = display?;
    let feedback = feedback.feedback();
    if let Some(task) = session.state.committed.task()? {
      if let Some(source) = completed_turn
        && matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
      {
        session.state.committed.add_timeout_to_follow_up(
          &mut session.store,
          &task.permit(),
          &source,
          feedback,
          display,
          session.clock.now_ms(),
        )?;
      }
      None
    }
    else {
      let mut draft = ExchangeDraft::new(session, feedback.clone())?;
      let mut opening = ExchangeAdmission::chat(display.clone());
      opening.opening = ExchangeOpening::task_follow_up("An approval timed out");
      let interaction = super::stage_turn(
        session,
        &display,
        PromptMode::Chat,
        TurnTarget::Open(&opening),
        ProviderInput::kind(forge_provider_api::forge::TurnKind::PermissionTimeout { feedback }),
        None,
      )?;
      draft.prepared_prompt = Some(interaction);
      Some(InputRequest::new(Input::new(Default::default(), sink), draft))
    }
  }
  else {
    None
  };
  let patch = crate::session::exchange::timeline_updates::reconcile_timeline(session)?;
  let pending_updates = crate::session::pending_updates::pending_updates(session, vec![
    SessionUpdate::DocumentChanged(patch),
  ])?;
  Ok((input_request, pending_updates))
}
