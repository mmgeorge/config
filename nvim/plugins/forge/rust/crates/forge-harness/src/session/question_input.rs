//! Route committed question replies to the provider.

use {
  super::{
    SessionTimeline, SessionView, context::SessionContext,
    questions::{QuestionEvent, SessionQuestions},
    tasks::SessionTasks,
  },
  crate::{
    error::Context,
    history::pending_messages::{PendingInputs, PendingSource, QuestionSource},
    session::{
      input::{InputKind, InputMessage, SessionInputQueue, can_send},
      provider::submission::SubmissionStore,
    },
  },
  forge_exchange::input::InputId,
  std::sync::Mutex,
  tokio::time::Instant,
};

/// Schedule automatic question replies and publish changed questions.
pub(super) struct QuestionInputs {
  requested: bool,
  retry_at: Option<Instant>,
  sent_question_revision: Option<u64>,
}

impl Default for QuestionInputs {
  /// Request initial recovery of unacknowledged question outbox records without
  /// requiring a UI.
  fn default() -> Self {
    Self {
      requested: true,
      retry_at: None,
      sent_question_revision: None,
    }
  }
}

impl QuestionInputs {
  /// Request reconciliation after committed question changes or an explicit
  /// internal readiness event.
  pub(super) fn request(&mut self) {
    self.requested = true;
  }

  /// Reconcile sent input receipts and retry failed updates after a delay.
  pub(super) fn update(&mut self, services: &SessionContext) -> crate::error::Result<()> {
    if !self.requested
      || self
        .retry_at
        .is_some_and(|deadline| Instant::now() < deadline)
    {
      return Ok(());
    }
    let result = self.reconcile(services);
    match &result {
      Ok(_) => {
        self.requested = false;
        self.retry_at = None;
      },
      Err(_) => {
        self.retry_at = Some(Instant::now() + std::time::Duration::from_millis(250));
      },
    }
    result
  }

  /// Wake on question changes or when a retry is due.
  ///
  /// A committed question change requests reconciliation in the same poll that
  /// observes it. An abandoned `question_ask` can move an answer to the outbox
  /// outside the session queue.
  pub(super) async fn next(&mut self, changes: &mut tokio::sync::watch::Receiver<u64>) {
    if self.requested {
      match self.retry_at {
        Some(deadline) => tokio::time::sleep_until(deadline).await,
        None => tokio::task::yield_now().await,
      }
      return;
    }
    match changes.changed().await {
      Ok(()) => self.requested = true,
      // A closed question store produces no further changes.
      Err(_) => std::future::pending().await,
    }
  }

  /// Reconcile the outbox with the provider receipts and send the current
  /// question revision.
  fn reconcile(&mut self, services: &SessionContext) -> crate::error::Result<()> {
    let snapshot = services.get::<SessionQuestions>().snapshot();
    let revision = snapshot.revision;
    if self.sent_question_revision != Some(revision) {
      services.get::<SessionInputQueue>().changed.notify_one();
      services
        .view
        .events::<SessionQuestions>()
        .emit(QuestionEvent::Changed(snapshot))?;
      self.sent_question_revision = Some(revision);
    }
    Ok(())
  }
}

/// Select a committed reply under its original operation identity.
pub(super) fn pending_reply(
  services: &SessionContext,
  active: Option<&crate::session::provider::InvocationScope>,
  in_flight: impl Fn(&str) -> bool,
) -> crate::error::Result<Option<InputMessage>> {
  let pending = services.get::<PendingInputs>();
  let questions = services.get::<SessionQuestions>();
  for message in pending.snapshot() {
    let PendingSource::Question(QuestionSource {
      exchange_ids: _,
      task_id,
      message_kind,
      text,
    }) = &message.source
    else {
      continue;
    };
    if in_flight(&message.id)
      || pending.awaits_tool_confirmation(&message.id)
      || !can_send_pending(services, &message.id, active)?
    {
      continue;
    }
    let input = &message.input;
    use crate::session::questions::{ReplyAction, ReplyContext};
    let (reply, additional_replies) = input
      .replies()
      .and_then(|replies| replies.split_first())
      .context("pending question batch has no replies")?;
    let task = services.get::<SessionTasks>().current()?;
    let disposition = questions.reply_disposition(
      task_id.as_deref(),
      std::iter::once(reply).chain(additional_replies),
      ReplyContext::Direct {
        task: task.as_ref(),
        active_exchange: active.map(|scope| scope.exchange_id.as_str()),
      },
    )?;
    if !matches!(disposition, ReplyAction::StartTurn | ReplyAction::Steer) {
      continue;
    }
    let question_id = reply.question_id.clone().try_into()?;
    let answer = InputMessage::queued(crate::session::input::InputDraft {
      id: InputId::new(&message.id)?,
      text: text.clone(),
      kind: InputKind::Question {
        content_revision: Some(reply.revision),
        question_id,
        task_id: task_id.clone(),
        message_kind: *message_kind,
        reply: reply.clone(),
        additional_replies: additional_replies.to_vec(),
      },
      attachments: Vec::new(),
      config: None,
      can_steer: true,
    });
    return Ok(Some(answer.with_turn(input.turn().clone())));
  }
  Ok(None)
}

/// A plan or exchange clarification uses its existing discussion model and
/// exact target.
pub(super) fn pending_clarification(
  services: &SessionContext,
) -> crate::error::Result<Option<InputMessage>> {
  for pending in services.get::<PendingInputs>().snapshot() {
    let PendingSource::Clarification {
      target,
      text,
      attachments,
    } = &pending.source
    else {
      continue;
    };
    let message = InputMessage::queued(crate::session::input::InputDraft {
      id: InputId::new(&pending.id)?,
      text: text.clone(),
      kind: InputKind::Clarification {
        target: target.clone(),
      },
      attachments: attachments.clone(),
      config: None,
      can_steer: true,
    })
    .with_turn(pending.input.turn().clone());
    if can_send_pending(services, message.id.as_str(), None)?
      && can_send(&services.view, &message, false)?
    {
      return Ok(Some(message));
    }
  }
  Ok(None)
}

/// Check whether a committed pending row can be offered through this live
/// invocation.
pub(super) fn can_send_pending(
  services: &SessionContext,
  id: &str,
  active: Option<&crate::session::provider::InvocationScope>,
) -> crate::error::Result<bool> {
  services
    .get::<SubmissionStore>()
    .can_send_pending(services.view.session_id(), id, active)
}

/// Redraw the unfinished exchange with the question store's current rows.
///
/// A waiting `question_ask` hands a committed answer to the provider without
/// any provider event that would redraw the exchange, so the session redraws it
/// before acknowledging a committed question change. The caller may still hold
/// the session lock while waiting for that acknowledgement.
pub(super) fn refresh_question_rows(view: &SessionView) -> crate::error::Result<()> {
  let timeline = view.get::<Mutex<SessionTimeline>>();
  let exchange_id = {
    let timeline = timeline.lock().map_err(|_| {
      crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
    })?;
    let Some(exchange) = timeline.unfinished_exchange()
    else {
      return Ok(());
    };
    exchange.id.clone()
  };
  let questions = view.get::<SessionQuestions>().exchange_questions(&exchange_id)?;
  let mut timeline = timeline.lock().map_err(|_| {
    crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
  })?;
  let Some(exchange) = timeline
    .unfinished_exchange()
    .filter(|exchange| exchange.id == exchange_id)
  else {
    return Ok(());
  };
  let Some(rows) = crate::session::questions::QuestionRows::for_exchange(exchange, &questions)?
  else {
    return Ok(());
  };
  timeline.update_question_rows(&exchange_id, rows)
}
