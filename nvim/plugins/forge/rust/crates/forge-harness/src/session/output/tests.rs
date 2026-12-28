use {
  super::{OutputError, EventCursor, QuestionEventKey, SessionOutput},
  crate::{
    error::Result,
    session::{
      ContextUsage,
      phase::SessionPhase,
      timeline::{SessionTimeline, StatusState},
      updates::{OutputUpdate, SessionUpdate},
    },
  },
  forge_protocol::{
    MAX_PENDING_FRAMES,
    contract::SessionEventName,
    message::SessionEvent,
    outbound,
  },
  futures_util::FutureExt,
  std::sync::Arc,
};

/// Send a blocked answer after the replacement connection's snapshot cursor.
#[tokio::test]
async fn reconnect_preserves_unsent_answer_after_its_cursor() -> Result<()> {
  let output = Arc::new(SessionOutput::new("garden")?);
  let (sender, mut old) = outbound::channel();
  output.attach(sender.clone())?;
  output.send(update("soil tested")?)?;
  assert_eq!(read(&mut old)?, ordered(&output, 1, update("soil tested")?)?);
  fill(&sender)?;

  send_answer(&output)?;
  send_answer(&output)?;
  let lease = output.lease_reconnect()?;
  let cursor = output.event_cursor();
  assert_eq!(cursor.sequence, 1);
  assert!(!output.retention_failed());

  let (sender, mut connected) = outbound::channel();
  output.confirm_reconnect(&lease, Some(sender))?;
  output.drive(true)?;
  assert!(connected.try_recv().is_err());
  drop(lease);
  output.drive(true)?;

  assert_eq!(output.event_cursor().epoch, cursor.epoch);
  assert_eq!(read(&mut connected)?, ordered(&output, 2, answer()?)?);
  output.drive(true)?;
  assert!(connected.try_recv().is_err());
  Ok(())
}

/// Resume a single large event after cancelling a wait for queue capacity.
#[tokio::test]
async fn blocked_send_preserves_order_and_survives_cancelled_waits() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let (sender, mut receiver) = outbound::channel();
  output.attach(sender.clone())?;
  fill(&sender)?;
  let text = "iris".repeat(4 * 1024 * 1024 + 1);
  output.send_batch(vec![update(&text)?, update("second")?])?;
  output.drive(true)?;
  assert!(output.next_send().now_or_never().is_none());

  drain_filler(&mut receiver)?;
  output.next_send().await;
  output.drive(true)?;
  let first = read(&mut receiver)?;
  assert_eq!(first.event, SessionEventName::StateChanged.as_str());
  #[derive(serde::Deserialize)]
  struct Update<'a> {
    text: &'a str,
    #[serde(rename = "_live_publication")]
    cursor: EventCursor<uuid::Uuid>,
  }
  let payload = first.decode_payload::<Update<'_>>()?;
  assert!(payload.text == text.as_str(), "the complete update should survive the blocked send");
  assert_eq!(payload.cursor.sequence, 1);
  assert_eq!(read(&mut receiver)?, ordered(&output, 2, update("second")?)?);
  Ok(())
}

/// Release even a blocked send when the loop exits with an outstanding session
/// handle.
#[tokio::test]
async fn shutdown_releases_a_blocked_connection() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let (sender, mut receiver) = outbound::channel();
  fill(&sender)?;
  output.attach(sender)?;
  output.send(update("irrigation scheduled")?)?;
  output.drive(true)?;
  assert!(output.next_send().now_or_never().is_none());

  output.close();
  drain_filler(&mut receiver)?;
  assert!(matches!(receiver.recv().now_or_never(), Some(None)));
  let (replacement, _reader) = outbound::channel();
  assert!(matches!(output.attach(replacement), Err(OutputError::Unavailable)));
  Ok(())
}

/// Deliver the last blocked usage update before the rollback that clears it.
#[test]
fn blocked_usage_cannot_overtake_rollback() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let (sender, mut receiver) = outbound::channel();
  output.attach(sender.clone())?;
  fill(&sender)?;

  let usage = |used: u64| {
    SessionUpdate::ContextUsage {
      usage: ContextUsage {
        used,
        size: 100,
        remaining_percent: 100 - used as u8,
      },
    }
    .output_update("garden")
  };
  let rollback =
    event(SessionEventName::InteractionRolledBack, serde_json::json!({ "id": "planting" }))?;
  output.send(usage(20)?)?;
  output.send(usage(30)?)?;
  output.send(rollback.clone())?;

  drain_filler(&mut receiver)?;
  output.drive(true)?;
  output.drive(true)?;
  let OutputUpdate::Refresh { event: newest, .. } = usage(30)?
  else {
    panic!("usage must replace its unsent predecessor");
  };
  assert_eq!(read(&mut receiver)?, ordered(&output, 1, newest)?);
  assert_eq!(read(&mut receiver)?, ordered(&output, 2, rollback)?);
  output.drive(true)?;
  assert!(receiver.try_recv().is_err());
  Ok(())
}

/// Keep a failed send out of reconnect output even when the producer retries.
#[tokio::test]
async fn interrupted_send_reconnects_without_replaying_the_started_event() -> Result<()> {
  let output = Arc::new(SessionOutput::new("garden")?);
  let (sender, receiver) = outbound::channel();
  output.attach(sender.clone())?;
  fill(&sender)?;
  send_answer(&output)?;
  output.drive(true)?;
  assert!(output.next_send().now_or_never().is_none());
  assert!(matches!(output.lease_reconnect(), Err(OutputError::OutputBusy)));
  drop(receiver);
  output.next_send().await;

  let lease = output.lease_reconnect()?;
  assert_eq!(output.event_cursor().sequence, 1);
  send_answer(&output)?;
  output.send(update("next")?)?;
  let (sender, mut receiver) = outbound::channel();
  output.confirm_reconnect(&lease, Some(sender))?;
  drop(lease);
  output.drive(true)?;
  assert_eq!(read(&mut receiver)?, ordered(&output, 2, update("next")?)?);
  output.drive(true)?;
  assert!(receiver.try_recv().is_err());
  Ok(())
}

/// Keep only the newest complete question set while disconnected.
#[tokio::test]
async fn detached_questions_keep_the_newest_revision() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let questions = |revision: u64| {
    event(
      SessionEventName::QuestionsChanged,
      serde_json::json!({ "revision": revision, "questions": [] }),
    )
  };
  for revision in [4, 6, 5, 6] {
    output.send_question(QuestionEventKey::Questions(revision), questions(revision)?)?;
  }
  let (sender, mut receiver) = outbound::channel();
  output.attach(sender)?;
  output.drive(true)?;
  assert_eq!(read(&mut receiver)?, ordered(&output, 1, questions(6)?)?);
  output.drive(true)?;
  assert!(receiver.try_recv().is_err());
  Ok(())
}

/// Flush a transcript handoff before any later ordered result reaches the
/// writer.
#[tokio::test]
async fn handoff_waits_for_transcript_before_later_results() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let (sender, mut receiver) = outbound::channel();
  output.attach(sender)?;
  let mut timeline = SessionTimeline::new("garden".into());
  let mut status = StatusState::idle("garden", false);
  status.status = SessionPhase::Working {
    duration_ms: 0,
    started_at_ms: None,
    handing_off: true,
    reasoning_summary: None,
    running_tool: None,
  };
  let handoff = timeline.reconcile(Vec::new(), Some(status.clone()))?;
  let revision = handoff.revision;
  output.send_batch(vec![OutputUpdate::Document(handoff), update("next")?.into()])?;
  output.drive(true)?;
  assert!(receiver.try_recv().is_err());

  output.flush_document(&mut timeline, false)?;
  output.drive(true)?;
  output.drive(true)?;
  let sent = read(&mut receiver)?;
  assert_eq!(sent.event, SessionEventName::DocumentChanged.as_str());
  let epoch = output.event_cursor().epoch;
  assert_eq!(
    sent.decode_payload::<serde_json::Value>()?,
    serde_json::json!({
        "session_id": "garden",
        "revision": revision,
        "status": status.status,
        "_live_owner_epoch": epoch,
        "_live_publication": EventCursor { epoch, sequence: 1 },
    })
  );
  assert_eq!(read(&mut receiver)?, ordered(&output, 2, update("next")?)?);
  Ok(())
}

/// Reject confirmations for abandoned reconnect responses.
#[tokio::test(start_paused = true)]
async fn reconnect_lease_expiration_rejects_late_confirmation() -> Result<()> {
  let output = Arc::new(SessionOutput::new("garden")?);
  let expired = output.lease_reconnect()?;
  output.reconnect_lease_expiry().await;
  let current = output.lease_reconnect()?;
  assert!(matches!(
    output.confirm_reconnect(&expired, None),
    Err(OutputError::ReconnectExpired)
  ));
  drop(expired);
  assert!(matches!(output.lease_reconnect(), Err(OutputError::OutputBusy)));
  output.confirm_reconnect(&current, None)?;
  Ok(())
}

/// Refuse a whole group when one event is addressed to another session.
#[test]
fn invalid_batch_preserves_sequence_and_order_of_later_events() -> Result<()> {
  let output = SessionOutput::new("garden")?;
  let (sender, mut receiver) = outbound::channel();
  output.attach(sender)?;
  let mut foreign = update("other")?;
  foreign.session_id = "orchard".into();
  assert!(matches!(
    output.send_batch(vec![update("first")?, foreign]),
    Err(OutputError::SessionMismatch)
  ));
  assert!(receiver.try_recv().is_err());
  output.send(update("next")?)?;
  assert_eq!(read(&mut receiver)?, ordered(&output, 1, update("next")?)?);
  Ok(())
}

pub(super) fn read(receiver: &mut outbound::Receiver) -> Result<SessionEvent> {
  let (outbound::Message::SessionEvent(event), _) = receiver.try_recv()? else {
    panic!("expected a session event");
  };
  Ok(event)
}

pub(super) fn ordered(
  output: &SessionOutput,
  sequence: u64,
  mut event: SessionEvent,
) -> Result<SessionEvent> {
  event.stamp_event_cursor(EventCursor {
    epoch: output.event_cursor().epoch,
    sequence,
  })?;
  Ok(event)
}

fn send_answer(output: &SessionOutput) -> Result<()> {
  output.send_question(QuestionEventKey::PlanQuestionAnswer("seed-choice".into()), answer()?)?;
  Ok(())
}

fn answer() -> serde_json::Result<SessionEvent> {
  event(SessionEventName::QuestionUpdated, serde_json::json!({"text": "basil"}))
}

fn fill(sender: &outbound::Sender) -> Result<()> {
  let filler = update("filler")?;
  for _ in 0..MAX_PENDING_FRAMES {
    sender.try_send(filler.clone()).expect("queue capacity should hold every filler event");
  }
  Ok(())
}

fn drain_filler(receiver: &mut outbound::Receiver) -> Result<()> {
  let filler = update("filler")?;
  for _ in 0..MAX_PENDING_FRAMES {
    assert_eq!(read(receiver)?, filler);
  }
  Ok(())
}

pub(super) fn update(text: &str) -> serde_json::Result<SessionEvent> {
  event(SessionEventName::StateChanged, serde_json::json!({ "text": text }))
}

fn event(
  name: SessionEventName,
  payload: impl serde::Serialize,
) -> serde_json::Result<SessionEvent> {
  SessionEvent::new("garden".into(), name, payload)
}
