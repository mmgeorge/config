use super::{EditorError, EventCursor, QuestionEventKey, SessionEditor};
use crate::{
    error::Result,
    session::{
        ContextUsage,
        phase::SessionPhase,
        timeline::{SessionTimeline, StatusState},
        updates::{EditorUpdate, SessionUpdate},
    },
};
use forge_protocol::{
    MAX_PENDING_FRAMES, RESERVED_CONTROL_RECORDS,
    contract::SessionEventName,
    message::SessionEvent,
    outbound::{MessageReceiver, MessageSender, channel},
};
use futures_util::FutureExt;
use std::sync::Arc;

/// Send a blocked answer after the replacement connection's snapshot cursor.
#[tokio::test]
async fn reconnect_preserves_unsent_answer_after_its_cursor() -> Result<()> {
    let editor = Arc::new(SessionEditor::new("garden")?);
    let (sender, mut old) = channel();
    editor.attach(sender.clone())?;
    editor.send(update("soil tested")?)?;
    assert_eq!(
        read(&mut old)?,
        ordered(&editor, 1, update("soil tested")?)?
    );
    fill(&sender)?;

    send_answer(&editor)?;
    send_answer(&editor)?;
    let lease = editor.lease_reconnect()?;
    let cursor = editor.event_cursor();
    assert_eq!(cursor.sequence, 1);
    assert!(!editor.retention_failed());

    let (sender, mut connected) = channel();
    editor.confirm_reconnect(&lease, Some(sender))?;
    editor.drive(true)?;
    assert!(connected.try_recv().is_err());
    drop(lease);
    editor.drive(true)?;

    assert_eq!(editor.event_cursor().epoch, cursor.epoch);
    assert_eq!(read(&mut connected)?, ordered(&editor, 2, answer()?)?);
    editor.drive(true)?;
    assert!(connected.try_recv().is_err());
    Ok(())
}

/// Resume the same blocked send after cancelling a wait for it.
#[tokio::test]
async fn blocked_send_preserves_order_and_survives_cancelled_waits() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let (sender, mut receiver) = channel();
    editor.attach(sender.clone())?;
    fill(&sender)?;
    editor.send_batch(vec![update("first")?, update("second")?])?;
    editor.drive(true)?;
    assert!(editor.next_send().now_or_never().is_none());

    drain_filler(&mut receiver)?;
    editor.next_send().await;
    editor.drive(true)?;
    assert_eq!(read(&mut receiver)?, ordered(&editor, 1, update("first")?)?);
    assert_eq!(
        read(&mut receiver)?,
        ordered(&editor, 2, update("second")?)?
    );
    Ok(())
}

/// Release even a blocked send when the loop exits with an outstanding session handle.
#[tokio::test]
async fn shutdown_releases_a_blocked_editor_connection() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let (sender, mut receiver) = channel();
    fill(&sender)?;
    editor.attach(sender)?;
    editor.send(update("irrigation scheduled")?)?;
    editor.drive(true)?;
    assert!(editor.next_send().now_or_never().is_none());

    editor.close();
    drain_filler(&mut receiver)?;
    assert!(matches!(receiver.recv().now_or_never(), Some(Ok(None))));
    let (replacement, _reader) = channel();
    assert!(matches!(
        editor.attach(replacement),
        Err(EditorError::Unavailable)
    ));
    Ok(())
}

/// Deliver the last blocked usage update before the rollback that clears it.
#[test]
fn blocked_usage_cannot_overtake_rollback() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let (sender, mut receiver) = channel();
    editor.attach(sender.clone())?;
    fill(&sender)?;

    let usage = |used: u64| {
        SessionUpdate::ContextUsage {
            usage: ContextUsage {
                used,
                size: 100,
                remaining_percent: 100 - used as u8,
            },
        }
        .editor_update("garden")
    };
    let rollback = event(
        SessionEventName::InteractionRolledBack,
        serde_json::json!({ "id": "planting" }),
    )?;
    editor.send(usage(20)?)?;
    editor.send(usage(30)?)?;
    editor.send(rollback.clone())?;

    drain_filler(&mut receiver)?;
    editor.drive(true)?;
    editor.drive(true)?;
    let EditorUpdate::Refresh { event: newest, .. } = usage(30)? else {
        panic!("usage must replace its unsent predecessor");
    };
    assert_eq!(read(&mut receiver)?, ordered(&editor, 1, newest)?);
    assert_eq!(read(&mut receiver)?, ordered(&editor, 2, rollback)?);
    editor.drive(true)?;
    assert!(receiver.try_recv().is_err());
    Ok(())
}

/// Keep a failed send out of reconnect output even when the producer retries.
#[tokio::test]
async fn interrupted_send_reconnects_without_replaying_the_started_event() -> Result<()> {
    let editor = Arc::new(SessionEditor::new("garden")?);
    let (sender, receiver) = channel();
    editor.attach(sender.clone())?;
    fill(&sender)?;
    send_answer(&editor)?;
    editor.drive(true)?;
    assert!(editor.next_send().now_or_never().is_none());
    assert!(matches!(
        editor.lease_reconnect(),
        Err(EditorError::OutputBusy)
    ));
    drop(receiver);
    editor.next_send().await;

    let lease = editor.lease_reconnect()?;
    assert_eq!(editor.event_cursor().sequence, 1);
    send_answer(&editor)?;
    editor.send(update("next")?)?;
    let (sender, mut receiver) = channel();
    editor.confirm_reconnect(&lease, Some(sender))?;
    drop(lease);
    editor.drive(true)?;
    assert_eq!(read(&mut receiver)?, ordered(&editor, 2, update("next")?)?);
    editor.drive(true)?;
    assert!(receiver.try_recv().is_err());
    Ok(())
}

/// Keep only the newest complete question set while disconnected.
#[tokio::test]
async fn detached_questions_keep_the_newest_revision() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let questions = |revision: u64| {
        event(
            SessionEventName::QuestionsChanged,
            serde_json::json!({ "revision": revision, "questions": [] }),
        )
    };
    for revision in [4, 6, 5, 6] {
        editor.send_question(QuestionEventKey::Questions(revision), questions(revision)?)?;
    }
    let (sender, mut receiver) = channel();
    editor.attach(sender)?;
    editor.drive(true)?;
    assert_eq!(read(&mut receiver)?, ordered(&editor, 1, questions(6)?)?);
    editor.drive(true)?;
    assert!(receiver.try_recv().is_err());
    Ok(())
}

/// Flush a transcript handoff before any later ordered result reaches the writer.
#[tokio::test]
async fn handoff_waits_for_transcript_before_later_results() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let (sender, mut receiver) = channel();
    editor.attach(sender)?;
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
    editor.send_batch(vec![
        EditorUpdate::Document(handoff),
        update("next")?.into(),
    ])?;
    editor.drive(true)?;
    assert!(receiver.try_recv().is_err());

    editor.flush_document(&mut timeline, false)?;
    editor.drive(true)?;
    editor.drive(true)?;
    let sent = read(&mut receiver)?;
    assert_eq!(sent.event, SessionEventName::DocumentChanged.as_str());
    let epoch = editor.event_cursor().epoch;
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
    assert_eq!(read(&mut receiver)?, ordered(&editor, 2, update("next")?)?);
    Ok(())
}

/// Reject confirmations for abandoned reconnect responses.
#[tokio::test(start_paused = true)]
async fn reconnect_lease_expiration_rejects_late_confirmation() -> Result<()> {
    let editor = Arc::new(SessionEditor::new("garden")?);
    let expired = editor.lease_reconnect()?;
    editor.reconnect_lease_expiry().await;
    let current = editor.lease_reconnect()?;
    assert!(matches!(
        editor.confirm_reconnect(&expired, None),
        Err(EditorError::ReconnectExpired)
    ));
    drop(expired);
    assert!(matches!(
        editor.lease_reconnect(),
        Err(EditorError::OutputBusy)
    ));
    editor.confirm_reconnect(&current, None)?;
    Ok(())
}

/// Refuse a whole group when one event is addressed to another session.
#[test]
fn invalid_batch_preserves_sequence_and_order_of_later_events() -> Result<()> {
    let editor = SessionEditor::new("garden")?;
    let (sender, mut receiver) = channel();
    editor.attach(sender)?;
    let mut foreign = update("other")?;
    foreign.session_id = "orchard".into();
    assert!(matches!(
        editor.send_batch(vec![update("first")?, foreign]),
        Err(EditorError::SessionMismatch)
    ));
    assert!(receiver.try_recv().is_err());
    editor.send(update("next")?)?;
    assert_eq!(read(&mut receiver)?, ordered(&editor, 1, update("next")?)?);
    Ok(())
}

pub(super) fn read(receiver: &mut MessageReceiver) -> Result<SessionEvent> {
    let frame = receiver.try_recv()?;
    Ok(serde_json::from_slice(frame.bytes())?)
}

pub(super) fn ordered(
    editor: &SessionEditor,
    sequence: u64,
    mut event: SessionEvent,
) -> Result<SessionEvent> {
    event.stamp_event_cursor(EventCursor {
        epoch: editor.event_cursor().epoch,
        sequence,
    })?;
    Ok(event)
}

fn send_answer(editor: &SessionEditor) -> Result<()> {
    editor.send_question(
        QuestionEventKey::PlanQuestionAnswer("seed-choice".into()),
        answer()?,
    )?;
    Ok(())
}

fn answer() -> serde_json::Result<SessionEvent> {
    event(
        SessionEventName::QuestionUpdated,
        serde_json::json!({"text": "basil"}),
    )
}

fn fill(sender: &MessageSender) -> Result<()> {
    let filler = update("filler")?;
    for _ in 0..ordinary_frames() {
        sender.try_send_event(&filler)?;
    }
    Ok(())
}

fn drain_filler(receiver: &mut MessageReceiver) -> Result<()> {
    let filler = update("filler")?;
    for _ in 0..ordinary_frames() {
        assert_eq!(read(receiver)?, filler);
    }
    Ok(())
}

fn ordinary_frames() -> usize {
    MAX_PENDING_FRAMES - RESERVED_CONTROL_RECORDS
}

pub(super) fn update(text: &str) -> serde_json::Result<SessionEvent> {
    event(
        SessionEventName::StateChanged,
        serde_json::json!({ "text": text }),
    )
}

fn event(
    name: SessionEventName,
    payload: impl serde::Serialize,
) -> serde_json::Result<SessionEvent> {
    SessionEvent::new("garden".into(), name, payload)
}
