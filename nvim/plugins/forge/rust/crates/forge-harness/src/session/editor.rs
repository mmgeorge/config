//! Send session events through the attached editor connection.

mod document;

use std::{
    collections::{BTreeMap, HashMap, VecDeque},
    future::{pending, poll_fn},
    sync::{
        Arc, Mutex, MutexGuard, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    task::Poll,
    time::Duration,
};

use forge_protocol::{
    contract::SessionEventName, message::SessionEvent, outbound::MessageSender,
};
use futures_util::future::BoxFuture;
use serde::Deserialize;
use tokio::{sync::Notify, time::Instant};
use uuid::Uuid;

use crate::protocol::input::EventCursor;

use self::document::{DOCUMENT_WAKE, DocumentChange, DocumentUpdates};
use super::{
    event::{ProviderDiagnostic, Severity},
    timeline::SessionTimeline,
    updates::SessionUpdate,
};

const RECONNECT_LEASE_DURATION: Duration = Duration::from_secs(30);

/// Identify a question update that can be retried by its producer.
pub(super) enum QuestionEventKey {
    Questions(u64),
    PlanQuestionAnswer(String),
}

/// Report why an editor event or reconnect response could not be accepted.
#[derive(Debug, thiserror::Error)]
pub(crate) enum EditorError {
    #[error("reconnect response lease expired before confirmation")]
    ReconnectExpired,
    #[error("session output is already reserved")]
    OutputBusy,
    #[error("editor event identity refers to different content")]
    IdentityConflict,
    #[error("editor event or lease belongs to another session")]
    SessionMismatch,
    #[error("editor event violates the session event contract")]
    InvalidEvent,
    #[error("editor event sequence is exhausted")]
    SequenceExhausted,
    #[error("session editor output is unavailable")]
    Unavailable,
    #[error("editor event payload could not be encoded or decoded")]
    Codec(#[from] serde_json::Error),
}

impl From<EditorError> for crate::error::HarnessError {
    fn from(error: EditorError) -> Self {
        Self::External(Box::new(error))
    }
}

/// Distinguish complete snapshots that can replace an earlier unsent snapshot.
#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
enum RefreshKey {
    Questions,
    Agents,
    Terminals,
    ContextUsage,
    TurnStatus,
    Checks,
}

/// Use the connection writer when attached. Keep required events only until a send can start.
pub(crate) struct SessionEditor {
    session: String,
    epoch: Uuid,
    sequence: AtomicU64,
    output: Mutex<Output>,
    document: DocumentUpdates,
    changed: Notify,
    retention_failed: AtomicBool,
}

impl SessionEditor {
    /// Create detached editor output for one session.
    pub(crate) fn new(session: &str) -> Result<Self, EditorError> {
        if session.trim().is_empty() {
            return Err(EditorError::SessionMismatch);
        }
        Ok(Self {
            session: session.into(),
            epoch: Uuid::new_v4(),
            sequence: AtomicU64::new(0),
            output: Mutex::default(),
            document: DocumentUpdates::default(),
            changed: Notify::new(),
            retention_failed: AtomicBool::new(false),
        })
    }

    /// Get the session ID for event producers.
    pub(super) fn session_id(&self) -> &str {
        &self.session
    }

    /// Attach the connection's event writer independently of an RPC request.
    pub(crate) fn attach(&self, transport: MessageSender) -> Result<(), EditorError> {
        let mut output = self.output()?;
        if output.transport.as_ref().is_none_or(MessageSender::is_closed) && !transport.is_closed() {
            output.transport = Some(transport.for_events());
            self.changed.notify_one();
        }
        Ok(())
    }

    /// Drop the connection and any blocked send when the session loop exits.
    pub(super) fn close(&self) {
        let mut output = self.output.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
        *output = Output { closed: true, ..Output::default() };
    }

    /// Check whether the session can send events to a connected editor.
    pub(super) fn is_attached(&self) -> bool {
        self.output().is_ok_and(|output| {
            output.transport.as_ref().is_some_and(|transport| !transport.is_closed())
        })
    }

    /// Batch transcript edits in memory. Keep handoffs ordered with commands and session changes.
    pub(super) fn send_update(&self, update: SessionUpdate) -> Result<(), EditorError> {
        let send = |update: &SessionUpdate| self.send(update.editor_event(&self.session)?);
        let result = match update {
            SessionUpdate::DocumentChanged(change) if !change.is_handoff() => {
                self.wake_document(change.into())
            }
            SessionUpdate::Agent { .. }
            | SessionUpdate::Terminals { .. }
            | SessionUpdate::ContextUsage { .. }
            | SessionUpdate::TurnStatus { .. }
            | SessionUpdate::TimelineNode { .. }
            | SessionUpdate::CleanupProgress { .. }
            | SessionUpdate::Diagnostic { .. } => send(&update),
            SessionUpdate::DocumentChanged(_)
            | SessionUpdate::ChecksChanged
            | SessionUpdate::SessionChanged { .. }
            | SessionUpdate::Approval { .. }
            | SessionUpdate::Runtime { .. }
            | SessionUpdate::ContextCompacted { .. }
            | SessionUpdate::TurnStarted { .. }
            | SessionUpdate::PlanProgress { .. }
            | SessionUpdate::Configuration { .. }
            | SessionUpdate::CheckFailure { .. } => return send(&update),
        };
        if let Err(error) = result {
            tracing::warn!(session_id = %self.session, %error, "could not send editor update");
        }
        Ok(())
    }

    /// Send the committed input queue change to the editor.
    pub(super) fn send_input_update(&self, update: &super::input::InputUpdate) -> Result<(), EditorError> {
        self.send(self.input_event(update)?)
    }

    /// Encode an input queue change for a batch of command events.
    pub(super) fn input_event(&self, update: &super::input::InputUpdate) -> Result<SessionEvent, EditorError> {
        Ok(SessionEvent::new(self.session.clone(), SessionEventName::InputChanged, update)?)
    }

    /// Send an event, coalescing complete snapshots while the editor is unavailable.
    pub(crate) fn send(&self, event: SessionEvent) -> Result<(), EditorError> {
        self.validate(&event)?;
        if event.event == DOCUMENT_WAKE {
            let change: DocumentChange = event.decode_payload()?;
            if !change.is_handoff() {
                return self.wake_document(change);
            }
            let mut output = self.output()?;
            self.document.retain_handoff(change.revision)?;
            self.keep_required(&mut output, event);
            return Ok(());
        }
        let mut output = self.output()?;
        self.send_event(&mut output, event)
    }

    /// Accept a group in order after checking that its required events belong to this session.
    pub(crate) fn send_batch(&self, events: Vec<SessionEvent>) -> Result<(), EditorError> {
        for event in &events {
            if event.event != DOCUMENT_WAKE {
                self.validate(event)?;
            }
        }
        let mut output = self.output()?;
        for event in events {
            if event.event == DOCUMENT_WAKE {
                self.send_document(&mut output, event)?;
            } else {
                self.send_event(&mut output, event)?;
            }
        }
        Ok(())
    }

    /// Suppress replays of a question revision or a recorded answer.
    pub(super) fn send_question(
        &self,
        key: QuestionEventKey,
        event: SessionEvent,
    ) -> Result<(), EditorError> {
        self.validate(&event)?;
        let digest = forge_plan::digest_serialized(&event)?;
        let mut output = self.output()?;
        match key {
            QuestionEventKey::Questions(revision) => {
                if let Some((previous, saved)) = &output.question_revision {
                    if revision < *previous {
                        return Ok(());
                    }
                    if revision == *previous {
                        return same_event(saved, &digest);
                    }
                }
                self.send_refresh(&mut output, RefreshKey::Questions, revision, event)?;
                output.question_revision = Some((revision, digest));
            }
            QuestionEventKey::PlanQuestionAnswer(id) => {
                if let Some(saved) = output.answers.get(&id) {
                    return same_event(saved, &digest);
                }
                self.send_required(&mut output, event)?;
                output.answers.insert(id, digest);
            }
        }
        Ok(())
    }

    /// Send an editor refresh and log failures for callers without a reply.
    pub(crate) fn refresh(&self, event: SessionEvent) {
        if let Err(error) = self.send(event) {
            tracing::warn!(session_id = %self.session, %error, "could not accept editor update");
        }
    }

    /// Report a native interrupt diagnostic independently of the command response.
    pub(super) fn stop_interrupt(
        &self,
        session: &str,
        code: &'static str,
        message: &str,
        severity: Option<Severity>,
    ) {
        let event = SessionEvent::new(
            session.to_owned(),
            SessionEventName::ProviderEvent,
            ProviderDiagnostic { code: Some(code), text: message, data: severity },
        )
        .expect("provider diagnostic is serializable");
        if let Err(error) = self.send(event) {
            tracing::warn!(session, code, %error, "could not send Stop diagnostic");
        }
    }

    /// Get the next transcript flush deadline.
    pub(super) fn document_deadline(&self) -> Option<Instant> {
        self.document.deadline()
    }

    /// Bring the pending transcript flush forward.
    pub(crate) fn expedite_document(&self) {
        self.document.expedite(&self.changed);
    }

    /// Make transcript changes available before sending their revision.
    pub(crate) fn flush_document(
        &self,
        timeline: &mut SessionTimeline,
        force: bool,
    ) -> crate::error::Result<()> {
        self.document.flush(timeline, force, &self.changed)
    }

    /// Get whether required output became unavailable.
    pub(super) fn retention_failed(&self) -> bool {
        self.retention_failed.load(Ordering::Acquire) || self.output.is_poisoned()
    }

    /// Keep the output admission check serialized with a mutation that requires its result.
    pub(super) fn ordered_mutation<T, E>(
        &self,
        unavailable: E,
        mutation: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        let Ok(_output) = self.output() else {
            return Err(unavailable);
        };
        if self.retention_failed() {
            return Err(unavailable);
        }
        mutation()
    }

    /// Get the last ordered event offered to transport in this session.
    pub(crate) fn event_cursor(&self) -> EventCursor<Uuid> {
        EventCursor {
            epoch: self.epoch,
            sequence: self.sequence.load(Ordering::Acquire),
        }
    }

    /// Pause event output while the reconnect response is captured and sent.
    pub(super) fn lease_reconnect(self: &Arc<Self>) -> Result<ReconnectLease, EditorError> {
        let mut output = self.output()?;
        if output.reconnect.is_some() || output.sending.is_some() {
            return Err(EditorError::OutputBusy);
        }
        let id = Uuid::new_v4();
        output.reconnect = Some(ReconnectReservation {
            id,
            deadline: Instant::now() + RECONNECT_LEASE_DURATION,
        });
        self.changed.notify_one();
        Ok(ReconnectLease { editor: Arc::downgrade(self), id })
    }

    /// Attach the reconnecting writer while its snapshot still holds the output lease.
    pub(crate) fn confirm_reconnect(
        &self,
        lease: &ReconnectLease,
        transport: Option<MessageSender>,
    ) -> Result<(), EditorError> {
        if !std::ptr::eq(lease.editor.as_ptr(), self) {
            return Err(EditorError::SessionMismatch);
        }
        let mut output = self.output()?;
        if !output.reconnect.is_some_and(|reservation| {
            reservation.id == lease.id && Instant::now() < reservation.deadline
        }) {
            return Err(EditorError::ReconnectExpired);
        }
        if let Some(transport) = transport {
            output.transport = Some(transport.for_events());
        }
        Ok(())
    }

    /// Release an expired reconnect lease without waiting on the editor.
    pub(super) async fn reconnect_lease_expiry(&self) {
        let reservation = self.output().ok().and_then(|output| output.reconnect);
        let Some(reservation) = reservation else {
            return pending().await;
        };
        tokio::time::sleep_until(reservation.deadline).await;
        self.release_reconnect(reservation.id);
    }

    /// Wait for a producer, attachment or reconnect to make output available.
    pub(super) async fn changed(&self) {
        self.changed.notified().await;
    }

    /// Offer one pending event without waiting for connection capacity.
    pub(super) fn drive(&self, allow_start: bool) -> Result<(), EditorError> {
        let mut output = self.output()?;
        if !allow_start || !output.can_send() {
            return Ok(());
        }
        let transport = output.transport.clone().expect("output can send");
        if let Some(event) = output.required.front_mut() {
            if event.event == DOCUMENT_WAKE && self.document.handoff_needs_flush()? {
                return Ok(());
            }
            let (sequence, sent) = self.try_inline(&transport, event, true)?;
            if !sent {
                if transport.is_closed() {
                    return Ok(());
                }
                let event = output.required.pop_front().expect("required event was checked");
                self.start_send(&mut output, transport, event, sequence);
                return Ok(());
            }
            output.required.pop_front();
            self.changed.notify_one();
            return Ok(());
        }
        if let Some(mut first) = output.refreshes.first_entry() {
            let (sequence, sent) = self.try_inline(&transport, &mut first.get_mut().event, true)?;
            if !sent && transport.is_closed() {
                return Ok(());
            }
            let event = first.remove().event;
            if !sent {
                self.start_send(&mut output, transport, event, sequence);
            } else {
                self.changed.notify_one();
            }
        } else if let Some(mut event) = self.document.take_ready(&self.session)? {
            let (sequence, sent) = self.try_inline(&transport, &mut event, false)?;
            if !sent && !transport.is_closed() {
                self.start_send(&mut output, transport, event, sequence);
            }
        }
        Ok(())
    }

    /// Poll the same multipart or blocked send across cancelled session-loop waits.
    pub(super) async fn next_send(&self) {
        poll_fn(|context| {
            let Ok(mut output) = self.output() else {
                return Poll::Pending;
            };
            let Some(send) = output.sending.as_mut() else {
                return Poll::Pending;
            };
            let Poll::Ready(result) = send.as_mut().poll(context) else {
                return Poll::Pending;
            };
            // The writer may have accepted a prefix. An uncertain event is never offered again.
            output.sending = None;
            if let Err(error) = result {
                tracing::warn!(session_id = %self.session, %error, "editor event send failed");
            }
            Poll::Ready(())
        })
        .await;
    }

    fn output(&self) -> Result<MutexGuard<'_, Output>, EditorError> {
        let output = self.output.lock().map_err(|_| EditorError::Unavailable)?;
        if output.closed {
            return Err(EditorError::Unavailable);
        }
        Ok(output)
    }

    fn send_event(&self, output: &mut Output, event: SessionEvent) -> Result<(), EditorError> {
        if let Some((key, revision)) = refresh_key(&event) {
            self.send_refresh(output, key, revision, event)
        } else {
            self.send_required(output, event)
        }
    }

    fn send_required(&self, output: &mut Output, mut event: SessionEvent) -> Result<(), EditorError> {
        output.keep_status_before_event();
        if output.required.is_empty() && output.can_send() {
            let transport = output.transport.as_ref().expect("output can send");
            if self.try_inline(transport, &mut event, true)?.1 {
                return Ok(());
            }
        }
        output.required.push_back(event);
        self.changed.notify_one();
        Ok(())
    }

    fn send_refresh(
        &self,
        output: &mut Output,
        key: RefreshKey,
        revision: u64,
        mut event: SessionEvent,
    ) -> Result<(), EditorError> {
        if output.refreshes.get(&key).is_some_and(|previous| previous.revision > revision) {
            return Ok(());
        }
        if output.required.is_empty() && output.can_send() {
            let transport = output.transport.as_ref().expect("output can send");
            if self.try_inline(transport, &mut event, true)?.1 {
                output.refreshes.remove(&key);
                return Ok(());
            }
        }
        output.refreshes.insert(key, Refresh { event, revision });
        self.changed.notify_one();
        Ok(())
    }

    fn send_document(&self, output: &mut Output, event: SessionEvent) -> Result<(), EditorError> {
        let change = self.validate(&event)
            .and_then(|()| event.decode_payload::<DocumentChange>().map_err(Into::into));
        let change = match change {
            Ok(change) => change,
            Err(error) => {
                tracing::warn!(session_id = %self.session, %error, "invalid document wake");
                return Ok(());
            }
        };
        if !change.is_handoff() {
            return self.wake_document(change);
        }
        self.document.retain_handoff(change.revision)?;
        self.keep_required(output, event);
        Ok(())
    }

    fn keep_required(&self, output: &mut Output, event: SessionEvent) {
        output.keep_status_before_event();
        output.required.push_back(event);
        self.changed.notify_one();
    }

    fn try_inline(
        &self,
        transport: &MessageSender,
        event: &mut SessionEvent,
        ordered: bool,
    ) -> Result<(u64, bool), EditorError> {
        let mut sequence = self.sequence.load(Ordering::Relaxed);
        if ordered {
            sequence = sequence.checked_add(1).filter(|value| i64::try_from(*value).is_ok())
                .ok_or_else(|| {
                    self.retention_failed.store(true, Ordering::Release);
                    EditorError::SequenceExhausted
                })?;
            event.stamp_event_cursor(EventCursor { epoch: self.epoch, sequence })?;
            if event.event == DOCUMENT_WAKE {
                event.stamp_live_epoch(self.epoch)?;
            }
        }
        let sent = transport.try_send_event(event).is_ok();
        if sent && ordered {
            self.sequence.store(sequence, Ordering::Release);
        }
        Ok((sequence, sent))
    }

    fn start_send(&self, output: &mut Output, transport: MessageSender, event: SessionEvent, sequence: u64) {
        self.sequence.store(sequence, Ordering::Release);
        output.sending = Some(Box::pin(async move { transport.send_event(event).await }));
    }

    fn wake_document(&self, change: DocumentChange) -> Result<(), EditorError> {
        self.document.retain(change, self.epoch)?;
        self.changed.notify_one();
        Ok(())
    }

    fn release_reconnect(&self, id: Uuid) {
        if let Ok(mut output) = self.output()
            && output.reconnect.is_some_and(|current| current.id == id)
        {
            output.reconnect = None;
            self.changed.notify_one();
        }
    }

    fn validate(&self, event: &SessionEvent) -> Result<(), EditorError> {
        if event.session_id != self.session {
            return Err(EditorError::SessionMismatch);
        }
        event.validate().map_err(|_| EditorError::InvalidEvent)
    }
}

/// Pause events until the reconnect response is sent or abandoned.
pub(crate) struct ReconnectLease {
    editor: Weak<SessionEditor>,
    id: Uuid,
}

impl Drop for ReconnectLease {
    fn drop(&mut self) {
        if let Some(editor) = self.editor.upgrade() {
            editor.release_reconnect(self.id);
        }
    }
}

#[derive(Default)]
struct Output {
    closed: bool,
    transport: Option<MessageSender>,
    reconnect: Option<ReconnectReservation>,
    sending: Option<BoxFuture<'static, std::io::Result<()>>>,
    /// Only required events rejected by immediate admission or produced while detached.
    required: VecDeque<SessionEvent>,
    refreshes: BTreeMap<RefreshKey, Refresh>,
    question_revision: Option<(u64, String)>,
    answers: HashMap<String, String>,
}

impl Output {
    fn keep_status_before_event(&mut self) {
        // Rollback and turn lifecycle events clear these fields in the editor.
        // Keep only the latest values before each boundary, then send them first.
        for key in [RefreshKey::ContextUsage, RefreshKey::TurnStatus] {
            if let Some(refresh) = self.refreshes.remove(&key) {
                self.required.push_back(refresh.event);
            }
        }
    }

    fn can_send(&self) -> bool {
        self.reconnect.is_none() && self.sending.is_none()
            && self.transport.as_ref().is_some_and(|transport| !transport.is_closed())
    }
}

struct Refresh {
    revision: u64,
    event: SessionEvent,
}

#[derive(Clone, Copy)]
struct ReconnectReservation {
    id: Uuid,
    deadline: Instant,
}

fn same_event(saved: &str, digest: &str) -> Result<(), EditorError> {
    if saved == digest {
        Ok(())
    } else {
        Err(EditorError::IdentityConflict)
    }
}

fn refresh_key(event: &SessionEvent) -> Option<(RefreshKey, u64)> {
    #[derive(Deserialize)]
    struct ProviderEvent<'a> {
        kind: &'a str,
        #[serde(borrow)]
        data: Option<&'a serde_json::value::RawValue>,
    }
    #[derive(Deserialize)]
    struct Revision {
        revision: u64,
    }
    match event.event.as_str() {
        "checks_changed" => Some((RefreshKey::Checks, 0)),
        "provider_event" => {
            let event: ProviderEvent<'_> = event.decode_payload().ok()?;
            match event.kind {
                // One root snapshot carries every agent and its current revision.
                "agent_updated" => {
                    let data: Revision = serde_json::from_str(event.data?.get()).ok()?;
                    Some((RefreshKey::Agents, data.revision))
                }
                "terminals_changed" => Some((RefreshKey::Terminals, 0)),
                "context_usage" => Some((RefreshKey::ContextUsage, 0)),
                "turn_status" => Some((RefreshKey::TurnStatus, 0)),
                _ => None,
            }
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests;
