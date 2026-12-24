//! Order live session notifications independently of outbound transport capacity.

mod document;
mod queue;
mod sender;

use std::{
    collections::VecDeque,
    num::NonZeroU64,
    sync::{
        Arc, Mutex, Weak,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};

use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::{Deserialize, Serialize};
use tokio::{sync::Notify, time::Instant};

use super::{
    notification::{ProviderDiagnostic, Severity},
    timeline::SessionTimeline,
};
use document::{DOCUMENT_WAKE, DocumentChange, DocumentNotifications};
use queue::PublicationQueue;
use sender::SendOutcome;
pub(super) use sender::{PublicationProgress, PublicationSender};

const RECONNECT_LEASE_DURATION: Duration = Duration::from_secs(30);
const RETRY_BATCH_LIMIT: usize = 32;

/// Identify an update that a caller may ask to publish again.
#[derive(Clone, Eq, Hash, PartialEq)]
pub(super) enum PublicationOrigin {
    /// Question snapshot revision.
    Questions(u64),
    /// Revision-scoped answer identity.
    PlanQuestionAnswer(String),
    /// Identifier for a session update deferred until ordered retention is available.
    DeferredUpdate(String),
}

/// Distinguish queueing, outbound admission, and an incomplete send.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(crate) enum PublicationState {
    /// The frame is waiting in the queue.
    Pending,
    /// The sender has started admission.
    Offering,
    /// Transport admitted the complete frame.
    Admitted,
    /// Complete admission is unknown, so the frame cannot be resent safely.
    Uncertain,
}

/// Report failures to retain a live notification or pause output for reconnect.
#[derive(Debug, thiserror::Error)]
pub(crate) enum PublicationError {
    /// Reconnect reservation expired before the response completed admission.
    #[error("reconnect response lease expired before confirmation")]
    ReconnectExpired,
    /// An earlier send or reconnect response reserves output.
    #[error("session output is already reserved")]
    OutputBusy,
    /// A producer retried an existing identity with different content.
    #[error("publication producer identity refers to different content")]
    IdentityConflict,
    /// The notification or reconnect lease belongs to another session.
    #[error("publication belongs to another session")]
    SessionMismatch,
    /// The notification violates the editor event contract.
    #[error("publication event violates the session event contract")]
    InvalidEvent,
    /// The sequence falls outside the accepted integer range.
    #[error("publication sequence must be a positive SQLite integer")]
    InvalidSequence,
    /// The next sequence cannot be assigned.
    #[error("publication sequence is exhausted")]
    SequenceExhausted,
    /// The session cannot retain the frame or advance ordered output.
    #[error("publication storage is unavailable")]
    Unavailable,
    /// The event payload cannot be encoded or decoded.
    #[error("publication record could not be encoded or decoded")]
    Codec(#[from] serde_json::Error),
}

impl PublicationError {
    fn requires_retry(&self) -> bool {
        matches!(self, Self::Codec(_) | Self::Unavailable | Self::SequenceExhausted)
    }
}

impl From<PublicationError> for crate::error::HarnessError {
    fn from(error: PublicationError) -> Self {
        Self::External(Box::new(error))
    }
}

/// Identify a publication within its session epoch.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "u64", into = "u64")]
pub(crate) struct PublicationSequence(NonZeroU64);

impl PublicationSequence {
    /// Get the positive session-local sequence used in logs and reconnect cursors.
    pub(crate) fn get(self) -> u64 {
        self.0.get()
    }
}

impl TryFrom<u64> for PublicationSequence {
    type Error = PublicationError;

    fn try_from(value: u64) -> Result<Self, Self::Error> {
        if i64::try_from(value).is_err() {
            return Err(PublicationError::InvalidSequence);
        }
        NonZeroU64::new(value)
            .map(Self)
            .ok_or(PublicationError::InvalidSequence)
    }
}

impl From<PublicationSequence> for u64 {
    fn from(sequence: PublicationSequence) -> Self {
        sequence.get()
    }
}

/// Keep the accepted event and its admission state together.
pub(crate) struct RetainedPublication {
    sequence: PublicationSequence,
    event: SessionEvent,
    state: PublicationState,
}

impl RetainedPublication {
    /// Get this event's identity within the current session epoch.
    pub(crate) fn sequence(&self) -> PublicationSequence {
        self.sequence
    }

    /// Get the event submitted by the producer.
    pub(crate) fn event(&self) -> &SessionEvent {
        &self.event
    }

    /// Get the state of the queued frame or its recorded admission result.
    pub(crate) fn state(&self) -> PublicationState {
        self.state
    }
}

/// Identify an outbound notification boundary within one live session.
#[derive(Deserialize, Serialize)]
pub(crate) struct LivePublication {
    epoch: uuid::Uuid,
    sequence: u64,
}

/// Coordinate ordered notifications, transcript wakes, and reconnect snapshots for one session.
pub(crate) struct SessionPublications {
    session: String,
    live_epoch: uuid::Uuid,
    queue: PublicationQueue,
    document: DocumentNotifications,
    changed: Notify,
    reconnect: Mutex<Option<ReconnectReservation>>,
    retention_failed: AtomicBool,
    retries: Mutex<VecDeque<RetentionRetry>>,
}

impl SessionPublications {
    /// Create a queue and publication epoch for one session.
    pub(crate) fn new(session: &str) -> Result<Self, PublicationError> {
        if session.trim().is_empty() {
            return Err(PublicationError::SessionMismatch);
        }
        Ok(Self {
            session: session.into(),
            live_epoch: uuid::Uuid::new_v4(),
            queue: PublicationQueue::default(),
            document: DocumentNotifications::default(),
            changed: Notify::new(),
            reconnect: Mutex::new(None),
            retention_failed: AtomicBool::new(false),
            retries: Mutex::default(),
        })
    }

    /// Keep a required notification in order before the sender admits its frame.
    pub(crate) fn publish(&self, event: SessionEvent) -> Result<Option<RetainedPublication>, PublicationError> {
        self.publish_required(event, None)
    }

    /// Publish a keyed update, reusing the sequence of an already queued question publication.
    pub(super) fn publish_once(
        &self,
        origin: PublicationOrigin,
        event: SessionEvent,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        self.publish_required(event, Some(origin))
    }

    /// Retain a notification group before the sender offers any frame from that group.
    pub(crate) fn publish_batch(&self, events: Vec<SessionEvent>) -> Result<(), PublicationError> {
        let mut has_document_wake = false;
        for event in &events {
            if event.event == DOCUMENT_WAKE {
                has_document_wake = true;
            } else {
                self.validate(event)?;
            }
        }
        let mut ordered = if has_document_wake {
            self.separate_document_wakes(events)?
        } else {
            events
        };
        if ordered.is_empty() {
            return Ok(());
        }
        let mut retries = self.retries.lock().map_err(|_| PublicationError::Unavailable)?;
        let result = if retries.is_empty() {
            self.queue.push_batch(self.live_epoch, &mut ordered)
        } else {
            Err(PublicationError::Unavailable)
        };
        if result.as_ref().err().is_some_and(PublicationError::requires_retry) {
            self.retain_for_retry(&mut retries, RetentionRetry::Batch(ordered))?;
        }
        self.changed.notify_one();
        result
    }

    /// Publish a refreshable view update while ordered retention is available.
    pub(crate) fn publish_refreshable(&self, event: SessionEvent) {
        let result = if event.event == DOCUMENT_WAKE {
            self.decode_wake(&event).and_then(|change| self.retain_wake(change))
        } else {
            self.ordered_mutation(PublicationError::Unavailable, || {
                self.validate(&event)?;
                self.queue.push(self.live_epoch, &event, None)?;
                self.changed.notify_one();
                Ok(())
            })
        };
        if let Err(error) = result {
            self.log_refresh_failure(&event, &error);
        }
    }

    /// Get the session id for producers that build their own notification payload.
    pub(super) fn session_id(&self) -> &str {
        &self.session
    }

    /// Publish a diagnostic about the native operation interrupt.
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
        if let Err(error) = self.publish(event) {
            tracing::warn!(session, code, %error, "could not publish Stop diagnostic");
        }
    }

    /// Get the next transcript flush deadline.
    pub(super) fn document_deadline(&self) -> Option<Instant> {
        self.document.deadline()
    }

    /// Bring a pending transcript flush forward.
    pub(crate) fn expedite_document(&self) {
        self.document.expedite(&self.changed);
    }

    /// Make the current transcript revision available before sending its wake.
    pub(crate) fn flush_document(
        &self,
        timeline: &mut SessionTimeline,
        force: bool,
    ) -> crate::error::Result<()> {
        self.document.flush(timeline, force, &self.changed)
    }

    /// Get whether a required notification failed retention during this session epoch.
    pub(super) fn retention_failed(&self) -> bool {
        self.retention_failed.load(Ordering::Acquire)
    }

    /// Hold the retention gate while committing a domain mutation that requires ordered output.
    pub(super) fn ordered_mutation<T, E>(
        &self,
        unavailable: E,
        mutation: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        let Ok(retries) = self.retries.lock() else {
            return Err(unavailable);
        };
        if self.retention_failed() || !retries.is_empty() {
            return Err(unavailable);
        }
        let result = mutation();
        drop(retries);
        result
    }

    /// Get whether required notifications still await a retention retry.
    pub(super) fn has_retention_retries(&self) -> bool {
        self.retries.lock().map_or(true, |retries| !retries.is_empty())
    }

    /// Retry the earliest required notifications before any later updates.
    pub(super) fn retry_retention(&self) -> Result<(), PublicationError> {
        let mut retries = self.retries.lock().map_err(|_| PublicationError::Unavailable)?;
        for _ in 0..RETRY_BATCH_LIMIT {
            match retries.front_mut() {
                Some(RetentionRetry::Single { origin, event }) => {
                    self.queue.push(self.live_epoch, event, origin.as_ref())?;
                }
                Some(RetentionRetry::Batch(events)) => self.queue.push_batch(self.live_epoch, events)?,
                None => break,
            }
            retries.pop_front();
            self.changed.notify_one();
        }
        Ok(())
    }

    /// Get the newest sequence assigned in the live session epoch for a snapshot.
    pub(crate) fn live_boundary(&self) -> LivePublication {
        LivePublication { epoch: self.live_epoch, sequence: self.queue.sequence() }
    }

    /// Pause new output while the reconnect response is built and admitted.
    pub(super) fn lease_reconnect(self: &Arc<Self>) -> Result<ReconnectLease, PublicationError> {
        let mut reservation = self.reconnect.lock().map_err(|_| PublicationError::Unavailable)?;
        if reservation.is_some() || self.queue.is_sending()? {
            return Err(PublicationError::OutputBusy);
        }
        let id = uuid::Uuid::new_v4();
        *reservation = Some(ReconnectReservation { id, deadline: Instant::now() + RECONNECT_LEASE_DURATION });
        self.changed.notify_one();
        Ok(ReconnectLease { publications: Arc::downgrade(self), id })
    }

    /// Verify the admitted response still holds a live lease for this session.
    pub(super) fn confirm_reconnect(&self, lease: &ReconnectLease) -> Result<(), PublicationError> {
        let publications = lease.publications.upgrade().ok_or(PublicationError::ReconnectExpired)?;
        if !std::ptr::eq(self, publications.as_ref()) {
            return Err(PublicationError::SessionMismatch);
        }
        let reservation = self.reconnect.lock().map_err(|_| PublicationError::Unavailable)?;
        if reservation.as_ref().is_some_and(|reservation| reservation.id == lease.id && Instant::now() < reservation.deadline) {
            return Ok(());
        }
        Err(PublicationError::ReconnectExpired)
    }

    /// Wake after the current lease expires so output can resume without a client response.
    pub(super) async fn reconnect_lease_expiry(&self) {
        let scheduled = self.reconnect.lock().ok().and_then(|reservation| *reservation);
        let Some(reservation) = scheduled else {
            return std::future::pending().await;
        };
        tokio::time::sleep_until(reservation.deadline).await;
        self.release_reconnect(reservation.id);
    }

    /// Wait for publication work without blocking its producers on transport capacity.
    pub(super) async fn changed(&self) {
        self.changed.notified().await;
    }

    fn begin_offer(&self) -> Result<Option<(PublicationSequence, SessionEvent)>, PublicationError> {
        if !self.queue.may_have_pending() {
            return Ok(None);
        }
        // Hold the lease lock until the queue reserves the frame being sent.
        let reservation = self.reconnect.lock().map_err(|_| PublicationError::Unavailable)?;
        if reservation.is_some() {
            return Ok(None);
        }
        self.queue.begin_offer(&self.document)
    }

    fn complete_offer(&self, sequence: PublicationSequence, outcome: SendOutcome) -> Result<(), PublicationError> {
        self.queue.complete_offer(sequence, outcome)?;
        self.changed.notify_one();
        Ok(())
    }

    fn take_wake(&self) -> Result<Option<SessionEvent>, PublicationError> {
        if self.queue.may_have_pending() {
            return Ok(None);
        }
        let reservation = self.reconnect.lock().map_err(|_| PublicationError::Unavailable)?;
        if reservation.is_some() {
            return Ok(None);
        }
        self.document.take_ready(&self.session)
    }

    fn publish_required(
        &self,
        event: SessionEvent,
        origin: Option<PublicationOrigin>,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        self.validate(&event)?;
        if event.event == DOCUMENT_WAKE {
            let change: DocumentChange = event.decode_payload()?;
            if !change.is_handoff() {
                return self.retain_wake(change).map(|()| None);
            }
            self.document.retain_handoff(change.revision)?;
        }

        let mut retries = self.retries.lock().map_err(|_| PublicationError::Unavailable)?;
        let result = if retries.is_empty() {
            self.queue.push(self.live_epoch, &event, origin.as_ref())
        } else {
            Err(PublicationError::Unavailable)
        };
        match result {
            Ok((sequence, state)) => {
                self.changed.notify_one();
                Ok(Some(RetainedPublication { sequence, event, state }))
            }
            Err(error) => {
                if error.requires_retry() {
                    self.retain_for_retry(&mut retries, RetentionRetry::Single { origin, event })?;
                }
                Err(error)
            }
        }
    }

    fn separate_document_wakes(&self, events: Vec<SessionEvent>) -> Result<Vec<SessionEvent>, PublicationError> {
        let mut ordered = Vec::new();
        for event in events {
            if event.event != DOCUMENT_WAKE {
                ordered.push(event);
                continue;
            }
            match self.decode_wake(&event) {
                Ok(change) if change.is_handoff() => {
                    self.document.retain_handoff(change.revision)?;
                    ordered.push(event);
                }
                Ok(change) => {
                    if let Err(error) = self.retain_wake(change) {
                        self.log_refresh_failure(&event, &error);
                    }
                }
                Err(error) => self.log_refresh_failure(&event, &error),
            }
        }
        Ok(ordered)
    }

    fn retain_for_retry(
        &self,
        retries: &mut VecDeque<RetentionRetry>,
        retry: RetentionRetry,
    ) -> Result<(), PublicationError> {
        self.retention_failed.store(true, Ordering::Release);
        if let RetentionRetry::Single { origin: Some(origin), event } = &retry
            && let Some(previous) = retries.iter().find_map(|retry| retry.event_for(origin))
        {
            if previous != event {
                return Err(PublicationError::IdentityConflict);
            }
        } else {
            retries.push_back(retry);
        }
        self.changed.notify_one();
        Ok(())
    }

    fn release_reconnect(&self, id: uuid::Uuid) {
        if let Ok(mut reservation) = self.reconnect.lock()
            && reservation.as_ref().is_some_and(|current| current.id == id)
        {
            *reservation = None;
            self.changed.notify_one();
        }
    }

    fn decode_wake(&self, event: &SessionEvent) -> Result<DocumentChange, PublicationError> {
        self.validate(event)?;
        Ok(event.decode_payload()?)
    }

    fn retain_wake(&self, change: DocumentChange) -> Result<(), PublicationError> {
        self.document.retain(change, self.live_epoch)?;
        self.changed.notify_one();
        Ok(())
    }

    fn validate(&self, event: &SessionEvent) -> Result<(), PublicationError> {
        if event.session_id != self.session {
            return Err(PublicationError::SessionMismatch);
        }
        event.validate().map_err(|_| PublicationError::InvalidEvent)
    }

    fn log_refresh_failure(&self, event: &SessionEvent, error: &PublicationError) {
        tracing::warn!(
            session_id = %self.session,
            event = %event.event,
            %error,
            "refreshable session notification could not be queued"
        );
    }
}

/// Keep output paused until the reconnect response finishes admission or is abandoned.
pub(crate) struct ReconnectLease {
    publications: Weak<SessionPublications>,
    id: uuid::Uuid,
}

impl Drop for ReconnectLease {
    fn drop(&mut self) {
        if let Some(publications) = self.publications.upgrade() {
            publications.release_reconnect(self.id);
        }
    }
}

#[derive(Clone, Copy)]
struct ReconnectReservation {
    id: uuid::Uuid,
    deadline: Instant,
}

enum RetentionRetry {
    Single { origin: Option<PublicationOrigin>, event: SessionEvent },
    Batch(Vec<SessionEvent>),
}

impl RetentionRetry {
    fn event_for(&self, origin: &PublicationOrigin) -> Option<&SessionEvent> {
        match self {
            Self::Single { origin: Some(previous), event } if previous == origin => Some(event),
            Self::Single { .. } | Self::Batch(_) => None,
        }
    }
}

#[cfg(test)]
mod tests;
