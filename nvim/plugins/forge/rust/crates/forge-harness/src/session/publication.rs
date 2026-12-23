//! Order live session notifications independently of their outbound channel.

use std::{
    collections::{HashMap, VecDeque},
    num::NonZeroU64,
    sync::{
        Arc, Mutex, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};

use forge_protocol::{message::SessionEvent, outbound::MessageSender};

use serde::{Deserialize, Serialize};

/// Identify one immutable producer fact whose publication may be recovered after a failed acknowledgment.
#[derive(Eq, PartialEq, Serialize)]
#[serde(tag = "kind", content = "identity", rename_all = "snake_case")]
pub(super) enum PublicationOrigin {
    /// The committed question snapshot at this session-local revision.
    Questions(u64),
    /// The immutable result of this revision-scoped answer, independently of caller observation.
    PlanQuestionAnswer(String),
    /// One owner-held update retains this identity across failed append observations.
    OwnerUpdate(String),
}

/// Identify a publication within its owner epoch.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "u64", into = "u64")]
pub(crate) struct PublicationSequence(NonZeroU64);

impl PublicationSequence {
    /// Get the positive session-local sequence used in logs and delivery cursors.
    pub(crate) fn get(self) -> u64 {
        self.0.get()
    }
}

impl TryFrom<u64> for PublicationSequence {
    type Error = PublicationError;
    /// Reject zero and out-of-range persisted or caller-provided delivery cursors.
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
    /// Preserve a committed publication identity without creating a new sequence.
    fn from(sequence: PublicationSequence) -> Self {
        sequence.get()
    }
}

/// Distinguish local persistence, outbound admission, and an interrupted delivery observation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(crate) enum PublicationState {
    /// The complete event is retained and no transport admission has been established.
    Pending,
    /// Delivery was authorized; interruption cannot prove whether its frame entered transport.
    Offering,
    /// The complete frame entered ordered outbound delivery; this is not a UI acknowledgment.
    Admitted,
    /// Host interruption ended an offer without durable admission evidence; never blindly resend it.
    Uncertain,
}

/// Keep the committed event and its delivery evidence together for later delivery or recovery.
pub(crate) struct RetainedPublication {
    sequence: PublicationSequence,
    event: SessionEvent,
    state: PublicationState,
}

impl RetainedPublication {
    /// Get this event's durable session-local identity.
    pub(crate) fn sequence(&self) -> PublicationSequence {
        self.sequence
    }
    /// Get the complete event without exposing mutation of committed content.
    pub(crate) fn event(&self) -> &SessionEvent {
        &self.event
    }
    /// Get delivery evidence without inferring remote receipt from channel admission.
    pub(crate) fn state(&self) -> PublicationState {
        self.state
    }
}

/// Serialize publication identity and delivery evidence independently of exchange mutation ownership.
pub(crate) struct SessionPublications {
    session: String,
    live_epoch: uuid::Uuid,
    live_sequence: AtomicU64,
    live_queue: Mutex<LiveQueue>,
    changed: tokio::sync::Notify,
    reconciliation: Mutex<Option<PublicationBarrier>>,
    failed: AtomicBool,
    recovery: Mutex<std::collections::VecDeque<PublicationRecovery>>,
    /// The newest undelivered document notification. It is never stored: a lost wake heals
    /// through the reconnect snapshot's timeline revision.
    document_wake: Mutex<DocumentWakes>,
    /// Whether a pending notification may exist. A drained delivery scan clears it.
    unadmitted: AtomicBool,
}

struct DocumentWake {
    change: DocumentChange,
    deadline: tokio::time::Instant,
}

#[derive(Default)]
struct DocumentWakes {
    pending: Option<DocumentWake>,
    ready: Option<DocumentChange>,
    ordered_flush: bool,
}

const DOCUMENT_UPDATE_WINDOW: std::time::Duration = std::time::Duration::from_millis(64);

/// Keep transport work under the current owner. A replacement reconstructs state from domain facts.
#[derive(Default)]
struct LiveQueue {
    pending: VecDeque<LiveEntry>,
    offering: Option<PublicationSequence>,
    origins: HashMap<String, LiveReceipt>,
}

struct LiveEntry {
    publication: RetainedPublication,
    origin: Option<String>,
    handoff_wake: bool,
}

struct LiveReceipt {
    sequence: PublicationSequence,
    fingerprint: String,
    state: PublicationState,
}

/// Identify an outbound notification boundary within one session owner.
#[derive(Deserialize, Serialize)]
pub(crate) struct LivePublication {
    epoch: uuid::Uuid,
    sequence: u64,
}

/// Name the notification that only tells the editor a newer document revision exists.
const DOCUMENT_WAKE: &str = "document_changed";

/// A status has its own source revision when a later change carries only document text.
#[derive(Deserialize, Serialize)]
struct DocumentChange {
    session_id: String,
    revision: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<crate::session::state_machine::SessionPhase>,
    #[serde(skip_serializing_if = "Option::is_none")]
    status_revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    checks_running: Option<bool>,
    // Null clears an earlier check while omission preserves it.
    #[serde(
        default,
        deserialize_with = "active_check",
        skip_serializing_if = "Option::is_none"
    )]
    active_check_run: Option<Option<String>>,
    #[serde(rename = "_live_owner_epoch", skip_serializing_if = "Option::is_none")]
    owner_epoch: Option<uuid::Uuid>,
}

fn active_check<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<String>>, D::Error> {
    Option::<String>::deserialize(input).map(Some)
}

impl DocumentChange {
    fn status_revision(&self) -> Option<u64> {
        self.status
            .as_ref()
            .map(|_| self.status_revision.unwrap_or(self.revision))
    }

    /// Keep the hand-off visible before the next exchange changes the same document.
    fn is_handoff(&self) -> bool {
        matches!(
            self.status,
            Some(crate::session::state_machine::SessionPhase::Working {
                activity: crate::session::state_machine::WorkflowActivity::HandingOff,
                ..
            })
        )
    }

    /// Coalesce a newer document wake, retaining the status of the newest status-bearing revision.
    fn overlay(&mut self, later: Self) {
        let old_status = self.status_revision();
        let new_status = later.status_revision();
        self.revision = self.revision.max(later.revision);
        self.status_revision = old_status.max(new_status);
        self.owner_epoch = later.owner_epoch.or(self.owner_epoch);
        if new_status >= old_status {
            self.status = later.status.or(self.status.take());
            self.checks_running = later.checks_running.or(self.checks_running);
            self.active_check_run = later.active_check_run.or(self.active_check_run.take());
        }
    }

    fn into_event(self, session_id: String) -> Result<SessionEvent, serde_json::Error> {
        SessionEvent::new(
            session_id,
            forge_protocol::contract::SessionEventName::DocumentChanged,
            self,
        )
    }
}

/// Retain the exact identities and bytes whose commit or delivery evidence was not observed.
struct PublicationRecovery {
    key: String,
    events: Vec<(PublicationOrigin, SessionEvent)>,
}

/// Hold output behind one bounded owner snapshot until its response is admitted or abandoned.
pub(super) struct PublicationLease {
    publications: Weak<SessionPublications>,
    id: uuid::Uuid,
}

impl Drop for PublicationLease {
    /// Release an abandoned response without claiming any publication reached the client.
    fn drop(&mut self) {
        if let Some(publications) = self.publications.upgrade() {
            publications.release_reconciliation(self.id);
        }
    }
}

struct PublicationBarrier {
    id: uuid::Uuid,
    deadline: tokio::time::Instant,
}

impl SessionPublications {
    /// Publish a diagnostic about the native operation interrupt.
    pub(super) fn stop_interrupt(
        &self,
        session: &str,
        code: &'static str,
        message: &str,
        severity: Option<super::notification::Severity>,
    ) {
        let event = SessionEvent::new(
            session.to_owned(),
            forge_protocol::contract::SessionEventName::ProviderEvent,
            super::notification::ProviderDiagnostic {
                code: Some(code),
                text: message,
                data: severity,
            },
        )
        .expect("provider diagnostic is serializable");
        if let Err(error) = self.publish(event, None) {
            tracing::warn!(session, code, %error, "could not publish Stop diagnostic");
        }
    }

    /// Create an owner-local publication queue for the session.
    pub(crate) fn new(session: &str) -> Result<Self, PublicationError> {
        if session.trim().is_empty() {
            return Err(PublicationError::SessionMismatch);
        }
        Ok(Self {
            session: session.into(),
            live_epoch: uuid::Uuid::new_v4(),
            live_sequence: AtomicU64::new(0),
            live_queue: Mutex::default(),
            changed: tokio::sync::Notify::new(),
            reconciliation: Mutex::new(None),
            failed: AtomicBool::new(false),
            recovery: Mutex::new(std::collections::VecDeque::new()),
            document_wake: Mutex::default(),
            unadmitted: AtomicBool::new(true),
        })
    }

    /// Capture the newest sequence assigned before a reconnect reserves outbound delivery.
    pub(crate) fn live_boundary(&self) -> LivePublication {
        LivePublication {
            epoch: self.live_epoch,
            sequence: self.live_sequence.load(Ordering::Acquire),
        }
    }

    fn stamp_live_event(&self, event: &mut SessionEvent, sequence: u64) {
        event
            .stamp_live_publication(LivePublication {
                epoch: self.live_epoch,
                sequence,
            })
            .expect("publication is serializable");
        if event.event == DOCUMENT_WAKE {
            self.stamp_document_wake(event);
        }
    }

    /// Identify the owner for every document wake, including sequenced hand-offs.
    fn stamp_document_wake(&self, event: &mut SessionEvent) {
        event
            .stamp_live_owner_epoch(self.live_epoch)
            .expect("epoch is serializable");
    }

    fn enqueue_live(
        &self,
        queue: &mut LiveQueue,
        event: &SessionEvent,
        origin: Option<&PublicationOrigin>,
    ) -> Result<(PublicationSequence, PublicationState), PublicationError> {
        let replay = origin
            .filter(|origin| !matches!(origin, PublicationOrigin::OwnerUpdate(_)))
            .map(|origin| -> Result<_, PublicationError> {
                Ok((
                    serde_json::to_string(origin)?,
                    forge_plan::digest_serialized(event)?,
                ))
            })
            .transpose()?;
        if let Some((origin, fingerprint)) = &replay
            && let Some(receipt) = queue.origins.get(origin)
        {
            if receipt.fingerprint != *fingerprint {
                return Err(PublicationError::IdentityConflict);
            }
            return Ok((receipt.sequence, receipt.state));
        }

        let next = self
            .live_sequence
            .load(Ordering::Acquire)
            .checked_add(1)
            .ok_or(PublicationError::SequenceExhausted)?;
        let sequence = PublicationSequence::try_from(next)?;
        let mut event = event.clone();
        self.stamp_live_event(&mut event, next);
        let origin = replay.map(|(origin, fingerprint)| {
            queue.origins.insert(
                origin.clone(),
                LiveReceipt {
                    sequence,
                    fingerprint,
                    state: PublicationState::Pending,
                },
            );
            origin
        });
        // Only hand-off document wakes enter the ordered live queue; ordinary document wakes
        // coalesce in `document_wake`.
        let handoff_wake = event.event == DOCUMENT_WAKE;
        queue.pending.push_back(LiveEntry {
            publication: RetainedPublication {
                sequence,
                event,
                state: PublicationState::Pending,
            },
            origin,
            handoff_wake,
        });
        self.live_sequence.store(next, Ordering::Release);
        self.mark_ready();
        Ok((sequence, PublicationState::Pending))
    }

    /// Wake delivery after a change that may have left a non-admitted row.
    fn mark_ready(&self) {
        self.unadmitted.store(true, Ordering::Release);
        self.changed.notify_one();
    }

    /// Keep only the newest document notification; delivery sends it once the outbox drains.
    fn retain_wake(&self, mut change: DocumentChange) -> Result<(), PublicationError> {
        change.owner_epoch = Some(self.live_epoch);
        let mut wake = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        match &mut wake.pending {
            Some(older) => older.change.overlay(change),
            None => {
                wake.pending = Some(DocumentWake {
                    change,
                    deadline: tokio::time::Instant::now() + DOCUMENT_UPDATE_WINDOW,
                });
            }
        }
        drop(wake);
        self.changed.notify_one();
        Ok(())
    }

    /// Get the deadline of the first change in the current visual batch.
    pub(super) fn document_deadline(&self) -> Option<tokio::time::Instant> {
        let wakes = self.document_wake.lock().ok()?;
        if wakes.ordered_flush {
            Some(tokio::time::Instant::now())
        } else {
            wakes.pending.as_ref().map(|wake| wake.deadline)
        }
    }

    /// Publish the pending visual batch at the next driver boundary.
    pub(crate) fn expedite_document(&self) {
        if let Ok(mut pending) = self.document_wake.lock()
            && let Some(wake) = pending.pending.as_mut()
        {
            wake.deadline = tokio::time::Instant::now();
            self.changed.notify_one();
        }
    }

    /// Materialize a visual batch before making its notification eligible for delivery.
    pub(crate) fn flush_document(
        &self,
        presentation: &mut crate::session::presentation::session::SessionPresentation,
        force: bool,
    ) -> crate::error::Result<()> {
        let mut wakes = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if !force
            && !wakes.ordered_flush
            && !wakes
                .pending
                .as_ref()
                .is_some_and(|wake| wake.deadline <= tokio::time::Instant::now())
        {
            return Ok(());
        }
        let ordered = std::mem::take(&mut wakes.ordered_flush);
        let pending = wakes.pending.take();
        let result = presentation.flush_document();
        let pending = pending.filter(|_| result.is_ok());
        let notify = ordered || pending.is_some();
        if let Some(wake) = pending {
            match &mut wakes.ready {
                Some(older) => older.overlay(wake.change),
                None => wakes.ready = Some(wake.change),
            }
        }
        if notify {
            self.changed.notify_one();
        }
        result
    }

    /// An ordered hand-off also covers any older, unsent document revision.
    fn supersede_pending_wake(&self, revision: u64) -> Result<(), PublicationError> {
        let mut wake = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        wake.ordered_flush = true;
        if wake
            .pending
            .as_ref()
            .is_some_and(|pending| pending.change.revision <= revision)
        {
            wake.pending = None;
        }
        if wake
            .ready
            .as_ref()
            .is_some_and(|ready| ready.revision <= revision)
        {
            wake.ready = None;
        }
        Ok(())
    }

    /// Take the wake only when no sequenced publication or reconnect response precedes it.
    fn take_wake(&self) -> Result<Option<SessionEvent>, PublicationError> {
        if self.unadmitted.load(Ordering::Acquire) || self.reconciliation_pending()? {
            return Ok(None);
        }
        let change = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?
            .ready
            .take();
        change
            .map(|change| change.into_event(self.session.clone()))
            .transpose()
            .map_err(PublicationError::from)
    }

    /// Get whether any required publication lost storage certification in this owner epoch.
    pub(super) fn storage_failed(&self) -> bool {
        self.failed.load(Ordering::Acquire)
    }

    /// Serialize a domain transaction's outbox insert against failed and concurrent publication prefixes.
    pub(super) fn ordered_mutation<T, E>(
        &self,
        unavailable: E,
        mutation: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        let pending = match self.recovery.lock() {
            Ok(pending) => pending,
            Err(_) => return Err(unavailable),
        };
        if self.storage_failed() || !pending.is_empty() {
            return Err(unavailable);
        }
        let result = mutation();
        drop(pending);
        result
    }

    /// Get whether exact failed publication payloads still require a retention retry.
    pub(super) fn has_recovery(&self) -> bool {
        self.recovery
            .lock()
            .map_or(true, |pending| !pending.is_empty())
    }

    /// Retry a bounded prefix without resending output or allocating replacement publication identities.
    pub(super) fn retry_recovery(&self) -> Result<(), PublicationError> {
        let mut pending = self
            .recovery
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        for _ in 0..32 {
            let Some(batch) = pending.front() else {
                break;
            };
            self.append_batch(&batch.events)?;
            pending.pop_front();
        }
        self.mark_ready();
        Ok(())
    }

    /// Queue a logical publication behind the failed prefix without changing a retained identity.
    fn retain_failure(
        &self,
        pending: &mut std::collections::VecDeque<PublicationRecovery>,
        key: String,
        events: Vec<(PublicationOrigin, SessionEvent)>,
    ) -> Result<(), PublicationError> {
        self.failed.store(true, Ordering::Release);
        if let Some(previous) = pending.iter().find(|batch| batch.key == key) {
            if previous.events != events {
                return Err(PublicationError::IdentityConflict);
            }
        } else {
            pending.push_back(PublicationRecovery { key, events });
        }
        self.mark_ready();
        Ok(())
    }

    /// Pause new output only when no earlier offer remains in flight.
    pub(super) fn begin_reconciliation(
        self: &Arc<Self>,
    ) -> Result<PublicationLease, PublicationError> {
        let mut barrier = self
            .reconciliation
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if barrier.is_some() {
            return Err(PublicationError::DeliveryInProgress);
        }
        let offering = self
            .live_queue
            .lock()
            .map_err(|_| PublicationError::Unavailable)?
            .offering
            .is_some();
        if offering {
            return Err(PublicationError::DeliveryInProgress);
        }
        let id = uuid::Uuid::new_v4();
        *barrier = Some(PublicationBarrier {
            id,
            deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(30),
        });
        self.mark_ready();
        Ok(PublicationLease {
            publications: Arc::downgrade(self),
            id,
        })
    }

    /// Confirm only a still-owned response lease.
    pub(super) fn confirm_reconciliation(
        &self,
        lease: &PublicationLease,
    ) -> Result<(), PublicationError> {
        let owner = lease
            .publications
            .upgrade()
            .ok_or(PublicationError::ReconciliationExpired)?;
        if !std::ptr::eq(self, owner.as_ref()) {
            return Err(PublicationError::SessionMismatch);
        }
        let live = self
            .reconciliation
            .lock()
            .map_err(|_| PublicationError::Unavailable)?
            .as_ref()
            .is_some_and(|barrier| {
                barrier.id == lease.id && tokio::time::Instant::now() < barrier.deadline
            });
        if !live {
            return Err(PublicationError::ReconciliationExpired);
        }
        Ok(())
    }

    /// Wake the owner at the current lease deadline, even when no client or publication remains active.
    pub(super) async fn reconciliation_expiry(&self) {
        let scheduled = self.reconciliation.lock().ok().and_then(|barrier| {
            barrier
                .as_ref()
                .map(|barrier| (barrier.id, barrier.deadline))
        });
        let Some((id, deadline)) = scheduled else {
            return std::future::pending().await;
        };
        tokio::time::sleep_until(deadline).await;
        self.release_reconciliation(id);
    }

    /// Release only the matching lease so a late drop cannot clear a newer snapshot's barrier.
    fn release_reconciliation(&self, id: uuid::Uuid) {
        if let Ok(mut barrier) = self.reconciliation.lock()
            && barrier.as_ref().is_some_and(|barrier| barrier.id == id)
        {
            *barrier = None;
            self.mark_ready();
        }
    }

    /// Get whether a coherent owner response currently reserves the output boundary.
    fn reconciliation_pending(&self) -> Result<bool, PublicationError> {
        self.reconciliation
            .lock()
            .map(|barrier| barrier.is_some())
            .map_err(|_| PublicationError::Unavailable)
    }

    /// Commit a complete event before attempting bounded, nonblocking outbound admission.
    /// Pending or uncertain earlier publications prevent later events from bypassing their order.
    pub(crate) fn publish(
        &self,
        event: SessionEvent,
        transport: Option<&MessageSender>,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        self.publish_once(
            PublicationOrigin::OwnerUpdate(uuid::Uuid::new_v4().to_string()),
            event,
            transport,
        )
    }

    /// Try to publish a refreshable view update in order without retaining it for recovery.
    pub(crate) fn publish_observation(&self, event: SessionEvent) {
        let result = if event.event == DOCUMENT_WAKE {
            self.decode_wake(&event)
                .and_then(|change| self.retain_wake(change))
        } else {
            (|| {
                let pending = self
                    .recovery
                    .lock()
                    .map_err(|_| PublicationError::Unavailable)?;
                if self.storage_failed() || !pending.is_empty() {
                    return Err(PublicationError::Unavailable);
                }
                self.append(&event, None)?;
                Ok(())
            })()
        };
        if let Err(error) = result {
            self.observation_failed(&event, &error);
        }
    }

    /// Retain one logical notification group atomically before the owner offers any of its frames.
    pub(crate) fn publish_batch(&self, events: Vec<SessionEvent>) -> Result<(), PublicationError> {
        for event in events.iter().filter(|event| event.event != DOCUMENT_WAKE) {
            self.validate(event)?;
        }
        let mut ordered = Vec::new();
        for event in events {
            if event.event == DOCUMENT_WAKE {
                let change = match self.decode_wake(&event) {
                    Ok(change) => change,
                    Err(error) => {
                        self.observation_failed(&event, &error);
                        continue;
                    }
                };
                if change.is_handoff() {
                    self.supersede_pending_wake(change.revision)?;
                    ordered.push(event);
                } else if let Err(error) = self.retain_wake(change) {
                    self.observation_failed(&event, &error);
                }
            } else {
                ordered.push(event);
            }
        }
        if ordered.is_empty() {
            return Ok(());
        }
        let key = uuid::Uuid::new_v4().to_string();
        let events: Vec<_> = ordered
            .into_iter()
            .enumerate()
            .map(|(index, event)| {
                (
                    PublicationOrigin::OwnerUpdate(format!("{key}:{index}")),
                    event,
                )
            })
            .collect();
        let mut pending = self
            .recovery
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if !pending.is_empty() {
            self.retain_failure(&mut pending, key, events)?;
            return Err(PublicationError::Unavailable);
        }
        let result = self.append_batch(&events);
        if result
            .as_ref()
            .err()
            .is_some_and(PublicationError::requires_recovery)
        {
            self.retain_failure(&mut pending, key, events)?;
        }
        result
    }

    /// Commit one recovered or newly assigned atomic event group with its original identities.
    fn append_batch(
        &self,
        events: &[(PublicationOrigin, SessionEvent)],
    ) -> Result<(), PublicationError> {
        let queue = &self.live_queue;
        for (_, event) in events {
            self.validate(event)?;
        }
        let mut queue = queue.lock().map_err(|_| PublicationError::Unavailable)?;
        let count = u64::try_from(events.len()).map_err(|_| PublicationError::SequenceExhausted)?;
        if count != 0 {
            let last = self
                .live_sequence
                .load(Ordering::Acquire)
                .checked_add(count)
                .ok_or(PublicationError::SequenceExhausted)?;
            PublicationSequence::try_from(last)?;
        }
        for (_, event) in events {
            self.enqueue_live(&mut queue, event, None)?;
        }
        Ok(())
    }

    /// Retain a producer fact exactly once; reject identity reuse with different content.
    /// Recovery observes its original retention evidence and never repeats an uncertain send.
    pub(super) fn publish_once(
        &self,
        origin: PublicationOrigin,
        event: SessionEvent,
        _transport: Option<&MessageSender>,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        if event.event == DOCUMENT_WAKE {
            let change = self.decode_wake(&event)?;
            if change.is_handoff() {
                self.supersede_pending_wake(change.revision)?;
            } else {
                return self.retain_wake(change).map(|()| None);
            }
        }
        let mut pending = self
            .recovery
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if !pending.is_empty() {
            let key = serde_json::to_string(&origin)?;
            self.retain_failure(&mut pending, key, vec![(origin, event)])?;
            return Err(PublicationError::Unavailable);
        }
        match self.append(&event, Some(&origin)) {
            Ok((sequence, state)) => Ok(Some(RetainedPublication {
                sequence,
                event,
                state,
            })),
            Err(error) => {
                if error.requires_recovery() {
                    let key = serde_json::to_string(&origin)?;
                    self.retain_failure(&mut pending, key, vec![(origin, event)])?;
                }
                Err(error)
            }
        }
    }

    /// Atomically retain the event and optional producer identity before authorizing any output.
    fn append(
        &self,
        event: &SessionEvent,
        origin: Option<&PublicationOrigin>,
    ) -> Result<(PublicationSequence, PublicationState), PublicationError> {
        self.validate(event)?;
        let mut queue = self
            .live_queue
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        self.enqueue_live(&mut queue, event, origin)
    }

    /// Wait for retained content without making a producer wait for outbound transport capacity.
    pub(super) async fn changed(&self) {
        self.changed.notified().await;
    }

    /// Authorize only the oldest undelivered event, retaining an offer boundary before external work.
    fn begin_offer(&self) -> Result<Option<RetainedPublication>, PublicationError> {
        // Clear before scanning: a row retained during the scan sets the flag again.
        if !self.unadmitted.swap(false, Ordering::AcqRel) {
            return Ok(None);
        }
        let mut drained = false;
        let offer = self.scan_offer(&mut drained);
        if !drained {
            self.unadmitted.store(true, Ordering::Release);
        }
        offer
    }

    /// Scan for the oldest undelivered row, reporting `drained` only when none remains.
    fn scan_offer(
        &self,
        drained: &mut bool,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        let queue = &self.live_queue;
        let barrier = self
            .reconciliation
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if barrier.is_some() {
            return Ok(None);
        }
        let mut queue = queue.lock().map_err(|_| PublicationError::Unavailable)?;
        if queue.offering.is_some() {
            return Ok(None);
        }
        let Some(first) = queue.pending.front() else {
            *drained = true;
            return Ok(None);
        };
        if first.handoff_wake
            && self
                .document_wake
                .lock()
                .map_err(|_| PublicationError::Unavailable)?
                .ordered_flush
        {
            return Ok(None);
        }
        let publication = RetainedPublication {
            sequence: first.publication.sequence,
            event: first.publication.event.clone(),
            state: PublicationState::Offering,
        };
        let origin = first.origin.clone();
        if let Some(receipt) = origin.and_then(|origin| queue.origins.get_mut(&origin)) {
            receipt.state = PublicationState::Offering;
        }
        queue.offering = Some(publication.sequence);
        Ok(Some(publication))
    }

    /// Commit the retained worker's observation; retrying this write never repeats its external send.
    fn complete_offer(
        &self,
        sequence: PublicationSequence,
        outcome: DeliveryOutcome,
    ) -> Result<(), PublicationError> {
        let queue = &self.live_queue;
        let mut queue = queue.lock().map_err(|_| PublicationError::Unavailable)?;
        if queue.offering != Some(sequence)
            || queue
                .pending
                .front()
                .map(|first| first.publication.sequence)
                != Some(sequence)
        {
            return Err(PublicationError::Unavailable);
        }
        queue.offering = None;
        if let Some(origin) = queue.pending.pop_front().and_then(|entry| entry.origin)
            && let Some(receipt) = queue.origins.get_mut(&origin)
        {
            receipt.state = match outcome {
                DeliveryOutcome::Admitted => PublicationState::Admitted,
                DeliveryOutcome::Uncertain => PublicationState::Uncertain,
            };
        }
        Ok(())
    }

    /// Reject cross-session or unrecognized notifications before they enter retained publication storage.
    fn validate(&self, event: &SessionEvent) -> Result<(), PublicationError> {
        if event.session_id != self.session {
            return Err(PublicationError::SessionMismatch);
        }
        event.validate().map_err(|_| PublicationError::InvalidEvent)
    }

    fn decode_wake(&self, event: &SessionEvent) -> Result<DocumentChange, PublicationError> {
        self.validate(event)?;
        Ok(event.decode_payload()?)
    }

    fn observation_failed(&self, event: &SessionEvent, error: &PublicationError) {
        tracing::warn!(
            session_id = %self.session,
            event = %event.event,
            %error,
            "session observation publication failed"
        );
    }
}

/// Distinguish completed frame admission from any interrupted or failed multipart send.
#[derive(Clone, Copy)]
enum DeliveryOutcome {
    Admitted,
    Uncertain,
}

/// Retain the exact output job or its observation until storage records its delivery evidence.
enum ActiveDelivery {
    Sending {
        sequence: PublicationSequence,
        worker: tokio::task::JoinHandle<DeliveryOutcome>,
    },
    Observed {
        sequence: PublicationSequence,
        outcome: DeliveryOutcome,
    },
    /// An unsequenced document wake waiting for outbound capacity.
    Waking { worker: tokio::task::JoinHandle<()> },
}

/// Describe one delivery boundary for correlated owner logs without claiming receipt by the UI.
pub(super) enum PublicationProgress {
    Offering(PublicationSequence),
    Admitted(PublicationSequence),
    Uncertain(PublicationSequence),
}

/// Own one ordered publication worker independently of native exchange completion and collection.
#[derive(Default)]
pub(super) struct PublicationDelivery {
    active: Option<ActiveDelivery>,
    retry_at: Option<tokio::time::Instant>,
}

impl PublicationDelivery {
    /// Advance one delivery boundary; preserve completed observations across failed evidence writes.
    pub(super) fn update(
        &mut self,
        publications: &SessionPublications,
        transport: Option<&MessageSender>,
    ) -> Result<Option<PublicationProgress>, PublicationError> {
        if self
            .retry_at
            .is_some_and(|deadline| tokio::time::Instant::now() < deadline)
        {
            return Ok(None);
        }
        self.retry_at = None;
        let progress = self.advance(publications, transport);
        if progress.is_err() {
            self.retry_at =
                Some(tokio::time::Instant::now() + std::time::Duration::from_millis(250));
        }
        progress
    }

    /// Observe a retained job without exposing its handle to caller cancellation or re-awaiting it.
    pub(super) async fn next(&mut self) {
        if let Some(deadline) = self.retry_at {
            tokio::time::sleep_until(deadline).await;
            return;
        }
        match self.active.as_mut() {
            Some(ActiveDelivery::Sending { sequence, worker }) => {
                let sequence = *sequence;
                let outcome = worker.await.unwrap_or(DeliveryOutcome::Uncertain);
                self.active = Some(ActiveDelivery::Observed { sequence, outcome });
            }
            Some(ActiveDelivery::Observed { .. }) => {}
            Some(ActiveDelivery::Waking { worker }) => {
                let _ = worker.await;
                self.active = None;
            }
            None => std::future::pending().await,
        }
    }

    /// Commit returned evidence before authorizing any later event in the retained order.
    fn advance(
        &mut self,
        publications: &SessionPublications,
        transport: Option<&MessageSender>,
    ) -> Result<Option<PublicationProgress>, PublicationError> {
        match &self.active {
            Some(ActiveDelivery::Sending { .. } | ActiveDelivery::Waking { .. }) => {
                return Ok(None);
            }
            Some(ActiveDelivery::Observed { sequence, outcome }) => {
                let sequence = *sequence;
                let outcome = *outcome;
                publications.complete_offer(sequence, outcome)?;
                self.active = None;
                publications.mark_ready();
                return Ok(Some(match outcome {
                    DeliveryOutcome::Admitted => PublicationProgress::Admitted(sequence),
                    DeliveryOutcome::Uncertain => PublicationProgress::Uncertain(sequence),
                }));
            }
            None => {}
        }
        let Some(transport) = transport else {
            return Ok(None);
        };
        if transport.is_closed() {
            return Ok(None);
        }
        let Some(publication) = publications.begin_offer()? else {
            if let Some(wake) = publications.take_wake()?
                && transport.try_send_event(&wake).is_err()
            {
                let transport = transport.clone();
                self.active = Some(ActiveDelivery::Waking {
                    worker: tokio::spawn(async move {
                        // A closed transport loses the wake; the reconnect snapshot replaces it.
                        let _ = transport.send_event(wake).await;
                    }),
                });
            }
            return Ok(None);
        };
        let transport = transport.clone();
        let sequence = publication.sequence;
        let event = { publication.event };
        self.active = Some(ActiveDelivery::Sending {
            sequence,
            worker: tokio::spawn(async move {
                match transport.send_event(event).await {
                    Ok(()) => DeliveryOutcome::Admitted,
                    Err(_) => DeliveryOutcome::Uncertain,
                }
            }),
        });
        Ok(Some(PublicationProgress::Offering(sequence)))
    }
}

impl Drop for PublicationDelivery {
    /// Stop only output forwarding at owner shutdown; its durable offer remains uncertain on recovery.
    fn drop(&mut self) {
        match &self.active {
            Some(ActiveDelivery::Sending { worker, .. }) => worker.abort(),
            Some(ActiveDelivery::Waking { worker }) => worker.abort(),
            Some(ActiveDelivery::Observed { .. }) | None => {}
        }
    }
}

/// Preserve publication-storage failures separately from transient UI-channel availability.
#[derive(Debug, thiserror::Error)]
pub(crate) enum PublicationError {
    #[error("reconnect response lease expired before confirmation")]
    ReconciliationExpired,
    #[error("publication reconciliation overlaps an active output offer")]
    DeliveryInProgress,
    #[error("publication producer identity refers to different content")]
    IdentityConflict,
    #[error("publication session does not match its owner")]
    SessionMismatch,
    #[error("publication event violates the session event contract")]
    InvalidEvent,
    #[error("publication sequence must be a positive SQLite integer")]
    InvalidSequence,
    #[error("publication sequence is exhausted")]
    SequenceExhausted,
    #[error("publication storage is unavailable")]
    Unavailable,
    #[error("publication record could not be encoded or decoded")]
    Codec(#[from] serde_json::Error),
}

impl From<PublicationError> for crate::error::HarnessError {
    fn from(error: PublicationError) -> Self {
        Self::External(Box::new(error))
    }
}

impl PublicationError {
    /// Retain valid producer work after storage uncertainty without queuing rejected identities or content.
    fn requires_recovery(&self) -> bool {
        match self {
            Self::Codec(_) | Self::Unavailable | Self::SequenceExhausted => true,
            Self::ReconciliationExpired
            | Self::DeliveryInProgress
            | Self::IdentityConflict
            | Self::SessionMismatch
            | Self::InvalidEvent
            | Self::InvalidSequence => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A lost caller cannot pin output forever, and its late token cannot release a newer lease.
    #[tokio::test(start_paused = true)]
    async fn reconnect_lease_expiration_rejects_late_confirmation() -> Result<(), PublicationError>
    {
        let publications = Arc::new(SessionPublications::new("session")?);
        publications.publish(event("retained"), None)?;
        let lease = publications.begin_reconciliation()?;
        let expiry = publications.reconciliation_expiry();
        tokio::pin!(expiry);
        assert!(futures_util::poll!(expiry.as_mut()).is_pending());
        tokio::time::advance(std::time::Duration::from_secs(31)).await;
        expiry.await;
        assert!(matches!(
            publications.confirm_reconciliation(&lease),
            Err(PublicationError::ReconciliationExpired)
        ));
        let current = publications.begin_reconciliation()?;
        drop(lease);
        assert!(matches!(
            publications.begin_reconciliation(),
            Err(PublicationError::DeliveryInProgress)
        ));
        assert!(publications.begin_offer()?.is_none());
        publications.confirm_reconciliation(&current)?;
        drop(current);
        assert!(publications.begin_offer()?.is_some());
        Ok(())
    }

    #[tokio::test]
    async fn failed_admission_record_fences_the_session_without_resending()
    -> Result<(), PublicationError> {
        let publications = &SessionPublications::new("session")?;
        let (sender, receiver) = forge_protocol::outbound::channel();
        let mut delivery = PublicationDelivery::default();
        let origin = || PublicationOrigin::Questions(1);
        let first = publications
            .publish_once(origin(), event("uncertain"), None)?
            .unwrap();
        assert!(matches!(delivery.update(publications, Some(&sender))?,
            Some(PublicationProgress::Offering(sequence)) if sequence == first.sequence()));
        drop(receiver);
        delivery.next().await;
        assert!(matches!(delivery.update(publications, Some(&sender))?,
            Some(PublicationProgress::Uncertain(sequence)) if sequence == first.sequence()));

        let (replacement, mut output) = forge_protocol::outbound::channel();
        let replay = publications
            .publish_once(origin(), event("uncertain"), Some(&replacement))?
            .unwrap();
        assert_eq!(replay.sequence(), first.sequence());
        assert_eq!(replay.state(), PublicationState::Uncertain);
        assert!(delivery.update(publications, Some(&replacement))?.is_none());
        assert!(output.try_recv().is_err());
        let later = publications
            .publish(event("after uncertainty"), None)?
            .unwrap();
        admit_next(&mut delivery, publications, &replacement, later.sequence()).await?;
        let frame = output.try_recv().unwrap();
        let sent: SessionEvent = serde_json::from_slice(frame.bytes())?;
        #[derive(Deserialize)]
        struct DeliveredMessage<'a> {
            text: &'a str,
            #[serde(rename = "_live_publication")]
            publication: LivePublication,
        }
        let delivered = sent.decode_payload::<DeliveredMessage>()?;
        assert_eq!(delivered.text, "after uncertainty");
        assert_eq!(delivered.publication.sequence, later.sequence().get());
        assert!(output.try_recv().is_err());
        Ok(())
    }

    #[test]
    fn malformed_document_wake_does_not_discard_ordered_publications()
    -> Result<(), PublicationError> {
        let publications = SessionPublications::new("session")?;
        let malformed = SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::DocumentChanged,
            serde_json::json!({"session_id": "session", "revision": "invalid"}),
        )?;
        publications.publish_batch(vec![event("first"), malformed, event("second")])?;
        for text in ["first", "second"] {
            let offered = publications.begin_offer()?.unwrap();
            assert_eq!(offered.event().decode_payload::<Message>()?.text, text);
            publications.complete_offer(offered.sequence(), DeliveryOutcome::Admitted)?;
        }
        assert!(!publications.storage_failed());
        assert!(publications.begin_offer()?.is_none());
        Ok(())
    }

    #[test]
    fn failed_batch_recovers_original_order_and_later_producer_identity()
    -> Result<(), PublicationError> {
        let publications = &SessionPublications::new("session")?;
        let mut foreign = event("second");
        foreign.session_id = "other-session".into();
        assert!(matches!(
            publications.publish_batch(vec![event("first"), foreign]),
            Err(PublicationError::SessionMismatch)
        ));
        assert_eq!(publications.live_boundary().sequence, 0);
        assert!(publications.begin_offer()?.is_none());
        assert!(!publications.has_recovery());

        publications.publish_batch(vec![event("first"), event("second")])?;
        let origin = || PublicationOrigin::Questions(2);
        let later = publications
            .publish_once(origin(), event("third"), None)?
            .unwrap();
        let replay = publications
            .publish_once(origin(), event("third"), None)?
            .unwrap();
        assert_eq!(later.sequence(), replay.sequence());
        for (sequence, text) in [(1, "first"), (2, "second"), (3, "third")] {
            let offered = publications.begin_offer()?.unwrap();
            assert_eq!(offered.sequence().get(), sequence);
            assert_eq!(offered.event().decode_payload::<Message>()?.text, text);
            publications.complete_offer(offered.sequence(), DeliveryOutcome::Admitted)?;
        }
        assert!(publications.begin_offer()?.is_none());
        Ok(())
    }

    /// Document wakes merge in memory, never reach SQLite, and never pass a sequenced event.
    #[tokio::test(start_paused = true)]
    async fn document_wakes_merge_outside_the_outbox_behind_sequenced_events()
    -> Result<(), PublicationError> {
        let publications = Arc::new(SessionPublications::new("session")?);
        let (sender, mut receiver) = forge_protocol::outbound::channel();
        let mut delivery = PublicationDelivery::default();
        let mut presentation =
            crate::session::presentation::session::SessionPresentation::new("session".into());
        let mut received = move || {
            let frame = receiver.try_recv().ok()?;
            serde_json::from_slice::<SessionEvent>(frame.bytes()).ok()
        };

        // A sequenced row with no transport stays pending, so the wakes wait behind it.
        let first = publications.publish(event("first"), None)?.unwrap();
        assert_eq!(first.sequence().get(), 1);
        let status = SessionPhase::Idle;
        assert!(
            publications
                .publish(wake(7, Some(status.clone())), Some(&sender))?
                .is_none()
        );
        let deadline = publications.document_deadline().unwrap();
        tokio::time::advance(std::time::Duration::from_millis(32)).await;
        publications.publish_batch(vec![wake(9, None)])?;
        assert_eq!(publications.document_deadline(), Some(deadline));
        publications.publish_batch(vec![wake(
            6,
            Some(SessionPhase::AwaitingInput {
                owner: crate::session::state::ElicitationOwner::Interaction,
                plan_id: None,
                exchange_id: Some("exchange".into()),
            }),
        )])?;
        assert!(received().is_none());

        admit_next(&mut delivery, &publications, &sender, first.sequence()).await?;
        assert_eq!(
            received().unwrap().decode_payload::<Message>()?.text,
            "first"
        );
        publications
            .flush_document(&mut presentation, false)
            .unwrap();
        delivery.update(&publications, Some(&sender))?;
        assert!(received().is_none());
        tokio::time::advance(std::time::Duration::from_millis(32)).await;
        publications
            .flush_document(&mut presentation, false)
            .unwrap();
        delivery.update(&publications, Some(&sender))?;
        let merged = received().unwrap();
        assert_eq!(merged.event, "document_changed");
        #[derive(Deserialize)]
        struct WakeStamps {
            #[serde(rename = "_publication", default, deserialize_with = "present")]
            publication: bool,
            #[serde(rename = "_live_publication", default, deserialize_with = "present")]
            live: bool,
        }
        fn present<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
            serde::de::IgnoredAny::deserialize(input).map(|_| true)
        }
        let stamps = merged.decode_payload::<WakeStamps>()?;
        assert!(!stamps.publication && !stamps.live);
        let change = merged.decode_payload::<DocumentChange>()?;
        assert_eq!(change.revision, 9);
        assert_eq!(change.status_revision, Some(7));
        assert_eq!(change.status, Some(status));

        // Deliver a later wake while the live queue is drained.
        publications.publish(wake(10, None), Some(&sender))?;
        {
            publications
                .flush_document(&mut presentation, true)
                .unwrap();
            assert!(publications.document_deadline().is_none());
            delivery.update(&publications, Some(&sender))?;
            assert_eq!(
                received()
                    .unwrap()
                    .decode_payload::<DocumentChange>()?
                    .revision,
                10
            );
        }
        let second = publications
            .publish(event("second"), Some(&sender))?
            .unwrap();
        assert_eq!(second.sequence().get(), 2);
        {
            admit_next(&mut delivery, &publications, &sender, second.sequence()).await?;
        }
        assert_eq!(
            received().unwrap().decode_payload::<Message>()?.text,
            "second"
        );
        publications.publish(wake(11, None), None)?;
        let handoff = publications
            .publish(
                wake(
                    12,
                    Some(SessionPhase::Working {
                        activity: crate::session::state_machine::WorkflowActivity::HandingOff,
                        duration_ms: 0,
                        started_at_ms: None,
                        reasoning_summary: None,
                        running_tool: None,
                        execution: None,
                    }),
                ),
                None,
            )?
            .unwrap();
        assert!(delivery.update(&publications, Some(&sender))?.is_none());
        assert!(received().is_none());
        publications
            .flush_document(&mut presentation, false)
            .unwrap();
        assert!(publications.document_deadline().is_none());
        admit_next(&mut delivery, &publications, &sender, handoff.sequence()).await?;
        assert_eq!(
            received()
                .unwrap()
                .decode_payload::<DocumentChange>()?
                .revision,
            12
        );
        assert!(received().is_none());
        Ok(())
    }

    #[test]
    fn document_change_overlay_clears_active_check_and_stamps_owner_epoch()
    -> Result<(), PublicationError> {
        let publications = SessionPublications::new("session")?;
        let mut presentation =
            crate::session::presentation::session::SessionPresentation::new("session".into());
        let started = SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::DocumentChanged,
            DocumentChange {
                session_id: "session".into(),
                revision: 3,
                status: Some(SessionPhase::Idle),
                status_revision: None,
                checks_running: Some(true),
                active_check_run: Some(Some("check-1".into())),
                owner_epoch: None,
            },
        )?;
        let cleared = SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::DocumentChanged,
            DocumentChange {
                session_id: "session".into(),
                revision: 4,
                status: Some(SessionPhase::Idle),
                status_revision: None,
                checks_running: Some(false),
                active_check_run: Some(None),
                owner_epoch: None,
            },
        )?;
        publications.publish_batch(vec![started, cleared])?;
        publications
            .flush_document(&mut presentation, true)
            .unwrap();
        assert!(publications.begin_offer()?.is_none());
        let delivered = publications.take_wake()?.expect("ready wake");
        let change: DocumentChange = delivered.decode_payload()?;
        assert_eq!(change.revision, 4);
        assert_eq!(change.status_revision, Some(4));
        assert_eq!(change.checks_running, Some(false));
        assert_eq!(change.active_check_run, Some(None));
        assert_eq!(change.owner_epoch, Some(publications.live_epoch));
        Ok(())
    }

    async fn admit_next(
        delivery: &mut PublicationDelivery,
        publications: &SessionPublications,
        transport: &MessageSender,
        sequence: PublicationSequence,
    ) -> Result<(), PublicationError> {
        assert!(matches!(delivery.update(publications, Some(transport))?,
            Some(PublicationProgress::Offering(offered)) if offered == sequence));
        delivery.next().await;
        assert!(matches!(delivery.update(publications, Some(transport))?,
            Some(PublicationProgress::Admitted(admitted)) if admitted == sequence));
        Ok(())
    }

    use crate::session::state_machine::SessionPhase;

    #[derive(serde::Serialize)]
    struct Wake {
        session_id: &'static str,
        revision: u64,
        #[serde(skip_serializing_if = "Option::is_none")]
        status: Option<SessionPhase>,
    }

    #[derive(serde::Deserialize, serde::Serialize)]
    struct Message<'a> {
        text: &'a str,
    }

    /// Create a document notification for the test session.
    fn wake(revision: u64, status: Option<SessionPhase>) -> SessionEvent {
        SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::DocumentChanged,
            Wake {
                session_id: "session",
                revision,
                status,
            },
        )
        .unwrap()
    }

    /// Create valid transport content whose exact order and body survive retention.
    fn event(text: &str) -> SessionEvent {
        SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::ExchangeUpdated,
            Message { text },
        )
        .unwrap()
    }
}
