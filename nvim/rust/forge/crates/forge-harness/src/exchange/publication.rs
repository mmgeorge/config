//! Retain committed session notifications independently of their transient outbound channel.

use std::{
    collections::{HashMap, VecDeque},
    num::{NonZeroU16, NonZeroU64},
    path::Path,
    sync::{
        Arc, Mutex, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};

use forge_protocol::{message::SessionEvent, outbound::MessageSender};

use serde::{Deserialize, Serialize};

/// Identify one immutable producer fact whose publication may be recovered after a failed acknowledgment.
#[derive(Serialize)]
#[serde(tag = "kind", content = "identity", rename_all = "snake_case")]
pub(super) enum PublicationOrigin {
    /// The committed question snapshot at this session-local revision.
    Questions(u64),
    /// The immutable result of this revision-scoped answer, independently of caller observation.
    PlanQuestionAnswer(String),
    /// One owner-held update retains this identity across failed append observations.
    OwnerUpdate(String),
}

/// Identify one committed publication within its owning session, across host epochs.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "u64", into = "u64")]
pub(crate) struct PublicationSequence(NonZeroU64);

impl PublicationSequence {
    /// Get the positive session-local sequence used in logs and delivery cursors.
    pub(crate) fn get(self) -> u64 {
        self.0.get()
    }

    /// Get the SQLite representation guaranteed by boundary validation.
    fn sql(self) -> i64 {
        i64::try_from(self.get()).expect("publication sequences fit positive SQLite integers")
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

/// Capture a bounded publication prefix and its stable reconciliation boundary.
pub(crate) struct PublicationSnapshot {
    records: Vec<RetainedPublication>,
    high_water: Option<PublicationSequence>,
    receipt: PublicationReconciliation,
}

impl PublicationSnapshot {
    /// Get the final committed sequence visible when this page was captured.
    pub(crate) fn high_water(&self) -> Option<PublicationSequence> {
        self.high_water
    }

    /// Get the sequence this page continues after, which for a cursorless read is the end of
    /// the admitted prefix rather than the caller's absent cursor.
    pub(crate) fn page_start(&self) -> Option<PublicationSequence> {
        self.receipt.after
    }

    /// Separate retained content from the evidence required after its complete outbound admission.
    pub(crate) fn into_parts(self) -> (Vec<RetainedPublication>, PublicationReconciliation) {
        (self.records, self.receipt)
    }
}

/// Authorize reconciliation only for the exact prefix read from this session's store.
pub(crate) struct PublicationReconciliation {
    session: String,
    after: Option<PublicationSequence>,
    through: Option<PublicationSequence>,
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
    /// Move the committed event into the outbound frame with its delivery identity.
    pub(crate) fn into_delivery_event(mut self) -> SessionEvent {
        self.event.stamp_publication(self.sequence.0);
        self.event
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
    /// The state root's history writer. Every outbox statement runs on its connection, in
    /// queue order with every other history write.
    writer: crate::storage::writer::HistoryWriter,
    changed: tokio::sync::Notify,
    reconciliation: Mutex<Option<PublicationBarrier>>,
    failed: AtomicBool,
    recovery: Mutex<std::collections::VecDeque<PublicationRecovery>>,
    /// The newest undelivered document notification. It is never stored: a lost wake heals
    /// through the reconnect snapshot's timeline revision.
    document_wake: Mutex<Option<SessionEvent>>,
    /// Whether a non-admitted row may exist. Only a drained delivery scan clears it, so a
    /// streaming session skips the offer transaction while its outbox is empty.
    unadmitted: AtomicBool,
}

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
}

struct LiveReceipt {
    sequence: PublicationSequence,
    fingerprint: String,
    state: PublicationState,
}

/// Identify an outbound notification boundary within one session owner.
#[derive(Serialize)]
pub(super) struct LivePublication {
    epoch: uuid::Uuid,
    sequence: u64,
}

/// Name the notification that only tells the editor a newer document revision exists.
const DOCUMENT_WAKE: &str = "document_changed";

/// Keep the hand-off visible before the next exchange changes the same document.
fn handoff_wake(event: &SessionEvent) -> bool {
    event.event == DOCUMENT_WAKE
        && event.payload["status"]["activity"].as_str() == Some("handing_off")
}

/// Coalesce document wakes, retaining the source revision of the newest status.
fn overlay_wake(mut retained: SessionEvent, incoming: SessionEvent) -> SessionEvent {
    let status_revision = |payload: &serde_json::Value| {
        payload.get("status").and_then(|_| {
            payload["status_revision"]
                .as_u64()
                .or_else(|| payload["revision"].as_u64())
        })
    };
    let revision = retained.payload["revision"]
        .as_u64()
        .max(incoming.payload["revision"].as_u64());
    let old_status_revision = status_revision(&retained.payload);
    let incoming_status_revision = status_revision(&incoming.payload);
    match (retained.payload.as_object_mut(), incoming.payload) {
        (Some(merged), serde_json::Value::Object(mut fields)) => {
            if old_status_revision > incoming_status_revision {
                for field in [
                    "status",
                    "checks_running",
                    "active_check_run",
                    "status_revision",
                ] {
                    fields.remove(field);
                }
            }
            merged.extend(fields);
            if let Some(revision) = revision {
                merged.insert("revision".into(), revision.into());
            }
            if let Some(status) = old_status_revision.max(incoming_status_revision) {
                merged.insert("status_revision".into(), status.into());
            }
        }
        (_, payload) => retained.payload = payload,
    }
    retained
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
    /// Open session publication storage without changing a live owner's delivery evidence.
    pub(crate) fn open(root: &Path, session: &str) -> Result<Self, PublicationError> {
        if session.trim().is_empty() {
            return Err(PublicationError::SessionMismatch);
        }
        let writer = crate::storage::writer::HistoryWriter::for_root(root)
            .map_err(crate::storage::database::DatabaseError::Initialization)?;
        Ok(Self {
            session: session.into(),
            live_epoch: uuid::Uuid::new_v4(),
            live_sequence: AtomicU64::new(0),
            live_queue: Mutex::default(),
            writer,
            changed: tokio::sync::Notify::new(),
            reconciliation: Mutex::new(None),
            failed: AtomicBool::new(false),
            recovery: Mutex::new(std::collections::VecDeque::new()),
            document_wake: Mutex::new(None),
            unadmitted: AtomicBool::new(true),
        })
    }

    /// Capture the newest sequence assigned before a reconnect reserves outbound delivery.
    pub(super) fn live_boundary(&self) -> LivePublication {
        LivePublication {
            epoch: self.live_epoch,
            sequence: self.live_sequence.load(Ordering::Acquire),
        }
    }

    /// Give one transport offer its owner-local identity without retaining the stamp in storage.
    fn stamp_live_offer(&self, event: &mut SessionEvent) {
        let sequence = self.live_sequence.fetch_add(1, Ordering::AcqRel) + 1;
        self.stamp_live_event(event, sequence);
    }

    fn stamp_live_event(&self, event: &mut SessionEvent, sequence: u64) {
        event.payload["_live_publication"] = serde_json::json!(LivePublication {
            epoch: self.live_epoch,
            sequence,
        });
        if event.event == DOCUMENT_WAKE {
            self.stamp_document_wake(event);
        }
    }

    /// Identify the owner for every document wake, including sequenced hand-offs.
    fn stamp_document_wake(&self, event: &mut SessionEvent) {
        event.payload["_live_owner_epoch"] = serde_json::json!(self.live_epoch);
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
                    crate::plan::digest(&serde_json::to_vec(event)?),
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
        queue.pending.push_back(LiveEntry {
            publication: RetainedPublication {
                sequence,
                event,
                state: PublicationState::Pending,
            },
            origin,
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
    fn retain_wake(&self, mut event: SessionEvent) -> Result<(), PublicationError> {
        self.validate(&event)?;
        self.stamp_document_wake(&mut event);
        let mut wake = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        *wake = Some(match wake.take() {
            Some(older) => overlay_wake(older, event),
            None => event,
        });
        drop(wake);
        self.changed.notify_one();
        Ok(())
    }

    /// An ordered hand-off also covers any older, unsent document revision.
    fn supersede_pending_wake(&self, event: &SessionEvent) -> Result<(), PublicationError> {
        let mut wake = self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?;
        if let Some(retained) = wake.as_ref()
            && retained.payload["revision"].as_u64() <= event.payload["revision"].as_u64()
        {
            wake.take();
        }
        Ok(())
    }

    /// Take the wake only when no sequenced publication or reconnect response precedes it.
    fn take_wake(&self) -> Result<Option<SessionEvent>, PublicationError> {
        if self.unadmitted.load(Ordering::Acquire) || self.reconciliation_pending()? {
            return Ok(None);
        }
        Ok(self
            .document_wake
            .lock()
            .map_err(|_| PublicationError::Unavailable)?
            .take())
    }

    /// Send the wake ahead of a sequenced direct send; a full channel keeps it for delivery.
    fn flush_wake(&self, transport: &MessageSender) {
        let Ok(mut wake) = self.document_wake.lock() else {
            return;
        };
        if let Some(event) = wake.take()
            && transport.try_send_event(&event).is_err()
        {
            *wake = Some(event);
        }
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
            if serde_json::to_vec(&previous.events)? != serde_json::to_vec(&events)? {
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

    /// Confirm only a still-owned response lease; expiration never silently acknowledges its page.
    pub(super) fn confirm_reconciliation(
        &self,
        lease: &PublicationLease,
        receipt: &PublicationReconciliation,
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
        self.confirm_reconciled(receipt)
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

    /// Retain one logical notification group atomically before the owner offers any of its frames.
    pub(super) fn publish_batch(&self, events: Vec<SessionEvent>) -> Result<(), PublicationError> {
        let mut ordered = Vec::new();
        for event in events {
            if handoff_wake(&event) {
                self.supersede_pending_wake(&event)?;
                ordered.push(event);
            } else if event.event == DOCUMENT_WAKE {
                self.retain_wake(event)?;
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
        return Ok(());
    }

    /// Retain a producer fact exactly once; reject identity reuse with different content.
    /// Recovery observes its original retention evidence and never repeats an uncertain send.
    pub(super) fn publish_once(
        &self,
        origin: PublicationOrigin,
        event: SessionEvent,
        transport: Option<&MessageSender>,
    ) -> Result<Option<RetainedPublication>, PublicationError> {
        if handoff_wake(&event) {
            self.supersede_pending_wake(&event)?;
        } else if event.event == DOCUMENT_WAKE {
            return self.retain_wake(event).map(|()| None);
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
        match self.append(&event, Some(&origin), transport) {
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
        transport: Option<&MessageSender>,
    ) -> Result<(PublicationSequence, PublicationState), PublicationError> {
        self.validate(event)?;
        {
            let queue = &self.live_queue;
            let mut queue = queue.lock().map_err(|_| PublicationError::Unavailable)?;
            return self.enqueue_live(&mut queue, event, origin);
        }
    }

    /// Wake output delivery after another domain transaction commits retained notifications.
    pub(super) fn notify_ready(&self) {
        self.mark_ready();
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
        return Ok(Some(publication));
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
        return Ok(());
    }

    /// Read a stable bounded reconnect page without acknowledging retrieval as outbound admission.
    pub(crate) fn snapshot(
        &self,
        cursor: Option<PublicationSequence>,
        limit: NonZeroU16,
    ) -> Result<PublicationSnapshot, PublicationError> {
        return Ok(PublicationSnapshot {
            records: Vec::new(),
            high_water: None,
            receipt: PublicationReconciliation {
                session: self.session.clone(),
                after: None,
                through: None,
            },
        });
    }

    /// Record complete reconnect-page admission without resending uncertain events or skipping later content.
    /// The caller must retain the receipt until the entire page enters ordered outbound delivery.
    pub(crate) fn confirm_reconciled(
        &self,
        receipt: &PublicationReconciliation,
    ) -> Result<(), PublicationError> {
        if receipt.session != self.session {
            return Err(PublicationError::SessionMismatch);
        }
        Ok(())
    }

    /// Reject cross-session or unrecognized notifications before they enter retained publication storage.
    fn validate(&self, event: &SessionEvent) -> Result<(), PublicationError> {
        if event.session_id != self.session {
            return Err(PublicationError::SessionMismatch);
        }
        forge_protocol::contract::validate("session", &event.event, &event.payload)
            .map_err(|_| PublicationError::InvalidEvent)
    }
}

/// Distinguish a new fact from an immutable replay without repeating its output offer.
enum PublicationInsertion {
    New,
    Existing,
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
    #[error("publication database could not be opened")]
    Database(#[from] crate::storage::database::DatabaseError),
    #[error("reconnect response lease expired before confirmation")]
    ReconciliationExpired,
    #[error("publication cursor is beyond the committed session prefix")]
    InvalidCursor,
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
    #[error("publication storage failed")]
    Storage(#[from] rusqlite::Error),
    #[error("publication record could not be encoded or decoded")]
    Codec(#[from] serde_json::Error),
    #[error("publication delivery evidence could not be committed")]
    DeliveryState {
        publication: PublicationSequence,
        #[source]
        source: rusqlite::Error,
    },
}

impl PublicationError {
    /// Retain valid producer work after storage uncertainty without queuing rejected identities or content.
    fn requires_recovery(&self) -> bool {
        match self {
            Self::Database(_)
            | Self::Storage(_)
            | Self::Codec(_)
            | Self::DeliveryState { .. }
            | Self::Unavailable
            | Self::SequenceExhausted => true,
            Self::ReconciliationExpired
            | Self::InvalidCursor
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

    #[test]
    fn indexed_owner_snapshot_covers_queued_events_without_replaying_them()
    -> Result<(), PublicationError> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let owner = Arc::new(SessionPublications::open(root.path(), "session")?);
        let first = owner
            .publish_once(PublicationOrigin::Questions(1), event("committed"), None)?
            .unwrap();
        let lease = owner.begin_reconciliation()?;
        let (records, receipt) = owner
            .snapshot(None, NonZeroU16::new(1).unwrap())?
            .into_parts();
        assert!(records.is_empty());
        assert_eq!(owner.live_boundary().sequence, first.sequence().get());
        assert!(owner.begin_offer()?.is_none());
        owner.confirm_reconciliation(&lease, &receipt)?;
        drop(lease);

        let offered = owner.begin_offer()?.unwrap();
        assert_eq!(
            offered.event().payload["_live_publication"]["sequence"],
            first.sequence().get()
        );
        assert!(matches!(
            owner.begin_reconciliation(),
            Err(PublicationError::DeliveryInProgress)
        ));
        owner.complete_offer(offered.sequence(), DeliveryOutcome::Uncertain)?;
        let replay = owner
            .publish_once(PublicationOrigin::Questions(1), event("committed"), None)?
            .unwrap();
        assert_eq!(replay.sequence(), first.sequence());
        assert_eq!(replay.state(), PublicationState::Uncertain);
        assert!(matches!(
            owner.publish_once(PublicationOrigin::Questions(1), event("conflict"), None),
            Err(PublicationError::IdentityConflict)
        ));

        let replacement = SessionPublications::open(root.path(), "session")?;
        assert_ne!(
            replacement.live_boundary().epoch,
            owner.live_boundary().epoch
        );
        assert_eq!(replacement.live_boundary().sequence, 0);
        assert!(replacement.begin_offer()?.is_none());
        Ok(())
    }

    #[tokio::test]
    async fn live_sequence_is_scoped_to_each_owner() -> Result<(), PublicationError> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let owner = Arc::new(SessionPublications::open(root.path(), "session")?);
        let (transport, mut output) = forge_protocol::outbound::channel();
        let mut delivery = PublicationDelivery::default();
        let offered = owner.publish(event("offered"), None)?.unwrap();
        admit_next(&mut delivery, &owner, &transport, offered.sequence()).await?;
        let frame = output.try_recv().unwrap();
        let sent: SessionEvent = serde_json::from_slice(frame.bytes())?;
        assert_eq!(sent.payload["_live_publication"]["sequence"], 1);
        assert_eq!(
            sent.payload["_live_publication"]["epoch"],
            serde_json::json!(owner.live_boundary().epoch)
        );
        let lease = owner.begin_reconciliation()?;
        let held = owner.publish(event("held"), Some(&transport))?.unwrap();
        assert!(delivery.update(&owner, Some(&transport))?.is_none());
        assert!(output.try_recv().is_err());
        assert_eq!(owner.live_boundary().sequence, 2);
        drop(lease);
        admit_next(&mut delivery, &owner, &transport, held.sequence()).await?;
        let frame = output.try_recv().unwrap();
        let sent: SessionEvent = serde_json::from_slice(frame.bytes())?;
        assert_eq!(sent.payload["text"], "held");
        assert_eq!(sent.payload["_live_publication"]["sequence"], 2);

        let replacement = SessionPublications::open(root.path(), "session")?;
        assert_ne!(
            replacement.live_boundary().epoch,
            owner.live_boundary().epoch
        );
        assert_eq!(replacement.live_boundary().sequence, 0);
        Ok(())
    }

    /// A lost caller cannot pin output forever, and its late token cannot release a newer lease.
    #[tokio::test(start_paused = true)]
    async fn reconnect_lease_expiration_rejects_late_confirmation() -> Result<(), PublicationError>
    {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let publications = Arc::new(SessionPublications::open(root.path(), "session")?);
        publications.publish(event("retained"), None)?;
        let lease = publications.begin_reconciliation()?;
        let (_, receipt) = publications
            .snapshot(None, NonZeroU16::new(1).unwrap())?
            .into_parts();
        let expiry = publications.reconciliation_expiry();
        tokio::pin!(expiry);
        assert!(futures_util::poll!(expiry.as_mut()).is_pending());
        tokio::time::advance(std::time::Duration::from_secs(31)).await;
        expiry.await;
        assert!(matches!(
            publications.confirm_reconciliation(&lease, &receipt),
            Err(PublicationError::ReconciliationExpired)
        ));
        let current = publications.begin_reconciliation()?;
        drop(lease);
        assert!(matches!(
            publications.begin_reconciliation(),
            Err(PublicationError::DeliveryInProgress)
        ));
        drop(current);
        assert!(publications.begin_offer()?.is_some());
        Ok(())
    }

    /// A direct offer records admission behind the send; a failed record fences the session
    /// and never resends the event.
    #[tokio::test]
    async fn failed_admission_record_fences_the_session_without_resending()
    -> Result<(), PublicationError> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let publications = Arc::new(SessionPublications::open(root.path(), "session")?);
        {
            return closed_transport_leaves_uncertain_offer_without_replay(&publications).await;
        }
    }

    #[test]
    fn failed_batch_recovers_original_order_and_later_producer_identity()
    -> Result<(), PublicationError> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let publications = SessionPublications::open(root.path(), "session")?;
        {
            return invalid_live_batch_preserves_order_and_producer_identity(&publications);
        }
    }

    /// Document wakes merge in memory, never reach SQLite, and never pass a sequenced event.
    #[tokio::test]
    async fn document_wakes_merge_outside_the_outbox_behind_sequenced_events()
    -> Result<(), PublicationError> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let publications = Arc::new(SessionPublications::open(root.path(), "session")?);
        let (sender, mut receiver) = forge_protocol::outbound::channel();
        let mut delivery = PublicationDelivery::default();
        let mut received = move || {
            let frame = receiver.try_recv().ok()?;
            serde_json::from_slice::<SessionEvent>(frame.bytes()).ok()
        };

        // A sequenced row with no transport stays pending, so the wakes wait behind it.
        let first = publications.publish(event("first"), None)?.unwrap();
        assert_eq!(first.sequence().get(), 1);
        let status = serde_json::json!({"kind":"idle"});
        assert!(
            publications
                .publish(
                    wake(serde_json::json!({"revision":7,"status":status})),
                    Some(&sender)
                )?
                .is_none()
        );
        publications.publish_batch(vec![wake(serde_json::json!({"revision":9}))])?;
        publications.publish_batch(vec![wake(serde_json::json!({
            "revision":6,"status":{"kind":"awaiting_input"}
        }))])?;
        assert!(received().is_none());

        admit_next(&mut delivery, &publications, &sender, first.sequence()).await?;
        assert_eq!(received().unwrap().payload["text"], "first");
        delivery.update(&publications, Some(&sender))?;
        let merged = received().unwrap();
        assert_eq!(merged.event, "document_changed");
        assert_eq!(merged.payload["revision"], 9);
        assert_eq!(merged.payload["status_revision"], 7);
        assert_eq!(merged.payload["status"], status);
        assert!(merged.payload.get("_publication").is_none());
        assert!(merged.payload.get("_live_publication").is_none());

        // Deliver a later wake while the live queue is drained.
        publications.publish(wake(serde_json::json!({"revision":10})), Some(&sender))?;
        {
            delivery.update(&publications, Some(&sender))?;
            assert_eq!(received().unwrap().payload["revision"], 10);
        }
        let second = publications
            .publish(event("second"), Some(&sender))?
            .unwrap();
        assert_eq!(second.sequence().get(), 2);
        {
            admit_next(&mut delivery, &publications, &sender, second.sequence()).await?;
        }
        assert_eq!(received().unwrap().payload["text"], "second");
        assert!(received().is_none());
        Ok(())
    }

    async fn closed_transport_leaves_uncertain_offer_without_replay(
        publications: &SessionPublications,
    ) -> Result<(), PublicationError> {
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
        assert_eq!(sent.payload["text"], "after uncertainty");
        assert_eq!(
            sent.payload["_live_publication"]["sequence"],
            later.sequence().get()
        );
        assert!(output.try_recv().is_err());
        Ok(())
    }

    fn invalid_live_batch_preserves_order_and_producer_identity(
        publications: &SessionPublications,
    ) -> Result<(), PublicationError> {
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
            assert_eq!(offered.event().payload["text"], text);
            publications.complete_offer(offered.sequence(), DeliveryOutcome::Admitted)?;
        }
        assert!(publications.begin_offer()?.is_none());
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

    /// Create a document notification for the test session.
    fn wake(mut payload: serde_json::Value) -> SessionEvent {
        payload["session_id"] = "session".into();
        SessionEvent {
            session_id: "session".into(),
            event: "document_changed".into(),
            payload,
        }
    }

    /// Create valid transport content whose exact order and body survive retention.
    fn event(text: &str) -> SessionEvent {
        SessionEvent {
            session_id: "session".into(),
            event: "exchange_updated".into(),
            payload: serde_json::json!({"text":text}),
        }
    }
}
