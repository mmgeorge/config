//! Assign ordered notification sequences and remember admission for keyed question updates.

use std::{
    collections::{HashMap, VecDeque},
    num::NonZeroU64,
    sync::{
        Mutex,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};

use forge_protocol::message::SessionEvent;

use super::{
    LivePublication, PublicationError, PublicationOrigin, PublicationSequence, PublicationState,
    document::{DOCUMENT_WAKE, DocumentNotifications},
    sender::SendOutcome,
};

/// Track the unsent frames and the one sequenced frame that may have entered transport.
#[derive(Default)]
pub(super) struct PublicationQueue {
    frames: Mutex<Frames>,
    sequence: AtomicU64,
    may_have_pending: AtomicBool,
}

impl PublicationQueue {
    /// Get the latest assigned sequence for a reconnect snapshot.
    pub(super) fn sequence(&self) -> u64 {
        self.sequence.load(Ordering::Acquire)
    }

    /// Get whether a frame may be waiting without locking the queue when it is drained.
    pub(super) fn may_have_pending(&self) -> bool {
        self.may_have_pending.load(Ordering::Acquire)
    }

    /// Check whether a sequenced send is in flight before pausing output for reconnect.
    pub(super) fn is_sending(&self) -> Result<bool, PublicationError> {
        self.frames.lock()
            .map(|frames| frames.sending.is_some())
            .map_err(|_| PublicationError::Unavailable)
    }

    /// Queue an event, or reuse a question receipt when its content matches.
    pub(super) fn push(
        &self,
        epoch: uuid::Uuid,
        event: &SessionEvent,
        origin: Option<&PublicationOrigin>,
    ) -> Result<(PublicationSequence, PublicationState), PublicationError> {
        let receipt = origin
            .filter(|origin| !matches!(origin, PublicationOrigin::DeferredUpdate(_)))
            .map(|origin| forge_plan::digest_serialized(event).map(|fingerprint| (origin, fingerprint)))
            .transpose()?;
        let mut frames = self.frames.lock().map_err(|_| PublicationError::Unavailable)?;
        if let Some((origin, fingerprint)) = &receipt
            && let Some(previous) = frames.receipts.get(*origin)
        {
            if previous.fingerprint != *fingerprint {
                return Err(PublicationError::IdentityConflict);
            }
            return Ok((previous.sequence, previous.state));
        }
        let sequence = self.reserve(1)?;
        frames.push(epoch, event.clone(), sequence, receipt);
        self.record_sequence(sequence);
        Ok((sequence, PublicationState::Pending))
    }

    /// Drain a group only after reserving all its sequences, keeping it intact for retries.
    pub(super) fn push_batch(
        &self,
        epoch: uuid::Uuid,
        events: &mut Vec<SessionEvent>,
    ) -> Result<(), PublicationError> {
        if events.is_empty() {
            return Ok(());
        }
        let count = u64::try_from(events.len()).map_err(|_| PublicationError::SequenceExhausted)?;
        let mut frames = self.frames.lock().map_err(|_| PublicationError::Unavailable)?;
        let last = self.reserve(count)?;
        let sequences = last.get() - count + 1..=last.get();
        for (event, sequence) in events.drain(..).zip(sequences) {
            let sequence = PublicationSequence(NonZeroU64::new(sequence).expect("reserved sequence is positive"));
            frames.push(epoch, event, sequence, None);
        }
        self.record_sequence(last);
        Ok(())
    }

    /// Move the oldest frame to its sender after any required transcript flush.
    pub(super) fn begin_offer(
        &self,
        documents: &DocumentNotifications,
    ) -> Result<Option<(PublicationSequence, SessionEvent)>, PublicationError> {
        let mut frames = self.frames.lock().map_err(|_| PublicationError::Unavailable)?;
        if frames.sending.is_some() {
            return Ok(None);
        }
        let Some(first) = frames.pending.front() else {
            self.may_have_pending.store(false, Ordering::Release);
            return Ok(None);
        };
        if first.event.event == DOCUMENT_WAKE && documents.handoff_needs_flush()? {
            return Ok(None);
        }
        let frame = frames.pending.pop_front().expect("front was checked");
        frames.update_receipt(frame.origin.as_ref(), PublicationState::Offering);
        frames.sending = Some((frame.sequence, frame.origin));
        Ok(Some((frame.sequence, frame.event)))
    }

    /// Record the send result without retaining a frame that may have entered transport.
    pub(super) fn complete_offer(
        &self,
        sequence: PublicationSequence,
        outcome: SendOutcome,
    ) -> Result<(), PublicationError> {
        let mut frames = self.frames.lock().map_err(|_| PublicationError::Unavailable)?;
        if frames.sending.as_ref().map(|(sending, _)| *sending) != Some(sequence) {
            return Err(PublicationError::Unavailable);
        }
        let (_, origin) = frames.sending.take().expect("sequence was checked");
        let state = match outcome {
            SendOutcome::Admitted => PublicationState::Admitted,
            SendOutcome::Uncertain => PublicationState::Uncertain,
        };
        frames.update_receipt(origin.as_ref(), state);
        Ok(())
    }

    fn reserve(&self, count: u64) -> Result<PublicationSequence, PublicationError> {
        let last = self.sequence.load(Ordering::Relaxed)
            .checked_add(count).ok_or(PublicationError::SequenceExhausted)?;
        PublicationSequence::try_from(last)
    }

    fn record_sequence(&self, sequence: PublicationSequence) {
        self.sequence.store(sequence.get(), Ordering::Release);
        self.may_have_pending.store(true, Ordering::Release);
    }
}

#[derive(Default)]
struct Frames {
    pending: VecDeque<PendingFrame>,
    sending: Option<(PublicationSequence, Option<PublicationOrigin>)>,
    receipts: HashMap<PublicationOrigin, Receipt>,
}

impl Frames {
    fn push(
        &mut self,
        epoch: uuid::Uuid,
        mut event: SessionEvent,
        sequence: PublicationSequence,
        receipt: Option<(&PublicationOrigin, String)>,
    ) {
        event.stamp_live_publication(LivePublication { epoch, sequence: sequence.get() })
            .expect("publication is serializable");
        if event.event == DOCUMENT_WAKE {
            event.stamp_live_epoch(epoch).expect("epoch is serializable");
        }
        let origin = receipt.map(|(origin, fingerprint)| {
            self.receipts.insert(origin.clone(), Receipt {
                sequence,
                fingerprint,
                state: PublicationState::Pending,
            });
            origin.clone()
        });
        self.pending.push_back(PendingFrame { sequence, event, origin });
    }

    fn update_receipt(&mut self, origin: Option<&PublicationOrigin>, state: PublicationState) {
        if let Some(origin) = origin {
            self.receipts.get_mut(origin).expect("receipt was recorded with the frame").state = state;
        }
    }
}

struct PendingFrame {
    sequence: PublicationSequence,
    event: SessionEvent,
    origin: Option<PublicationOrigin>,
}

struct Receipt {
    sequence: PublicationSequence,
    fingerprint: String,
    state: PublicationState,
}
