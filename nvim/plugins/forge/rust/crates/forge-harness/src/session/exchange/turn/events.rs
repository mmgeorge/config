//! Merge a turn's own events with the session's, in the order the provider sent them.

use std::collections::VecDeque;

use super::*;
use crate::session::provider::events::HarnessEventStream;
use crate::session::provider::threads::{EventQueue, EventQueueClaim};

const LIMIT: usize = forge_protocol::MAX_PENDING_FRAMES;

pub(crate) struct TurnEvents {
    provider: HarnessEventStream,
    provider_open: bool,
    session: Arc<EventQueue>,
    session_open: bool,
    /// Read native child events in order without racing the idle session reader.
    claim: Option<EventQueueClaim>,
    pending: VecDeque<QueueItem>,
    /// The editor has not received the last events yet.
    sending: bool,
}

impl TurnEvents {
    pub(in crate::session::exchange) fn new(
        provider: HarnessEventStream,
        session: Arc<EventQueue>,
    ) -> Self {
        let claim = Some(session.claim_for_call());
        Self {
            provider,
            provider_open: true,
            session,
            session_open: true,
            claim,
            pending: VecDeque::new(),
            sending: false,
        }
    }

    pub(crate) fn push(&mut self, event: QueueItem) {
        self.pending.push_back(event);
    }

    pub(crate) fn pop(&mut self) -> Option<QueueItem> {
        self.pending.pop_front()
    }

    pub(crate) fn pending_count(&self) -> usize {
        self.pending.len()
    }

    pub(crate) fn has_pending(&self) -> bool {
        !self.pending.is_empty()
    }

    pub(crate) fn sending(&self) -> bool {
        self.sending
    }

    pub(crate) fn set_sending(&mut self, sending: bool) {
        self.sending = sending;
    }

    pub(crate) fn is_settled(&self) -> bool {
        !self.sending && self.pending.is_empty()
    }

    pub(super) fn has_room(&self) -> bool {
        !self.sending && self.pending.len() < LIMIT
    }

    /// Read what has already arrived. Keep the turn's events even if the session's queue fails.
    ///
    /// A draining turn stops reading the session's queue once that queue closes.
    pub(super) fn drain(&mut self, draining: bool) -> Result<()> {
        let mut failure = self.drain_provider().err();
        let room = LIMIT.saturating_sub(self.pending.len());
        if room == 0 || (draining && !self.session_open) {
            return failure.map_or(Ok(()), Err);
        }
        match self.session.drain_up_to(room) {
            Ok(events) => {
                if events.is_empty() && self.session.is_closed() {
                    self.close_session();
                }
                for event in events {
                    QueueItem::retain_in(&mut self.pending, event);
                }
            }
            Err(error) => {
                self.close_session();
                let error = crate::HarnessError::from(error);
                failure = Some(match failure {
                    Some(native) => {
                        native.with_secondary(error.context("session event drain failed"))
                    }
                    None => error,
                });
            }
        }
        failure.map_or(Ok(()), Err)
    }

    fn drain_provider(&mut self) -> Result<()> {
        while self.provider_open && self.pending.len() < LIMIT {
            match self.provider.try_next() {
                Ok(Some(event)) => QueueItem::retain_in(&mut self.pending, event),
                Ok(None) => break,
                Err(error) => {
                    self.provider_open = false;
                    return Err(error.into());
                }
            }
        }
        Ok(())
    }

    fn close_session(&mut self) {
        self.session_open = false;
        self.claim = None;
    }

    /// Check both queues for an event that arrived before the reply.
    ///
    /// A full window does not hold every accepted event, so a reply must wait for the rest.
    pub(super) fn receive_waiting(&mut self) -> Result<bool> {
        if let Some(event) = self.provider.try_next()? {
            self.pending.push_back(event);
            return Ok(true);
        }
        Ok(self.session.has_pending()?)
    }

    /// Poll the turn's events before its reply to preserve native event order.
    ///
    /// The turn can keep sending events after its reply, such as a background terminal exit.
    /// A reply that already arrived holds them until the session's earlier events are applied.
    pub(super) async fn next(
        &mut self,
        state: &mut PromptState,
        replied: bool,
    ) -> Result<ExchangeEvent> {
        if !self.has_room() {
            return std::future::pending().await;
        }
        loop {
            tokio::select! {
                biased;
                event = self.provider.recv(), if !replied && self.provider_open => match event? {
                    Some(event) => return Ok(ExchangeEvent::ProviderEvent(event)),
                    None => self.provider_open = false,
                },
                result = state.join(), if !replied => return result,
                // A drained queue that closed stays ready and would wake the session forever.
                ready = self.session.notified(), if self.session_open => {
                    ready?;
                    return Ok(ExchangeEvent::EventsReady);
                }
                else => std::future::pending::<()>().await,
            }
        }
    }

    /// Read a failed turn's last events until its sources close.
    pub(super) async fn next_remaining(&mut self) -> Result<ExchangeEvent> {
        loop {
            // Let the editor's acknowledgment run first. Polling an already closed
            // provider stream during the write would starve the writer.
            if !self.sending && !self.pending.is_empty() {
                return Ok(ExchangeEvent::EventsReady);
            }
            let has_room = self.has_room();
            tokio::select! {
                event = self.provider.recv(), if self.provider_open && has_room => match event {
                    Ok(Some(event)) => return Ok(ExchangeEvent::ProviderEvent(event)),
                    Ok(None) => self.provider_open = false,
                    Err(error) => {
                        self.provider_open = false;
                        return Ok(ExchangeEvent::JobFailed(error.into()));
                    }
                },
                ready = self.session.notified(), if self.session_open && has_room => match ready {
                    Ok(()) => return Ok(ExchangeEvent::EventsReady),
                    Err(_) => self.close_session(),
                },
                else => std::future::pending::<()>().await,
            }
        }
    }

    /// Take every event after Stop, and let the idle session read its queue again.
    pub(in crate::session) fn take_all(&mut self) -> Result<Vec<Result<QueueItem>>> {
        self.claim = None;
        let session = self.session.drain()?;
        let mut events: Vec<_> = self.pending.drain(..).map(Ok).collect();
        while let Some(event) = self.provider.try_next().transpose() {
            events.push(event.map_err(Into::into));
        }
        events.extend(session.into_iter().map(Ok));
        Ok(events)
    }
}
