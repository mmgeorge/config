use std::collections::{HashMap, VecDeque};
use std::sync::{Arc, Mutex};

use crate::error::{Context, Result};
use tokio::sync::Notify;

#[derive(Clone, Copy, Eq, PartialEq)]
struct TicketNumber(u64);

#[derive(Default)]
struct QueueState {
    last_ticket: u64,
    tickets_by_session: HashMap<String, VecDeque<TicketNumber>>,
}

/// Preserves mutation arrival order without serializing request execution or unrelated reads.
#[derive(Default)]
pub(super) struct RequestQueue {
    state: Mutex<QueueState>,
    changed: Notify,
}

/// Release the request’s place in the session queue when dropped.
pub(super) struct RequestTicket {
    owner: Arc<RequestQueue>,
    session_id: String,
    number: TicketNumber,
}

impl RequestQueue {
    /// Reserve a place for a request that changes this session.
    pub(super) fn reserve(self: &Arc<Self>, session_id: &str) -> Result<RequestTicket> {
        let mut state = self.state.lock().expect("request queue poisoned");
        state.last_ticket = state
            .last_ticket
            .checked_add(1)
            .context("request ticket exhausted")?;
        let number = TicketNumber(state.last_ticket);
        state
            .tickets_by_session
            .entry(session_id.to_owned())
            .or_default()
            .push_back(number);
        Ok(RequestTicket {
            owner: Arc::clone(self),
            session_id: session_id.to_owned(),
            number,
        })
    }
}

impl RequestTicket {
    /// Wait for earlier requests on this session to be admitted.
    pub(super) async fn wait(&self) {
        loop {
            let changed = self.owner.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            let first = self
                .owner
                .state
                .lock()
                .expect("request queue poisoned")
                .tickets_by_session
                .get(&self.session_id)
                .and_then(|queue| queue.front().copied());
            if first == Some(self.number) {
                return;
            }
            changed.await;
        }
    }
}

impl Drop for RequestTicket {
    fn drop(&mut self) {
        let mut state = self.owner.state.lock().expect("request queue poisoned");
        if let Some(queue) = state.tickets_by_session.get_mut(&self.session_id) {
            queue.retain(|number| *number != self.number);
            if queue.is_empty() {
                state.tickets_by_session.remove(&self.session_id);
            }
        }
        drop(state);
        self.owner.changed.notify_waiters();
    }
}
