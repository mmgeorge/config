use std::collections::{HashMap, VecDeque};
use std::sync::{Arc, Mutex};

use crate::error::{Context, Result};
use tokio::sync::Notify;

#[derive(Clone, Copy, Eq, PartialEq)]
struct Ticket(u64);

#[derive(Default)]
struct QueueState {
    next_sequence: u64,
    queue_by_session: HashMap<String, VecDeque<Ticket>>,
}

/// Preserves mutation arrival order without serializing request execution or unrelated reads.
#[derive(Default)]
pub(super) struct SessionQueue {
    state: Mutex<QueueState>,
    changed: Notify,
}

pub(super) struct SessionTurn {
    owner: Arc<SessionQueue>,
    session_id: String,
    sequence: Ticket,
}

impl SessionQueue {
    pub(super) fn reserve(self: &Arc<Self>, session_id: &str) -> Result<SessionTurn> {
        let mut state = self.state.lock().expect("session queue poisoned");
        state.next_sequence = state
            .next_sequence
            .checked_add(1)
            .context("session queue ticket exhausted")?;
        let sequence = Ticket(state.next_sequence);
        state
            .queue_by_session
            .entry(session_id.to_owned())
            .or_default()
            .push_back(sequence);
        Ok(SessionTurn {
            owner: Arc::clone(self),
            session_id: session_id.to_owned(),
            sequence,
        })
    }
}

impl SessionTurn {
    pub(super) async fn wait(&self) {
        loop {
            let changed = self.owner.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            let first = self
                .owner
                .state
                .lock()
                .expect("session queue poisoned")
                .queue_by_session
                .get(&self.session_id)
                .and_then(|queue| queue.front().copied());
            if first == Some(self.sequence) {
                return;
            }
            changed.await;
        }
    }
}

impl Drop for SessionTurn {
    fn drop(&mut self) {
        let mut state = self.owner.state.lock().expect("session queue poisoned");
        if let Some(queue) = state.queue_by_session.get_mut(&self.session_id) {
            queue.retain(|sequence| *sequence != self.sequence);
            if queue.is_empty() {
                state.queue_by_session.remove(&self.session_id);
            }
        }
        drop(state);
        self.owner.changed.notify_waiters();
    }
}
