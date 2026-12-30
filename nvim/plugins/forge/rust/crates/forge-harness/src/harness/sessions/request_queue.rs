//! Queue ordered RPCs before asynchronous session lookup and input recovery.

use {
  futures_util::{FutureExt, future::BoxFuture},
  std::{collections::HashMap, sync::{Arc, Weak}},
  tokio::sync::{Mutex, OwnedMutexGuard},
};

pub(super) type RequestTurn = BoxFuture<'static, OwnedMutexGuard<()>>;

#[derive(Default)]
pub(super) struct RequestQueue {
  sessions: SessionLocks,
}

/// Keep a lock for each session with work in flight.
#[derive(Default)]
pub(super) struct SessionLocks(std::sync::Mutex<HashMap<String, Weak<Mutex<()>>>>);

impl SessionLocks {
  pub(super) fn for_session(&self, id: &str) -> Arc<Mutex<()>> {
    let mut sessions = self.0.lock().expect("session locks poisoned");
    sessions.get(id).and_then(Weak::upgrade).unwrap_or_else(|| {
      sessions.retain(|_, queue| queue.strong_count() > 0);
      let queue = Arc::new(Mutex::new(()));
      sessions.insert(id.to_owned(), Arc::downgrade(&queue));
      queue
    })
  }
}

impl RequestQueue {
  /// Reserve a FIFO turn for ordered requests with a session ID.
  pub(super) fn enqueue(&self, session_id: Option<&str>, ordered: bool) -> Option<RequestTurn> {
    session_id
      .filter(|_| ordered)
      .map(|id| self.reserve(id))
  }

  fn reserve(&self, id: &str) -> RequestTurn {
    let queue = self.sessions.for_session(id);
    // Tokio establishes FIFO order on first poll. Register now, even if the
    // reader has exhausted its cooperative budget, before tasks can race.
    let mut wait = tokio::task::unconstrained(queue.lock_owned()).boxed();
    match wait.as_mut().now_or_never() {
      Some(turn) => std::future::ready(turn).boxed(),
      None => wait,
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[tokio::test]
  async fn cancellation_preserves_request_order_without_blocking_reads_or_other_sessions() {
    let queue = RequestQueue::default();
    let first = queue.enqueue(Some("orchard"), true).unwrap();
    let cancelled = queue.enqueue(Some("orchard"), true).unwrap();
    let mut last = queue.enqueue(Some("orchard"), true).unwrap();
    assert!(last.as_mut().now_or_never().is_none());
    assert!(queue.enqueue(Some("orchard"), false).is_none());
    assert!(queue.enqueue(None, true).is_none());
    assert!(queue.enqueue(Some("pond"), true).unwrap().now_or_never().is_some());
    drop(cancelled);
    assert!(last.as_mut().now_or_never().is_none());
    drop(first);
    assert!(last.now_or_never().is_some());
  }
}
