//! Queue ordered RPCs before asynchronous session lookup and input recovery.

use {
  crate::protocol::RuntimeMethod,
  forge_protocol::message::Request,
  futures_util::{FutureExt, future::BoxFuture},
  std::{collections::HashMap, sync::{Arc, Weak}},
  tokio::sync::{Mutex, OwnedMutexGuard},
};

/// A decoded request whose place in the session queue survives task scheduling.
pub struct QueuedRequest {
  pub(super) session_id: Option<String>,
  pub(super) method: RuntimeMethod,
  pub(super) request: Request,
  pub(super) turn: Option<BoxFuture<'static, OwnedMutexGuard<()>>>,
}

#[derive(Default)]
pub(super) struct RequestQueue {
  sessions: std::sync::Mutex<HashMap<String, Weak<Mutex<()>>>>,
}

impl RequestQueue {
  pub(super) fn enqueue(
    &self,
    session_id: Option<String>,
    method: RuntimeMethod,
    request: Request,
  ) -> QueuedRequest {
    let turn = session_id.as_deref()
      .filter(|_| forge_protocol::contract::method_policy(&request.method).is_some_and(|p| p.ordered))
      .map(|id| self.reserve(id));
    QueuedRequest { session_id, method, request, turn }
  }

  fn reserve(&self, id: &str) -> BoxFuture<'static, OwnedMutexGuard<()>> {
    let mut sessions = self.sessions.lock().expect("session request queue");
    let queue = sessions.get(id).and_then(Weak::upgrade).unwrap_or_else(|| {
      sessions.retain(|_, queue| queue.strong_count() > 0);
      let queue = Arc::new(Mutex::new(()));
      sessions.insert(id.to_owned(), Arc::downgrade(&queue));
      queue
    });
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
    let enqueue = |id, session: &str, method: &str| {
      queue.enqueue(
        Some(session.to_owned()),
        RuntimeMethod::decode(method).unwrap(),
        Request::new(id, method, ()).unwrap(),
      ).turn
    };
    let first = enqueue(1, "orchard", "session.active.question.answer").unwrap();
    let cancelled = enqueue(2, "orchard", "session.active.command.apply").unwrap();
    let mut last = enqueue(3, "orchard", "session.active.command.apply").unwrap();
    assert!(last.as_mut().now_or_never().is_none());
    assert!(enqueue(4, "orchard", "session.active.input.get").is_none());
    assert!(enqueue(5, "pond", "session.active.command.apply").unwrap().now_or_never().is_some());
    drop(cancelled);
    assert!(last.as_mut().now_or_never().is_none());
    drop(first);
    assert!(last.now_or_never().is_some());
  }
}
