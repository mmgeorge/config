//! Keep requests that change a session in arrival order until each reaches the session queue.

use std::{cell::Cell, collections::HashMap, future::Future};
use tokio::sync::oneshot;

tokio::task_local! {
    static TICKET: Cell<Option<Ticket>>;
}

/// Resolves when a request is queued. A request that never started passes on its predecessor.
struct Completion(oneshot::Receiver<Option<Completion>>);

/// Latest ordered request for each session, owned by the connection reader.
#[derive(Default)]
pub struct SessionOrder {
    last_by_session: HashMap<String, Completion>,
}

impl SessionOrder {
    /// Place a request behind every earlier one for the same session.
    pub fn ticket(&mut self, session_id: &str) -> Ticket {
        let (done, completion) = oneshot::channel();
        Ticket {
            previous: self
                .last_by_session
                .insert(session_id.to_owned(), Completion(completion)),
            done: Some(done),
        }
    }
}

/// Place of one request in its session's order. Dropping it releases the next request.
pub struct Ticket {
    previous: Option<Completion>,
    done: Option<oneshot::Sender<Option<Completion>>>,
}

impl Ticket {
    /// Run the request after its predecessors.
    /// The next request starts once this one is queued, or ends without queueing work.
    pub async fn run<F: Future>(mut self, request: F) -> F::Output {
        while let Some(previous) = &mut self.previous {
            self.previous = (&mut previous.0).await.ok().flatten();
        }
        TICKET.scope(Cell::new(Some(self)), request).await
    }
}

impl Drop for Ticket {
    fn drop(&mut self) {
        // An unstarted request hands over its predecessor, so a later one cannot overtake it.
        if let Some(done) = self.done.take() {
            let _ = done.send(self.previous.take());
        }
    }
}

/// Let the next request for this session start.
pub(crate) fn release_next_request() {
    let _ = TICKET.try_with(Cell::take);
}
