//! Let the server start the next request as soon as this one reaches the session queue.

use std::cell::Cell;
use std::future::Future;
use tokio::sync::oneshot;

tokio::task_local! {
    static ENQUEUED: Cell<Option<oneshot::Sender<()>>>;
}

/// Run a request with its place in the server's per-session queue.
/// The server also releases the next request if routing ends before enqueue.
pub async fn with_enqueue_signal<F: Future>(
    enqueued: Option<oneshot::Sender<()>>,
    work: F,
) -> F::Output {
    ENQUEUED.scope(Cell::new(enqueued), work).await
}

/// Move the signal to the worker that will enqueue this prompt.
pub(crate) fn take_enqueue_signal() -> Option<oneshot::Sender<()>> {
    ENQUEUED.try_with(Cell::take).ok().flatten()
}

pub(crate) fn release_next_request() {
    if let Some(enqueued) = take_enqueue_signal() {
        let _ = enqueued.send(());
    }
}
