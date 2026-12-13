//! Metadata-only tracing at the native request boundary. A trace outcome is not a delivery receipt.

use std::future::Future;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

static NEXT_ID: AtomicU64 = AtomicU64::new(1);

/// Keep the request and its terminal observation correlated across tasks and cancellation.
pub struct RequestTrace(Option<Box<ActiveRequest>>);

struct ActiveRequest {
    id: u64,
    provider: &'static str,
    method: String,
    started: Instant,
    dispatch: tracing::Dispatch,
    span: tracing::Span,
}

impl RequestTrace {
    /// Begin an adapter call without allocating an ID, copying a name, or timing at INFO.
    pub fn start(provider: &'static str, method: &str) -> Self {
        if !tracing::event_enabled!(target: "forge::provider", tracing::Level::TRACE) {
            return Self(None);
        }
        let id = NEXT_ID.fetch_add(1, Ordering::Relaxed);
        tracing::trace!(target: "forge::provider", event_name = "provider.request.started",
            provider, method, request_id = id);
        Self(Some(Box::new(ActiveRequest {
            id,
            provider,
            method: method.to_owned(),
            started: Instant::now(),
            dispatch: tracing::dispatcher::get_default(Clone::clone),
            span: tracing::Span::current(),
        })))
    }

    /// Close the observation with the call's actual result.
    pub fn finish(mut self, success: bool) {
        self.close(if success { "ok" } else { "error" });
    }

    /// Emit at most one terminal record in the original subscriber and span.
    fn close(&mut self, outcome: &'static str) {
        if let Some(active) = self.0.take() {
            tracing::dispatcher::with_default(&active.dispatch, || {
                tracing::trace!(target: "forge::provider", parent: &active.span,
                    event_name = "provider.request.finished", request_id = active.id,
                    provider = active.provider, method = active.method.as_str(), outcome,
                    elapsed_ms = u64::try_from(active.started.elapsed().as_millis()).unwrap_or(u64::MAX));
            });
        }
    }
}

impl Drop for RequestTrace {
    /// Distinguish a dropped waiter from a provider error or a successful reply.
    fn drop(&mut self) {
        self.close("abandoned");
    }
}

/// Trace an SDK call without inspecting or formatting its arguments, reply, or error.
pub async fn observe<T, E>(
    provider: &'static str,
    method: &str,
    call: impl Future<Output = Result<T, E>>,
) -> Result<T, E> {
    let trace = RequestTrace::start(provider, method);
    let result = call.await;
    trace.finish(result.is_ok());
    result
}
