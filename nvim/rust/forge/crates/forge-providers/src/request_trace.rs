//! Metadata-only tracing at the native request boundary. A trace outcome is not a delivery receipt.

use std::future::Future;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

static NEXT_ID: AtomicU64 = AtomicU64::new(1);

/// Keep the request and its terminal observation correlated across tasks and cancellation.
pub(crate) struct RequestTrace(Option<Box<ActiveRequest>>);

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
    pub(crate) fn start(provider: &'static str, method: &str) -> Self {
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
    pub(crate) fn finish(mut self, success: bool) {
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
pub(crate) async fn observe<T, E>(
    provider: &'static str,
    method: &str,
    call: impl Future<Output = Result<T, E>>,
) -> Result<T, E> {
    let trace = RequestTrace::start(provider, method);
    let result = call.await;
    trace.finish(result.is_ok());
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;
    use std::sync::{Arc, Mutex};
    use tracing_subscriber::{Layer, layer::SubscriberExt};

    #[derive(Clone, Default)]
    struct Records(Arc<Mutex<Vec<BTreeMap<String, String>>>>);

    impl<S: tracing::Subscriber> Layer<S> for Records {
        /// Retain the emitted fields to verify pairing across out-of-order completions.
        fn on_event(
            &self,
            event: &tracing::Event<'_>,
            _: tracing_subscriber::layer::Context<'_, S>,
        ) {
            let mut fields = BTreeMap::new();
            event.record(
                &mut |field: &tracing::field::Field, value: &dyn std::fmt::Debug| {
                    fields.insert(field.name().to_owned(), format!("{value:?}"));
                },
            );
            self.0.lock().unwrap().push(fields);
        }
    }

    /// INFO must skip tracking entirely; TRACE must distinguish dropped waits from failed replies.
    #[test]
    fn request_pairs_are_trace_only_and_survive_out_of_order_completion() {
        let captured = Records::default();
        let info = tracing_subscriber::registry()
            .with(captured.clone())
            .with(tracing_subscriber::filter::LevelFilter::INFO);
        tracing::subscriber::with_default(info, || {
            assert!(RequestTrace::start("copilot", "session.send").0.is_none());
        });
        assert!(captured.0.lock().unwrap().is_empty());
        let subscriber = tracing_subscriber::registry().with(captured.clone());
        let first = tracing::subscriber::with_default(subscriber, || {
            let first = RequestTrace::start("copilot", "session.send");
            let second = RequestTrace::start("copilot", "models.list");
            second.finish(false);
            first
        });
        drop(first);
        let seen = captured.0.lock().unwrap();
        assert_eq!(seen.len(), 4);
        assert_ne!(seen[0]["request_id"], seen[1]["request_id"]);
        assert_eq!(seen[1]["request_id"], seen[2]["request_id"]);
        assert_eq!(seen[0]["request_id"], seen[3]["request_id"]);
        assert_eq!(seen[2]["outcome"], "\"error\"");
        assert_eq!(seen[3]["outcome"], "\"abandoned\"");
        assert!(seen[3].contains_key("elapsed_ms"));
    }
}
