use forge_provider_runtime::request_trace::RequestTrace;
use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};
use tracing_subscriber::{Layer, layer::SubscriberExt};

#[derive(Clone, Default)]
struct Records(Arc<Mutex<Vec<BTreeMap<String, String>>>>);

impl<S: tracing::Subscriber> Layer<S> for Records {
    /// Retain the emitted fields to verify pairing across out-of-order completions.
    fn on_event(&self, event: &tracing::Event<'_>, _: tracing_subscriber::layer::Context<'_, S>) {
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
        RequestTrace::start("copilot", "session.send").finish(true);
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
