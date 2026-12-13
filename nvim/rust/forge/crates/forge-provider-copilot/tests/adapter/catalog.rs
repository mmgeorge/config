//! Verify workspace discovery against a framed Copilot SDK peer.
use crate::{CopilotProvider, support::context, test_peer};
use forge_provider_api::{
    catalog::{QueryContext, WorkspaceContext},
    provider::Provider,
};
use std::sync::Arc;
use std::sync::Mutex;
use tracing::{
    field::{Field, Visit},
    instrument::WithSubscriber,
};
use tracing_subscriber::{Layer, layer::SubscriberExt};

struct CapturedError(Arc<Mutex<Vec<String>>>);

impl Visit for CapturedError {
    /// Capture only the emitted cause, never unrelated SDK fields.
    fn record_debug(&mut self, field: &Field, value: &dyn std::fmt::Debug) {
        if field.name() == "error" {
            self.0.lock().unwrap().push(format!("{value:?}"));
        }
    }
}

impl<SubscriberType: tracing::Subscriber> Layer<SubscriberType> for CapturedError {
    /// Observe the real adapter's diagnostic emission before normalization.
    fn on_event(
        &self,
        event: &tracing::Event<'_>,
        _context: tracing_subscriber::layer::Context<'_, SubscriberType>,
    ) {
        event.record(&mut CapturedError(self.0.clone()));
    }
}

async fn catalog_peer(
    handler: impl FnMut(&serde_json::Value) -> Vec<serde_json::Value> + Send + 'static,
) -> (
    CopilotProvider,
    QueryContext,
    tempfile::TempDir,
    test_peer::SdkPeer,
) {
    let root = tempfile::tempdir().unwrap();
    let provider = CopilotProvider::new(Vec::new(), root.path().to_owned()).unwrap();
    let mut handler = handler;
    let (reader, writer, peer) = test_peer::streams(move |request| {
        if request["method"] == "status.get" {
            return vec![test_peer::response(
                request,
                serde_json::json!({"version":"1.0.103"}),
            )];
        }
        handler(request)
    });
    provider
        .attach_streams(None, reader, writer, root.path().to_owned(), None)
        .await
        .unwrap();
    let query = QueryContext::Workspace(WorkspaceContext {
        workspace: root.path().to_string_lossy().into_owned(),
    });
    (provider, query, root, peer)
}
/// Publish each tier's context limit without adding the model's output budget.
#[tokio::test]
async fn model_list_distinguishes_single_tier_and_incomplete_tier_limits() {
    let (provider, query, _root, peer) = catalog_peer(|request| {
        assert_eq!(request["method"], "models.list");
        let catalog = serde_json::json!({"models": [{
            "id": "tiered",
            "name": "Tiered",
            "capabilities": {"limits": {
                "max_context_window_tokens": 1100000,
                "max_output_tokens": 128000
            }},
            "billing": {"tokenPrices": {
                "maxPromptTokens": 272000,
                "longContext": {"maxPromptTokens": 1068000}
            }}
        }, {
            "id": "single",
            "name": "Single",
            "capabilities": {"limits": {"max_context_window_tokens": 272000}}
        }, {
            "id": "partially-sized",
            "name": "Partially Sized",
            "capabilities": {"limits": {
                "max_context_window_tokens": 1100000,
                "max_output_tokens": 32000
            }},
            "billing": {"tokenPrices": {
                "contextMax": 168000,
                "longContext": {"inputPrice": 1.0}
            }}
        }, {
            "id": "missing-output",
            "name": "Missing Output",
            "capabilities": {"limits": {"max_context_window_tokens": 1100000}},
            "billing": {"tokenPrices": {
                "maxPromptTokens": 168000,
                "longContext": {"maxPromptTokens": 1068000}
            }}
        }]});
        vec![test_peer::response(request, catalog)]
    })
    .await;
    let models = provider.model_list(context("models"), query).await.unwrap();
    let windows = |id| {
        models
            .iter()
            .find(|model| model.id == id)
            .unwrap()
            .context_window
            .iter()
            .map(|window| (window.id.as_str(), window.token_limit))
            .collect::<Vec<_>>()
    };
    let tiered = models.iter().find(|model| model.id == "tiered").unwrap();
    assert_eq!(tiered.default_context_window.as_deref(), Some("default"));
    assert_eq!(
        windows("tiered"),
        [
            ("default", Some(272_000)),
            ("long_context", Some(1_068_000))
        ]
    );
    assert_eq!(windows("single"), [("default", Some(272_000))]);
    let partial = [("default", Some(168_000)), ("long_context", None)];
    assert_eq!(windows("partially-sized"), partial);
    assert_eq!(
        windows("missing-output"),
        [
            ("default", Some(168_000)),
            ("long_context", Some(1_068_000))
        ]
    );
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}

/// Keep native catalog causes in diagnostics without changing normalized errors or logging RPC data.
#[tokio::test]
async fn model_list_failure_logs_native_cause_before_normalization() {
    let captured = Arc::new(Mutex::new(Vec::new()));
    let subscriber = tracing_subscriber::Registry::default().with(CapturedError(captured.clone()));
    let (provider, query, _root, peer) = catalog_peer(|request| {
        assert_eq!(request["method"], "models.list");
        vec![
            serde_json::json!({"jsonrpc":"2.0","id":request["id"],"error":{
                "code":-32603,"message":"native-catalog-cause","data":{"token":"private-rpc-data"}
            }}),
        ]
    })
    .await;
    let error = provider
        .model_list(context("models"), query)
        .with_subscriber(subscriber)
        .await
        .unwrap_err();
    assert_eq!(error.message(), Some("native-catalog-cause"));
    assert!(!error.to_string().contains("private-rpc-data"));
    let recorded = captured.lock().unwrap().join("\n");
    assert!(
        recorded.contains("list Copilot models") && recorded.contains("native-catalog-cause"),
        "{recorded}"
    );
    assert!(!recorded.contains("private-rpc-data"));
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}
