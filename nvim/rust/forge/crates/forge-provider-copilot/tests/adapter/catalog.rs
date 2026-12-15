//! Verify workspace discovery against a framed Copilot SDK peer.
use crate::{CopilotProvider, support::context, test_peer};
use forge_provider_api::{
    catalog::{QueryContext, WorkspaceContext},
    provider::Provider,
};

async fn catalog_peer(
    handler: impl FnMut(&test_peer::Request) -> Vec<test_peer::Outbound> + Send + 'static,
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
        if request.method == "status.get" {
            return vec![test_peer::response(request, test_peer::status())];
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
        assert_eq!(request.method, "models.list");
        let catalog = crate::replies::limits();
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

/// Keep native catalog causes in normalized errors without exposing RPC response data.
#[tokio::test]
async fn model_list_failure_preserves_native_cause_without_rpc_payload() {
    let (provider, query, _root, peer) = catalog_peer(|request| {
        assert_eq!(request.method, "models.list");
        vec![test_peer::failure(
            request,
            -32603,
            "native-catalog-cause",
            Some("private-rpc-data"),
        )]
    })
    .await;
    let error = provider
        .model_list(context("models"), query)
        .await
        .unwrap_err();
    assert_eq!(error.message(), Some("native-catalog-cause"));
    assert!(!error.to_string().contains("private-rpc-data"));
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}
