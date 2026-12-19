//! Verify workspace discovery against a framed Copilot SDK peer.
use crate::{CopilotProvider, support::context, test_peer};
use forge_provider_api::{
    catalog::{McpQuery, McpStatus, QueryContext, WorkspaceContext},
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

#[tokio::test]
async fn native_mcp_server_reports_tools_without_a_host_launch() {
    use github_copilot_sdk::rpc::{
        McpConfiguredServer, McpConfiguredServerList, McpListToolsResult, McpTools,
    };
    let (provider, opened, _root, peer) =
        crate::support::open(tempfile::tempdir().unwrap(), None, |request| {
            vec![match request.method.as_str() {
                "session.mcp.listConfigured" => {
                    let mut server = McpConfiguredServer {
                        name: "weather".into(),
                        enabled: true,
                        ..Default::default()
                    };
                    server.live.status = github_copilot_sdk::session_events::McpServerStatus::Connected;
                    test_peer::response(request, McpConfiguredServerList { servers: vec![server] })
                }
                "session.mcp.listTools" => test_peer::response(
                    request,
                    McpListToolsResult {
                        tools: vec![McpTools {
                            name: "forecast".into(),
                            ..Default::default()
                        }],
                    },
                ),
                "session.metadata.getContextAttribution" => test_peer::response(request, test_peer::Empty {}),
                _ => return crate::support::session_reply(request),
            }]
        })
        .await;
    let query = McpQuery::Details {
        context: QueryContext::Binding(opened.binding.id),
        name: "weather".into(),
    };
    let servers = provider.mcp_list(context("details"), query).await.unwrap();
    assert_eq!(servers[0].status, McpStatus::Connected);
    assert_eq!(servers[0].tools[0].name, "forecast");
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}

/// Leave unrelated discoveries untouched while reconciling explicit session choices.
#[tokio::test]
async fn session_overrides_target_only_named_native_resources() {
    use github_copilot_sdk::rpc::{
        McpConfiguredServer, McpConfiguredServerList, McpDisableRequest, SessionSkillsListResult,
        Skill, SkillsEnableRequest,
    };
    let mut enabled_skill = false;
    let mut enabled_server = true;
    let (reader, writer, peer) = test_peer::streams(move |request| {
        vec![match request.method.as_str() {
            "session.skills.list" => test_peer::response(
                request,
                SessionSkillsListResult {
                    skills: [("chart", enabled_skill), ("plot", true)]
                        .into_iter()
                        .map(|(name, enabled)| Skill {
                            name: name.into(),
                            enabled,
                            ..Default::default()
                        })
                        .collect(),
                },
            ),
            "session.skills.enable" => {
                assert_eq!(request.params::<SkillsEnableRequest>().name, "chart");
                enabled_skill = true;
                test_peer::response(request, test_peer::Empty {})
            }
            "session.mcp.listConfigured" => test_peer::response(
                request,
                McpConfiguredServerList {
                    servers: [("tides", enabled_server), ("winds", true)]
                        .into_iter()
                        .map(|(name, enabled)| McpConfiguredServer {
                            name: name.into(),
                            enabled,
                            ..Default::default()
                        })
                        .collect(),
                },
            ),
            "session.mcp.disable" => {
                assert_eq!(request.params::<McpDisableRequest>().server_name, "tides");
                enabled_server = false;
                test_peer::response(request, test_peer::Empty {})
            }
            _ => return crate::support::session_reply(request),
        }]
    });
    let root = tempfile::tempdir().unwrap();
    let mut request = crate::support::session_request(root.path());
    request.configuration.resources.skill_overrides = [("chart".into(), true)].into();
    request.configuration.resources.mcp_overrides = [("tides".into(), false)].into();
    let provider = CopilotProvider::new(Vec::new(), root.path().to_owned()).unwrap();
    provider
        .attach_streams(Some(&request.thread_id), reader, writer, root.path().to_owned(), None)
        .await
        .unwrap();
    let opened = provider.thread_open(context("open"), request).await.unwrap();
    let binding = QueryContext::Binding(opened.binding.id);
    let skills = provider.skill_list(context("skills"), binding.clone()).await.unwrap();
    assert_eq!(skills.len(), 2);
    assert!(skills.iter().all(|skill| skill.enabled));
    let servers = provider.mcp_list(context("servers"), McpQuery::Observed(binding)).await.unwrap();
    assert_eq!(servers[0].status, McpStatus::Disabled);
    assert!(servers[1].enabled);
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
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
