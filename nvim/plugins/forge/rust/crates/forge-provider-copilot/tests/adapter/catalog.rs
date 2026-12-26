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
        .attach_streams(reader, writer, root.path().to_owned(), None)
        .await
        .unwrap();
    let query = QueryContext::Workspace(WorkspaceContext {
        workspace: root.path().to_string_lossy().into_owned(),
    });
    (provider, query, root, peer)
}

#[tokio::test]
async fn workspace_catalog_reads_agent_and_skill_reports_without_opening_a_session() {
    use copilot_sdk::rpc::{
        AgentInfo, AgentsDiscoverRequest, ServerAgentList, ServerSkill, ServerSkillList,
        SkillsDiscoverRequest,
    };
    let (provider, query, root, peer) = catalog_peer(|request| {
        vec![match request.method.as_str() {
            "agents.discover" => test_peer::response(
                request,
                ServerAgentList {
                    agents: vec![AgentInfo {
                        name: "printer".into(),
                        description: "Prepare the press".into(),
                        path: Some("press.md".into()),
                        model: Some("paper".into()),
                        disable_model_invocation: Some(true),
                        ..Default::default()
                    }],
                },
            ),
            "skills.discover" => test_peer::response(
                request,
                ServerSkillList {
                    skills: vec![ServerSkill {
                        name: "typeset".into(),
                        enabled: false,
                        ..Default::default()
                    }],
                    ..Default::default()
                },
            ),
            _ => panic!("unexpected catalog request {}", request.method),
        }]
    })
    .await;
    let agents = provider
        .agent_definition_list(context("roles"), query.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(
        agents,
        [forge_provider_api::catalog::AgentDefinition {
            name: "printer".into(),
            description: Some("Prepare the press".into()),
            model: Some("paper".into()),
            path: Some("press.md".into()),
            enabled: Some(false),
            ..Default::default()
        }]
    );
    let skills = provider.skill_list(context("skills"), query).await.unwrap();
    assert_eq!(skills.len(), 1);
    assert_eq!(skills[0].name, "typeset");
    assert!(!skills[0].enabled);
    let requests = peer.requests();
    let projects = Some(vec![root.path().to_string_lossy().into_owned()]);
    let agents = requests
        .iter()
        .find(|request| request.method == "agents.discover")
        .unwrap();
    let skills = requests
        .iter()
        .find(|request| request.method == "skills.discover")
        .unwrap();
    assert_eq!(
        agents.params::<AgentsDiscoverRequest>().project_paths,
        projects
    );
    assert_eq!(
        skills.params::<SkillsDiscoverRequest>().project_paths,
        projects
    );
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}

#[tokio::test]
async fn binding_agent_catalog_requests_builtins_and_distinguishes_missing_from_empty() {
    use copilot_sdk::rpc::{AgentInfo, AgentList, AgentListRequest};
    let mut call = 0;
    let (provider, opened, _root, peer) =
        crate::support::open(tempfile::tempdir().unwrap(), None, move |request| {
            if request.method != "session.agent.list" {
                return crate::support::session_reply(request);
            }
            let params = request.params::<AgentListRequest>();
            assert_eq!(params.include_built_in_agents, Some(true));
            assert_ne!(params.include_prompt, Some(true));
            call += 1;
            vec![match call {
                1 => test_peer::response(
                    request,
                    AgentList {
                        agents: vec![AgentInfo {
                            name: "binder".into(),
                            ..Default::default()
                        }],
                    },
                ),
                2 => test_peer::response(request, AgentList::default()),
                _ => test_peer::failure(request, -32601, "Method not found", None),
            }]
        })
        .await;
    let query = QueryContext::Binding(opened.binding.id);
    let agents = provider
        .agent_definition_list(context("roles"), query.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(agents.len(), 1);
    assert_eq!(agents[0].name, "binder");
    assert_eq!(agents[0].enabled, None);
    assert_eq!(
        provider
            .agent_definition_list(context("empty"), query.clone())
            .await
            .unwrap(),
        Some(vec![])
    );
    assert_eq!(
        provider
            .agent_definition_list(context("missing"), query)
            .await
            .unwrap(),
        None
    );
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}

#[tokio::test]
async fn native_mcp_server_reports_tools_without_a_host_launch() {
    use copilot_sdk::rpc::{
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
                    server.live.status = copilot_sdk::session_events::McpServerStatus::Connected;
                    test_peer::response(
                        request,
                        McpConfiguredServerList {
                            servers: vec![server],
                        },
                    )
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
                "session.metadata.getContextAttribution" => {
                    test_peer::response(request, test_peer::Empty {})
                }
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
    use copilot_sdk::rpc::{
        McpConfiguredServer, McpConfiguredServerList, McpDisableRequest, McpEnableRequest,
        SessionSkillsListResult, Skill, SkillsEnableRequest,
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
            "session.mcp.enable" => {
                assert_eq!(request.params::<McpEnableRequest>().server_name, "tides");
                enabled_server = true;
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
        .attach_streams(reader, writer, root.path().to_owned(), None)
        .await
        .unwrap();
    let mut configured = request.configuration.clone();
    let opened = provider
        .thread_open(context("open"), request)
        .await
        .unwrap();
    let binding = QueryContext::Binding(opened.binding.id.clone());
    let skills = provider
        .skill_list(context("skills"), binding.clone())
        .await
        .unwrap();
    assert_eq!(skills.len(), 2);
    assert!(skills.iter().all(|skill| skill.enabled));
    assert!(!skills.iter().any(|skill| skill.name == "drift"));
    let servers = provider
        .mcp_list(context("servers"), McpQuery::Active(binding.clone()))
        .await
        .unwrap();
    assert_eq!(servers[0].status, McpStatus::Disabled);
    assert!(servers[1].enabled);

    configured
        .resources
        .mcp_overrides
        .insert("tides".into(), true);
    provider
        .thread_configure(context("enable-tides"), &opened.binding.id, configured)
        .await
        .unwrap();
    let servers = provider
        .mcp_list(context("after"), McpQuery::Active(binding))
        .await
        .unwrap();
    assert!(servers.iter().all(|server| server.enabled));
    let requests = peer.requests();
    assert!(
        !requests
            .iter()
            .any(|request| request.method == "session.resume")
    );
    provider.shutdown(context("shutdown")).await.unwrap();
    peer.collected().await;
}

/// Concurrent workspace reads share the same native catalog request.
#[tokio::test]
async fn workspace_model_reads_share_native_discovery() {
    let (provider, query, _root, peer) = catalog_peer(|request| {
        assert_eq!(request.method, "models.list");
        vec![test_peer::response(request, test_peer::models())]
    })
    .await;
    let (first, second) = tokio::join!(
        provider.model_list(context("first"), query.clone()),
        provider.model_list(context("second"), query),
    );
    assert_eq!(first.unwrap()[0].id, "auto");
    assert_eq!(second.unwrap()[0].id, "auto");
    assert_eq!(
        peer.requests()
            .iter()
            .filter(|request| request.method == "models.list")
            .count(),
        1
    );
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
