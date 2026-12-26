//! Exercise persisted settings and saved history through the service router.
use super::transcript::{Transcript, text};
use super::{Client, initialize, service};
use forge_buffer::node::NodeState;
use forge_harness::error::{Context, Result};
use forge_harness::protocol::history::TokenUsage;
use forge_harness::{
    protocol::settings::GetSettings,
    settings::{PortableSettings, SettingScope},
};
use forge_harness::{protocol::settings::ListMcp, session::provider::McpDefinition};
use forge_test::protocol::settings::{
    ResourceSelection, SetMcpEnabled, SettingsView, UpdateSettings,
};
use serde::Serialize;
use std::collections::BTreeMap;
use std::time::Duration;

#[tokio::test]
async fn saved_body_pages_keep_markdown_prefixes_and_unopened_bodies_deferred() -> Result<()> {
    let test = forge_test::SessionFixture::builder().open().await?;
    let edge = forge_transcript::sections::PAGE_BYTES - 1;
    let prefix = format!("Beginning\n{}", "a".repeat(edge - "Beginning\n".len()));
    let source = format!("{prefix}💡\n\nlast line");
    test.seed_paged_notice(&source)?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let is_notice = |node: &NodeState| node.id.0 == "notice:1";
    transcript
        .expand(&transcript.snapshot().await?, 1, is_notice)
        .await?;
    let first = transcript.snapshot().await?;
    assert!(!text(&first).contains("last line"));
    let node = first
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| is_notice(node))
        .context("missing paged notice")?;
    assert!(node.more);
    transcript.load_more(&node.id.0, node.generation, 2).await?;
    let rows = text(&transcript.snapshot().await?);
    assert!(rows.contains("Beginning"));
    assert!(rows.contains("💡"));
    assert!(rows.contains("last line"));
    test.shutdown().await
}

/// An unsupported adapter must not populate the inspection picker from local files.
#[tokio::test]
async fn unavailable_agent_catalog_does_not_fall_back_to_files() -> Result<()> {
    #[derive(Serialize)]
    struct InspectAgents {
        reported: bool,
    }
    impl forge_protocol::RpcRequest for InspectAgents {
        const METHOD: &'static str = "agent.profile.get";
        type Response = serde_json::Value;
    }
    let root = tempfile::tempdir()?;
    let agents = root.path().join(".mock/agents");
    std::fs::create_dir_all(&agents)?;
    std::fs::write(
        agents.join("cartographer.md"),
        "---\nname: cartographer\ndescription: Read a map.\n---\nCompare the route.",
    )?;
    let (mut client, session, _opening) = resource_session(&root, crate::descriptor()).await?;
    let catalog = client
        .rpc(Some(&session), InspectAgents { reported: true })
        .await?;
    assert_eq!(catalog["capabilities"]["discovery"], false);
    assert_eq!(catalog["sources"], serde_json::json!([]));
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(2))
        .await
}

/// Only this row is advertised by the fixture's native configuration protocol.
pub(super) fn reported_server(name: &str) -> McpDefinition {
    use forge_provider_api::catalog::{McpStatus, McpTransportKind, ResourceScope};
    McpDefinition {
        name: name.into(),
        enabled: true,
        status: McpStatus::Connected,
        transport: McpTransportKind::Unknown,
        resource_id: None,
        scope: Some(ResourceScope::Workspace),
        source_path: None,
        status_detail: None,
        token_count: None,
        token_estimated: false,
        tools: Vec::new(),
        tool_error: None,
    }
}

/// Discover native metadata without passing the provider's credentials through Harness.
#[tokio::test]
async fn native_servers_remain_inherited_and_credentials_stay_private() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (mut client, session, mut opening) = resource_session(&root, crate::descriptor()).await?;
    let launch = opening.recv().await.context("missing resource selection")?;
    assert!(launch.mcp_overrides.is_empty());
    let response = client
        .rpc_response(Some(&session), ListMcp::default())
        .await?;
    assert!(!serde_json::to_string(&response)?.contains("private-fixture"));
    let servers: Vec<McpDefinition> = response.decode_result()?.context("missing MCP catalog")?;
    let selected = servers
        .iter()
        .find(|row| row.name == "selected")
        .context("missing inherited server")?;
    assert!(selected.enabled);
    assert_eq!(
        selected.scope,
        Some(forge_provider_api::catalog::ResourceScope::Workspace)
    );
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(2))
        .await
}

#[tokio::test]
async fn codex_plugin_only_mcp_toggle_preserves_preferences() -> Result<()> {
    use forge_provider_api::catalog::{McpQuery, McpStatus, McpTransportKind};
    use forge_test::provider::EventFixtureProvider;

    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let catalog = forge_test::provider::catalog();
    let mut options = initialize(&root)?;
    options.provider.kind = catalog.select("codex")?;
    let providers = crate::MockProvider::default();
    let native = EventFixtureProvider::new(
        catalog.descriptor(&options.provider.kind)?,
        |_, _, _, _| async { Err(forge_provider_api::ProviderError::Cancelled) },
    )
    .with_mcp_answer(|query| async move {
        let server = |name: &str| McpDefinition {
            name: name.into(),
            enabled: true,
            status: McpStatus::Connected,
            transport: McpTransportKind::Unknown,
            resource_id: None,
            scope: None,
            source_path: None,
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        };
        let mut rows = vec![server("orchard-weather")];
        if !matches!(query, McpQuery::Configured(_)) {
            rows.push(server("orchard-plugin"));
        }
        Ok(rows)
    });
    providers.session(crate::with_models(native));
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let _ = forge_test::initialize_services(&host, options).await?;
    let session = crate::startup::open_attached(
        &mut client,
        forge_harness::protocol::session::NewSessionRequest {
            provider: Some("codex".into()),
            ..Default::default()
        },
    )
    .await?;
    let owner = Some(session.id.as_str());
    let rows = client.rpc(owner, ListMcp::default()).await?;
    let toggle = |name: &str| {
        let row = rows
            .iter()
            .find(|row| row.name == name)
            .unwrap_or_else(|| panic!("missing {name} in {rows:?}"));
        SetMcpEnabled(ResourceSelection::new(
            SettingScope::Workspace,
            name,
            row.resource_id.clone(),
            false,
        ))
    };
    let before = client
        .rpc_as::<SettingsView>(owner, GetSettings::default())
        .await?;
    let error = client
        .rpc_response(owner, toggle("orchard-plugin"))
        .await
        .unwrap_err();
    assert!(
        format!("{error:#}").contains("cannot be toggled"),
        "{error:#}"
    );
    let after = client
        .rpc_as::<SettingsView>(owner, GetSettings::default())
        .await?;
    assert_eq!(before.revision, after.revision);
    assert_eq!(before.desired.mcp, after.desired.mcp);
    client.rpc(owner, toggle("orchard-weather")).await?;
    host.sessions.shutdown(Duration::from_secs(2)).await
}

#[tokio::test]
async fn negotiated_antigravity_resource_limits_reject_live_changes() -> Result<()> {
    let root = tempfile::tempdir()?;
    let catalog = forge_test::provider::catalog();
    let mut descriptor = crate::descriptor();
    let antigravity = catalog
        .descriptor(&catalog.select("antigravity")?)?
        .capability;
    descriptor.capability.catalog = antigravity.catalog;
    descriptor.capability.integration.limitations = antigravity.integration.limitations;
    let (mut client, session, mut opening) = resource_session(&root, descriptor).await?;
    opening.recv().await.context("missing resource selection")?;
    // This adapter freezes its resources at open. Rejected edits must not
    // advance the persisted revision or change what the live catalog shows.
    let current = client
        .rpc_as::<SettingsView>(Some(&session), GetSettings::default())
        .await?;
    let server = SetMcpEnabled(ResourceSelection::new(
        SettingScope::Session,
        "selected",
        None,
        false,
    ));
    let skills = UpdateSettings::portable(
        SettingScope::Session,
        current.revision,
        PortableSettings {
            skill: [("native:mock:shared".into(), false)].into(),
            ..PortableSettings::default()
        },
    );
    for error in [
        client
            .rpc_response(Some(&session), server)
            .await
            .unwrap_err(),
        client
            .rpc_response(Some(&session), skills)
            .await
            .unwrap_err(),
    ] {
        assert!(
            format!("{error:#}").contains("unsupported provider capability: ResourceSelection"),
            "{error:#}"
        );
    }
    let saved = client
        .rpc_as::<SettingsView>(Some(&session), GetSettings::default())
        .await?;
    assert_eq!(saved.revision, current.revision);
    let catalog = client.rpc(Some(&session), ListMcp::default()).await?;
    assert!(
        catalog
            .iter()
            .any(|row| row.name == "selected" && row.enabled)
    );
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(2))
        .await
}

#[derive(Default, Serialize)]
#[serde(rename_all = "camelCase")]
struct NativeConfig {
    mcp_servers: BTreeMap<&'static str, NativeServer>,
}

#[derive(Serialize)]
struct NativeServer {
    command: std::path::PathBuf,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    env: BTreeMap<&'static str, &'static str>,
}

impl NativeServer {
    fn with_token(command: impl Into<std::path::PathBuf>, token: &'static str) -> Self {
        Self {
            command: command.into(),
            env: [("TOKEN", token)].into(),
        }
    }
}

async fn resource_session(
    root: &tempfile::TempDir,
    descriptor: forge_provider_api::ProviderDescriptor,
) -> Result<(
    Client,
    String,
    tokio::sync::mpsc::UnboundedReceiver<forge_provider_api::session::ResourceOverrides>,
)> {
    use forge_test::provider::EventFixtureProvider;
    let providers = crate::MockProvider::default();
    let native_root = root.path().join(".mock");
    let skill = native_root.join("skills/shared");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(
        skill.join("SKILL.md"),
        "---\nname: shared\ndescription: Shared fixture\n---\nFixture",
    )?;
    let mut config = NativeConfig::default();
    config.mcp_servers.insert(
        "selected",
        NativeServer::with_token(std::env::current_exe()?, "private-fixture"),
    );
    std::fs::write(native_root.join("mcp.json"), serde_json::to_vec(&config)?)?;
    forge_test::checks::empty_config(root)?;
    let mut options = initialize(root)?;
    options.config_dir = Some(root.path().to_str().context("invalid config path")?.into());
    let (sent, received) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor, |_, _, _, _| async {
        Err(forge_provider_api::ProviderError::Cancelled)
    })
    .with_skills(Vec::new())
    .with_mcp_answer(|_| async { Ok(vec![reported_server("selected")]) })
    .with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources);
        async { Ok(()) }
    });
    providers.session(crate::with_models(native));
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let (session, _) = client.open_with(options).await?;
    Ok((client, session, received))
}

#[tokio::test]
async fn session_catalog_filters_background_work_and_reports_visible_activity() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.seed_session_catalog()?;
    let listed = test
        .client
        .rpc(None, forge_test::protocol::session::all_sessions())
        .await?;
    let rows = listed
        .iter()
        .map(|row| &row.listed)
        .filter(|row| row.session.id != test.session)
        .collect::<Vec<_>>();
    assert_eq!(
        rows.iter()
            .map(|row| row.session.id.as_str())
            .collect::<Vec<_>>(),
        ["inherited", "newer", "older"]
    );
    assert!(rows[0].has_content);
    assert!(!rows[1].has_content);
    assert_eq!(rows[1].last_activity_at_ms, 20);
    assert!(rows[2].has_content);
    assert_eq!(rows[2].last_activity_at_ms, 50);
    assert_eq!(rows[2].artifact_count, 3);
    test.shutdown().await
}

/// A completed exchange reopens with the provider's interleaved prose, read and accounting.
#[tokio::test]
async fn streamed_history_reopens_in_provider_order_with_final_usage() -> Result<()> {
    use forge_harness::session::ExchangeState;
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.provider().turn(streamed_history()?).await?;
    let exchange = test.chat("Read the source").await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let state = test.state.clone();
    test.shutdown().await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify saved ordering through a fresh reader after closing the session"
    )]
    let saved = forge_harness::history::HistoryStore::read_only(&state.path().join("data"))?
        .load_exchange(&exchange.id)?
        .context("saved exchange missing")?;
    let [turn] = saved.turn.as_slice() else {
        forge_harness::bail!("expected one turn")
    };
    assert!(turn.completed_normally());
    let messages = turn
        .messages()
        .iter()
        .map(|message| message.text())
        .collect::<Vec<_>>();
    assert_eq!(messages, ["Inspect the source.", "The answer is 終."]);
    use forge_exchange::turn::TurnItem;
    assert!(
        matches!(
            turn.items(),
            [
                TurnItem::Message { .. },
                TurnItem::Tool { .. },
                TurnItem::Message { .. }
            ]
        ),
        "{:?}",
        turn.items()
    );
    assert_eq!(saved.usage().input, Some(41));
    assert_eq!(saved.usage().output, Some(13));
    Ok(())
}

fn streamed_history() -> Result<[forge_provider_api::testing::TestPromptStep; 6]> {
    use forge_provider_api::{
        TestMessageContent, TurnUsageReport, UsageReportId, testing::TestPromptStep,
        usage::TokenUsage,
    };
    use forge_test::provider::step::{read_file, response};
    let report = TurnUsageReport::call(
        UsageReportId::new("usage")?,
        None,
        30,
        Some(TokenUsage {
            input: Some(41),
            output: Some(13),
            ..Default::default()
        }),
        None,
    )?;
    Ok([
        TestPromptStep::UnclassifiedMessageStart {
            item: "intro".into(),
            text: "Inspect ".into(),
        },
        TestPromptStep::MessageDelta {
            item: "intro".into(),
            text: "the source.".into(),
        },
        TestPromptStep::MessageSnapshot {
            item: "intro".into(),
            content: TestMessageContent::Commentary,
        },
        read_file("source.rs"),
        TestPromptStep::Usage { report },
        response("The answer is 終."),
    ])
}

/// Read an existing managed tree without starting a child provider for each archived turn.
#[tokio::test]
async fn session_token_spend_matches_editor_recording() -> Result<()> {
    let original = forge_test::SessionFixture::builder().open().await?;
    let root = original.state.clone();
    let session = original.session.clone();
    original.shutdown().await?;
    forge_test::storage::seed_token_history(&root.path().join("data"), &session)?;
    let reader = service();
    forge_harness::ensure!(
        forge_test::initialize_services(&reader, initialize(&root)?)
            .await?
            .is_success(),
        "could not reopen history"
    );
    let mut client = Client::new(&reader);
    let result = client.rpc(Some(&session), TokenUsage {}).await?;
    forge_test_support::protocol::assert_matches_recording("session-token-spend.json", &result);
    reader.sessions.shutdown(Duration::from_secs(2)).await
}

/// Charge a cumulative token report to the exchange that first received it, across restarts.
///
/// Codex opens a turn on a resumed thread by repeating the thread's last usage notification:
/// the previous call's breakdown under an unchanged cumulative total. A host that restarted
/// between the two exchanges holds no memory of that total, so the later exchange, cancelled
/// before any model call, showed the earlier exchange's tokens in its heading. The baseline
/// must also pass through an exchange that reported nothing to the one after it.
#[tokio::test]
async fn replayed_cumulative_usage_charges_only_its_first_exchange() -> Result<()> {
    use forge_provider_api::{
        TurnUsageReport, UsageReportId, testing::TestPromptStep, usage::TokenUsage,
    };
    use forge_test::{SessionFixture, TestState};
    let state = TestState::new()?;
    let first_call = TokenUsage {
        input: Some(1_200),
        cached_input: Some(200),
        reasoning: Some(40),
        output: Some(90),
    };
    let second_call = TokenUsage {
        input: Some(300),
        cached_input: Some(100),
        reasoning: Some(10),
        output: Some(25),
    };
    let mut thread_total = first_call.clone();
    thread_total.accumulate(&second_call);
    let report = |reported_at_ms: i64, call: &TokenUsage, cumulative: &TokenUsage, total: u64| {
        TurnUsageReport::tokens(
            UsageReportId::new(format!("total-{total}"))?,
            None,
            reported_at_ms,
            Some(call.clone()),
            Some(cumulative.clone()),
            Some(total),
        )
        .map_err(forge_harness::HarnessError::from)
    };

    let mut session = None;
    for (reports, expected) in [
        (
            vec![report(100, &first_call, &first_call, 1_290)?],
            first_call.clone(),
        ),
        (
            vec![report(200, &first_call, &first_call, 1_290)?],
            TokenUsage::default(),
        ),
        (
            vec![
                report(300, &first_call, &first_call, 1_290)?,
                report(301, &second_call, &thread_total, 1_615)?,
            ],
            second_call,
        ),
    ] {
        let mut test = SessionFixture::builder()
            .state(state.clone())
            .open()
            .await?;
        assert_eq!(
            &test.session,
            session.get_or_insert_with(|| test.session.clone())
        );
        let steps = reports
            .into_iter()
            .map(|report| TestPromptStep::Usage { report });
        test.provider().turn(steps).await?;
        assert_eq!(test.chat("Report usage").await?.usage(), expected);
        test.shutdown().await?;
    }
    Ok(())
}
