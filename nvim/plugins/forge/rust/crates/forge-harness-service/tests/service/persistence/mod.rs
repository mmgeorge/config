//! Exercise persisted settings and saved history through the service router.
use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::history::{DetailRequest, TokenUsage, TranscriptRequest};
use forge_harness::{protocol::settings::ListMcp, session::provider::McpDefinition};
use forge_harness::{
    protocol::settings::{
        ApplyImport, GetSettings, ImportPreview, PreviewImport, ResourceSelection, SetMcpEnabled,
        SettingsReply, SettingsTarget, UpdateSettings,
    },
    settings::{PortableSettings, SettingScope},
};
use forge_transcript::history::SavedTranscriptDetail;
use serde::Serialize;
use std::collections::BTreeMap;
use std::time::Duration;

#[tokio::test]
async fn saved_body_pages_keep_markdown_prefixes_and_unopened_bodies_deferred() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let edge = forge_transcript::sections::PAGE_BYTES - 1;
    let prefix = format!("Beginning\n{}", "a".repeat(edge - "Beginning\n".len()));
    let source = format!("{prefix}💡\n\nlast line");
    test.seed_paged_notice(&source)?;
    let owner = Some(test.session.as_str());
    let transcript = test.client.rpc(owner, TranscriptRequest::default()).await?;
    let first = transcript
        .target
        .into_iter()
        .find(|target| target.block_id.0 == "notice:1")
        .context("missing paged notice target")?;
    let detail = |expansion| DetailRequest {
        target: expansion,
        width: Default::default(),
    };
    let SavedTranscriptDetail::Ok { mut expansions, .. } =
        test.client.rpc(owner, detail(first)).await?
    else {
        forge_harness::bail!("could not read first page");
    };
    let expansion = expansions.pop().context("missing next page")?;
    assert_eq!(expansion.next_page(), Some((edge, prefix.as_str())));
    let SavedTranscriptDetail::Ok { expansions, block, .. } =
        test.client.rpc(owner, detail(expansion)).await?
    else {
        forge_harness::bail!("could not read last page");
    };
    assert!(expansions.is_empty());
    let rows = block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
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

/// A file or a requested override does not establish provider acceptance.
#[tokio::test]
async fn skill_catalog_excludes_unreported_workspace_and_global_sources() -> Result<()> {
    use forge_harness::protocol::settings::ListSkills;
    let root = tempfile::tempdir()?;
    let global = root.path().join("mock/skills/global");
    std::fs::create_dir_all(&global)?;
    std::fs::write(global.join("SKILL.md"), "---\nname: shared\n---\nGlobal")?;
    let (mut client, session, mut opening) = resource_session(&root, crate::descriptor()).await?;
    let launch = opening.recv().await.context("missing resource selection")?;
    assert!(launch.skills.is_empty());
    assert!(launch.skill_overrides.is_empty());
    let rows = client.rpc(Some(&session), ListSkills {}).await?;
    assert!(rows.is_empty(), "{rows:?}");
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
    assert!(launch.mcp.is_empty());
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
    let _ = host.initialize_services(1, options).await?;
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
        .rpc(owner, GetSettings::default())
        .await?
        .settings()?;
    let error = client
        .rpc_response(owner, toggle("orchard-plugin"))
        .await
        .unwrap_err();
    assert!(
        format!("{error:#}").contains("cannot be toggled"),
        "{error:#}"
    );
    let after = client
        .rpc(owner, GetSettings::default())
        .await?
        .settings()?;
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
        .rpc(Some(&session), GetSettings::default())
        .await?
        .settings()?;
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
        .rpc(Some(&session), GetSettings::default())
        .await?
        .settings()?;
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
    #[serde(skip_serializing_if = "Option::is_none")]
    api_key: Option<&'static str>,
}

#[derive(Serialize)]
struct NativeServer {
    command: std::path::PathBuf,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    env: BTreeMap<&'static str, &'static str>,
}

pub(super) fn local_mcp_config(name: &'static str, command: &'static str) -> Result<Vec<u8>> {
    let server = NativeServer {
        command: command.into(),
        env: BTreeMap::new(),
    };
    Ok(serde_json::to_vec(&NativeConfig {
        mcp_servers: [(name, server)].into(),
        ..Default::default()
    })?)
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
    let client = Client::new(&host);
    let (session, _) = client.open_with(options).await?;
    Ok((client, session, received))
}

#[tokio::test]
async fn session_catalog_filters_background_work_and_reports_visible_activity() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.seed_session_catalog()?;
    let listed = test
        .client
        .rpc(None, forge_harness::protocol::session::ListSessions::all())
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
    let report = TurnUsageReport::accounting(
        UsageReportId::new("usage")?,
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
        reader
            .initialize_services(1, initialize(&root)?)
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

#[tokio::test]
async fn imports_are_atomic_scoped_and_disabled_until_selected() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    forge_harness::ensure!(
        host.initialize_services(1, initialize(&root)?)
            .await?
            .is_success(),
        "services failed to start"
    );
    let source = root.path().join("native.json");
    let native = |command: &str| {
        serde_json::to_string(&NativeConfig {
            mcp_servers: [(
                "portable",
                NativeServer::with_token(command, "native-token-fixture"),
            )]
            .into(),
            api_key: Some("provider-authentication-fixture"),
        })
    };
    let original = native("node")?;
    std::fs::write(&source, &original)?;
    let preview = PreviewImport::mcp(&source);
    let response = client.rpc_response(None, preview.clone()).await?;
    assert!(!serde_json::to_string(&response)?.contains("native-token-fixture"));
    let report = response
        .decode_result::<ImportPreview>()?
        .context("missing preview")?;
    let id = report
        .candidate
        .first()
        .context("missing import candidate")?
        .id
        .clone();
    let request = ApplyImport {
        preview,
        operation_id: Some("import".into()),
        fingerprint: report.fingerprint,
        selected: vec![id.clone()],
        expected_revision: report.revision,
    };
    std::fs::write(&source, native("substitute")?)?;
    assert!(client.rpc(None, request.clone()).await.is_err());
    std::fs::write(&source, &original)?;
    let applied = client.rpc(None, request.clone()).await?;
    let replay = client.rpc(None, request).await?;
    assert_eq!(
        replay.revision.context("missing replay revision")?,
        applied.revision.context("missing revision")?
    );
    let response = client.rpc_response(None, GetSettings::default()).await?;
    let serialized = serde_json::to_string(&response)?;
    assert!(!serialized.contains("native-token-fixture"));
    assert!(!serialized.contains("provider-authentication-fixture"));
    let current = response
        .decode_result::<SettingsReply>()?
        .context("missing settings")?
        .settings()?;
    assert_eq!(current.catalog.mcp.len(), 1);
    assert!(!current.desired.mcp[&id]);
    let other = tempfile::tempdir()?;
    let unrelated = client
        .rpc(
            None,
            GetSettings {
                target: SettingsTarget {
                    workspace: Some(other.path().into()),
                    provider: None,
                },
                ..GetSettings::default()
            },
        )
        .await?
        .settings()?;
    assert!(unrelated.catalog.mcp.is_empty());
    client
        .rpc(
            None,
            SetMcpEnabled(ResourceSelection::new(
                SettingScope::Workspace,
                "portable",
                Some(id.clone()),
                true,
            )),
        )
        .await?;
    let selected = client.rpc(None, GetSettings::default()).await?.settings()?;
    assert!(selected.desired.mcp[&id]);
    assert_eq!(std::fs::read_to_string(source)?, original);
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}
