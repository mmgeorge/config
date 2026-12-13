//! Exercise persisted settings and saved history through the service router.
use super::{Client, initialize, service};
use anyhow::{Context, Result};
use serde_json::json;
use std::time::Duration;

#[tokio::test]
async fn saved_body_pages_keep_markdown_prefixes_and_unopened_bodies_deferred() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let edge = forge_harness::buffer::sections::PAGE_BYTES - 1;
    let prefix = format!("Beginning\n{}", "a".repeat(edge - "Beginning\n".len()));
    let source = format!("{prefix}💡\n\nlast line");
    test.seed_paged_notice(&source)?;
    let transcript = test
        .client
        .call(Some(&test.session), "session.transcript.get", json!({}))
        .await?;
    let target = transcript["target"]
        .as_array()
        .context("missing saved targets")?
        .iter()
        .find(|target| target["block_id"] == "notice:1")
        .context("missing paged notice target")?;
    let method = "session.transcript.detail.get";
    let first = test
        .client
        .call(Some(&test.session), method, json!({"target":target}))
        .await?;
    assert_eq!(first["status"], "ok");
    let next = &first["target"][0];
    assert_eq!(next["next_offset"], edge);
    assert_eq!(next["prefix"], prefix);
    let last = test
        .client
        .call(Some(&test.session), method, json!({"target":next}))
        .await?;
    assert_eq!(last["status"], "ok");
    assert_eq!(last["target"], serde_json::json!([]));
    let rows = last["block"].to_string();
    assert!(rows.contains("Beginning"));
    assert!(rows.contains("💡"));
    assert!(rows.contains("last line"));
    test.shutdown().await
}

/// The service sends credentials to the adapter while showing only sanitized resource status.
#[tokio::test]
async fn resources_isolate_unavailable_servers_and_keep_launch_credentials_private() -> Result<()> {
    use forge_provider_api::session::McpTransport;
    let catalog = forge_test::provider::catalog();
    for registration in catalog
        .descriptors()
        .into_iter()
        .filter(|entry| entry.selectable)
    {
        let root = tempfile::tempdir()?;
        let (mut client, session, launch) = resource_session(&root, &registration.id).await?;
        assert!(
            launch
                .skills
                .iter()
                .any(|item| item.name == "shared" && item.enabled)
        );
        let selected = launch
            .mcp
            .iter()
            .find(|server| server.name == "selected")
            .context("selected server missing")?;
        assert!(
            matches!(&selected.transport, McpTransport::Stdio { environment, .. }
            if environment.get("TOKEN").map(String::as_str) == Some("private-fixture"))
        );
        assert!(!launch.mcp.iter().any(|server| server.name == "missing"));

        let status = client
            .call(
                Some(&session),
                "session.active.provider.mcp.list",
                json!({}),
            )
            .await?;
        assert!(!status.to_string().contains("private-fixture"));
        let missing = status
            .as_array()
            .context("missing MCP catalog")?
            .iter()
            .find(|row| row["name"] == "missing")
            .context("missing credential failure")?;
        assert_eq!(missing["status"], "unavailable");
        client
            .service
            .sessions
            .shutdown(Duration::from_secs(2))
            .await?;
    }
    Ok(())
}

#[tokio::test]
async fn antigravity_rejects_legacy_sse_and_freezes_resources_at_open() -> Result<()> {
    let root = tempfile::tempdir()?;
    let id = forge_test::provider::catalog().select("antigravity")?;
    let (mut client, session, launch) = resource_session(&root, &id).await?;
    assert!(launch.mcp.iter().any(|server| server.name == "supported"));
    assert!(!launch.mcp.iter().any(|server| server.name == "legacy"));
    // This adapter freezes its resources at open. Rejected edits must not
    // advance the persisted revision or change what the live catalog shows.
    let current = client
        .call(Some(&session), "settings.get", json!({}))
        .await?;
    for (method, params) in [
        (
            "settings.mcp.set_enabled",
            json!({"scope":"session","name":"supported","enabled":false}),
        ),
        (
            "settings.update",
            json!({"scope":"session","expected_revision":current["revision"],
            "desired":{"skill":{"shared":false}}}),
        ),
    ] {
        let error = client
            .request(Some(&session), method, params)
            .await
            .unwrap_err();
        assert!(
            format!("{error:#}").contains("unsupported provider capability: ResourceSelection"),
            "{error:#}"
        );
    }
    let saved = client
        .call(Some(&session), "settings.get", json!({}))
        .await?;
    assert_eq!(saved["revision"], current["revision"]);
    let catalog = client
        .call(
            Some(&session),
            "session.active.provider.mcp.list",
            json!({}),
        )
        .await?;
    assert!(
        catalog
            .as_array()
            .unwrap()
            .iter()
            .any(|row| row["name"] == "supported" && row["enabled"] == true)
    );
    let legacy = catalog
        .as_array()
        .context("missing MCP catalog")?
        .iter()
        .find(|row| row["name"] == "legacy")
        .context("missing SSE warning")?;
    assert_eq!(legacy["status"], "unavailable");
    assert!(legacy["status_detail"].to_string().contains("legacy SSE"));
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(2))
        .await
}

async fn resource_session(
    root: &tempfile::TempDir,
    id: &forge_provider_api::ProviderId,
) -> Result<(
    Client,
    String,
    forge_provider_api::session::ResourceSelection,
)> {
    use forge_test::provider::EventFixtureProvider;
    let providers = crate::MockProvider::default();
    let catalog = forge_test::provider::catalog();
    let rules = root.path().join(".rulesync");
    let skill = rules.join("skills/shared");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(
        skill.join("SKILL.md"),
        "---\nname: shared\ndescription: Shared fixture\n---\nFixture",
    )?;
    let mut servers = json!({
        "selected":{"command":std::env::current_exe()?, "env":{"TOKEN":"private-fixture"}},
        "missing":{"command":"fixture","envVars":["FORGE_RESOURCE_TEST_MISSING_81D3"]}
    });
    let antigravity = id.as_str() == "antigravity";
    if antigravity {
        servers["legacy"] = json!({"type":"sse","url":"http://localhost/events"});
        servers["supported"] = json!({"type":"http","url":"http://localhost/mcp"});
    }
    std::fs::write(
        rules.join("mcp.json"),
        json!({"mcpServers":servers}).to_string(),
    )?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let mut options = initialize(root)?;
    options.provider.kind = id.clone();
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(catalog.descriptor(id)?, |_, _, _, _| async {
        Err(forge_provider_api::ProviderError::Cancelled)
    })
    .with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources);
        async { Ok(()) }
    });
    providers.session(crate::with_models(native)?);
    let host = crate::service_with(&providers);
    let client = Client::new(&host);
    let (session, _) = client.open_with(options).await?;
    let launch = received
        .recv()
        .await
        .context("missing resource selection")?;
    Ok((client, session, launch))
}

#[tokio::test]
async fn session_catalog_filters_background_work_and_reports_visible_activity() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    test.seed_session_catalog()?;
    let listed = test
        .client
        .call(None, "session.list", json!({"scope":"all"}))
        .await?;
    let rows = listed
        .as_array()
        .context("missing session rows")?
        .iter()
        .filter(|row| row["id"] != test.session)
        .collect::<Vec<_>>();
    assert_eq!(
        rows.iter()
            .map(|row| row["id"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["inherited", "newer", "older"]
    );
    assert_eq!(rows[0]["has_conversation"], true);
    assert_eq!(rows[1]["has_conversation"], false);
    assert_eq!(rows[1]["last_activity_at_ms"], 20);
    assert_eq!(rows[2]["has_conversation"], true);
    assert_eq!(rows[2]["last_activity_at_ms"], 50);
    assert_eq!(rows[2]["artifact_count"], 3);
    test.shutdown().await
}

/// A completed exchange reopens with the provider's interleaved prose, read and accounting.
#[tokio::test]
async fn streamed_history_reopens_in_provider_order_with_final_usage() -> Result<()> {
    use forge_harness::exchange::ExchangeState;
    let mut test = forge_test::Test::new().await?;
    test.provider().turn(streamed_history()?).await?;
    let exchange = test.chat("Read the source").await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let state = test.state.clone();
    test.shutdown().await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify saved ordering through a fresh reader after closing the session"
    )]
    let saved = forge_harness::storage::SqliteStore::read_only(&state.path().join("data"))?
        .load_exchange(&exchange.id)?
        .context("saved exchange missing")?;
    let [turn] = saved.turn.as_slice() else {
        anyhow::bail!("expected one turn")
    };
    assert!(turn.completed_normally());
    let messages = turn
        .messages()
        .iter()
        .map(|message| message.text())
        .collect::<Vec<_>>();
    assert_eq!(messages, ["Inspect the source.", "The answer is 終."]);
    use forge_harness::turn::TurnItem;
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
        TestPromptStep::MessageCompletion {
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
    let original = forge_test::Test::new().await?;
    let root = original.state.clone();
    let session = original.session.clone();
    original.shutdown().await?;
    forge_test::storage::seed_token_history(&root.path().join("data"), &session)?;
    let reader = service();
    reader
        .initialize_services(1, initialize(&root)?)
        .await?
        .result()
        .context("could not reopen history")?;
    let mut client = Client::new(&reader);
    let result = client
        .call(Some(&session), "session.usage.tokens.get", json!({}))
        .await?;
    forge_test_support::protocol::assert_matches_recording("session-token-spend.json", &result);
    reader.sessions.shutdown(Duration::from_secs(2)).await
}

#[tokio::test]
async fn imports_are_atomic_scoped_and_disabled_until_selected() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    host.initialize_services(1, initialize(&root)?)
        .await?
        .result()
        .context("services failed to start")?;
    let source = root.path().join("native.json");
    let original =
        json!({"mcpServers":{"portable":{"command":"node","env":{"TOKEN":"native-token-fixture"}}},
        "apiKey":"provider-authentication-fixture"})
        .to_string();
    std::fs::write(&source, &original)?;
    let preview = client
        .call(
            None,
            "settings.import.preview",
            json!({"kind":"mcp","source":source}),
        )
        .await?;
    assert!(!preview.to_string().contains("native-token-fixture"));
    let id = preview["candidate"][0]["id"]
        .as_str()
        .context("missing import candidate")?;
    let request = json!({"kind":"mcp","source":source, "operation_id":"import",
        "fingerprint":preview["fingerprint"],"selected":[id],"expected_revision":preview["revision"]});
    std::fs::write(&source, original.replace("node", "substitute"))?;
    assert!(
        client
            .call(None, "settings.import.apply", request.clone())
            .await
            .is_err()
    );
    std::fs::write(&source, &original)?;
    let applied = client
        .call(None, "settings.import.apply", request.clone())
        .await?;
    let replay = client.call(None, "settings.import.apply", request).await?;
    assert_eq!(replay["revision"], applied["revision"]);
    let current = client.call(None, "settings.get", json!({})).await?;
    assert_eq!(
        current["catalog"]["mcp"]
            .as_array()
            .context("server catalog")?
            .len(),
        1
    );
    assert_eq!(current["desired"]["mcp"][id], false);
    assert!(!current.to_string().contains("native-token-fixture"));
    assert!(
        !current
            .to_string()
            .contains("provider-authentication-fixture")
    );
    let other = tempfile::tempdir()?;
    let unrelated = client
        .call(None, "settings.get", json!({"workspace":other.path()}))
        .await?;
    assert_eq!(unrelated["catalog"]["mcp"], json!([]));
    client
        .call(
            None,
            "settings.mcp.set_enabled",
            json!({
                "name":"portable","resource_id":id,"scope":"workspace","enabled":true
            }),
        )
        .await?;
    let selected = client.call(None, "settings.get", json!({})).await?;
    assert_eq!(selected["desired"]["mcp"][id], true);
    assert_eq!(std::fs::read_to_string(source)?, original);
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}
