//! Exercise persisted settings and saved history through the service router.
use super::{Client, initialize, service};
use anyhow::{Context, Result};
use serde_json::json;
use std::time::Duration;

#[tokio::test]
async fn saved_body_pages_keep_markdown_prefixes_and_unopened_bodies_deferred() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "seed a malformed neighboring body in the disposable history"
    )]
    let connection = rusqlite::Connection::open(forge_harness::storage::state::database(
        &test.state.path().join("data"),
    ))?;
    connection.execute(
        "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
             body_stream_id, body_end_byte, body_text)
         VALUES (2, ?1, 11, 9, 'Deferred notice', '/other',
             'deferred-notice', 1, CAST(X'FF' AS TEXT));",
        [&test.session],
    )?;
    let edge = forge_harness::buffer::sections::PAGE_BYTES - 1;
    let prefix = format!("Beginning\n{}", "a".repeat(edge - "Beginning\n".len()));
    let source = format!("{prefix}💡\n\nlast line");
    connection.execute(
        "INSERT INTO notice (id, session_id, display_at_ms, kind, heading, path,
             body_stream_id, body_end_byte, body_text)
         VALUES (1, ?3, 10, 9, 'Paged notice', '/paged', 'paged-notice', ?1, ?2)",
        rusqlite::params![i64::try_from(source.len())?, source, test.session],
    )?;

    drop(connection);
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
    let providers = crate::MockProvider::default();
    use forge_provider_api::session::McpTransport;
    use forge_test::provider::EventFixtureProvider;
    let catalog = forge_test::provider::catalog();
    for registration in catalog
        .descriptors()
        .into_iter()
        .filter(|entry| entry.selectable)
    {
        let root = tempfile::tempdir()?;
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
        let antigravity = registration.id.as_str() == "antigravity";
        if antigravity {
            servers["legacy"] = json!({"type":"sse","url":"http://localhost/events"});
            servers["supported"] = json!({"type":"http","url":"http://localhost/mcp"});
        }
        std::fs::write(
            rules.join("mcp.json"),
            json!({"mcpServers":servers}).to_string(),
        )?;
        std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
        let mut options = initialize(&root)?;
        options.provider.kind = registration.id.clone();
        let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
        let native =
            EventFixtureProvider::new(catalog.descriptor(&registration.id)?, |_, _, _, _| async {
                Err(forge_provider_api::ProviderError::Cancelled)
            })
            .with_session_open(move |request| {
                let _ = sent.send(request.configuration.resources);
                async { Ok(()) }
            });
        providers.session(crate::with_models(native)?);
        let host = crate::service_with(&providers);
        let mut client = Client::new(&host);
        let (session, _) = client.open_with(options).await?;
        let launch = received
            .recv()
            .await
            .context("missing resource selection")?;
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
        assert!(
            !launch
                .mcp
                .iter()
                .any(|server| server.name == "missing" || server.name == "legacy")
        );
        let status = client
            .call(
                Some(&session),
                "session.active.provider.mcp.list",
                json!({}),
            )
            .await?;
        assert!(!status.to_string().contains("private-fixture"));
        let rows = status.as_array().context("missing MCP catalog")?;
        let missing = rows
            .iter()
            .find(|row| row["name"] == "missing")
            .context("missing credential failure")?;
        assert_eq!(missing["status"], "unavailable");
        if antigravity {
            assert!(launch.mcp.iter().any(|server| server.name == "supported"));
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
                    format!("{error:#}")
                        .contains("unsupported provider capability: ResourceSelection"),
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
            let legacy = rows
                .iter()
                .find(|row| row["name"] == "legacy")
                .context("missing SSE warning")?;
            assert_eq!(legacy["status"], "unavailable");
            assert!(legacy["status_detail"].to_string().contains("legacy SSE"));
        }
        host.sessions.shutdown(Duration::from_secs(2)).await?;
    }
    Ok(())
}

/// Session listing distinguishes real conversation history from unused recall entries.
#[tokio::test]
async fn session_catalog_filters_background_work_and_reports_visible_activity() -> Result<()> {
    use forge_harness::{plan::PlanState, storage::state};
    use forge_harness_storage::state_code::StateCode;
    let mut test = forge_test::Test::new().await?;
    {
        #[expect(
            clippy::disallowed_methods,
            reason = "seed saved and inherited conversations with deliberately different creation and activity clocks"
        )]
        let mut db = rusqlite::Connection::open(state::database(&test.state.path().join("data")))?;
        let tx = db.transaction()?;
        for (id, kind, created, updated, parent) in [
            ("older", 0, 10, 90, None),
            ("newer", 0, 20, 30, None),
            ("background", 2, 40, 50, None),
            ("inherited", 5, 25, 25, Some("older")),
        ] {
            tx.execute("INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
                 SELECT ?1, workspace_path, ?1, ?2, ?3, provider, settings, 0, ?4, ?5 FROM session WHERE id=?6",
                 rusqlite::params![id,kind,parent,created,updated,test.session])?;
        }
        tx.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
             VALUES (1, 'older', 3, 10, 50, 0), (2, 'older', 1, 60, NULL, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 2, 'mock', 4, 60, 70);
             INSERT INTO fork (session_id, state) VALUES ('inherited', 5);
             INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'newer', 1);",
        )?;
        for (id, state) in [
            ("accepted", PlanState::Accepted),
            ("review", PlanState::AwaitingReview),
            ("cancelled", PlanState::Cancelled),
            ("rejected", PlanState::Rejected),
            ("draft", PlanState::Generating),
        ] {
            tx.execute("INSERT INTO plan (id, session_id, title, state, draft_revision) VALUES (?1,'older',?1,?2,1)",rusqlite::params![id,StateCode(state)])?;
        }
        tx.commit()?;
    }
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
    test.provider()
        .turn([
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
        .await?;
    test.client
        .submit(&test.session, "inspect", "Read the source")
        .await?;
    let exchange = super::settled(&test.store, &test.session, 1)
        .await?
        .remove(0);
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

/// Read an existing managed tree without starting a child provider for each archived turn.
#[tokio::test]
async fn session_token_spend_matches_editor_recording() -> Result<()> {
    use forge_harness::storage::state;
    let original = forge_test::Test::new().await?;
    let root = original.state.clone();
    let session = original.session.clone();
    original.shutdown().await?;
    {
        #[expect(
            clippy::disallowed_methods,
            reason = "seed historical usage while the session owner is closed"
        )]
        let mut connection =
            rusqlite::Connection::open(state::database(&root.path().join("data")))?;
        let transaction = connection.transaction()?;
        for (id, parent) in [
            ("child", Some(session.as_str())),
            ("nested", Some("child")),
            ("unrelated", None),
        ] {
            transaction.execute(
                "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
                 SELECT ?1, workspace_path, ?1, ?2, ?3, provider, settings, 0, 1, 1 FROM session WHERE id=?4",
                rusqlite::params![id, if parent.is_some() { 4 } else { 0 }, parent, session],
            )?;
            if parent.is_some() {
                transaction.execute(
                    "INSERT INTO subagent (session_id, profile, model_id, service_tier, source,
                        instructions, forked, reasoning_effort, approval_mode, write_access)
                     VALUES (?1, 'worker', 'mock', 0, 'model', '', 0, 'medium', 'ask', 'read_only')", [id])?;
            }
        }
        for (id, owner, input, output) in [
            (1, session.as_str(), 52_000, Some(8_100)),
            (2, "child", 20_000, Some(2_000)),
            (3, "child", 8_000, None),
            (4, "nested", 4_000, Some(2_300)),
            (5, "unrelated", 18_000, Some(10_000)),
        ] {
            transaction.execute("INSERT INTO exchange (id,session_id,state,opened_at_ms,closed_at_ms,opening_kind) VALUES (?1,?2,3,1,3,0)",rusqlite::params![id,owner])?;
            let mut breakdown = [(None, false); 6];
            breakdown[0] = (Some(input), false);
            breakdown[1] = (output, output.is_none());
            transaction.execute("INSERT INTO turn (id,exchange_id,provider,state,requested_at_ms,started_at_ms,finished_at_ms,usage_breakdown_json)
                VALUES (?1,?1,'mock',4,1,2,3,?2)",rusqlite::params![id,serde_json::to_string(&breakdown)?])?;
        }
        transaction.commit()?;
    }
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
