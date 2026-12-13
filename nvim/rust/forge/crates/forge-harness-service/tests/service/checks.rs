use super::{Client, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{
    exchange::{Exchange, ExchangeState},
    storage::SqliteStore,
};
use forge_test::{Test, checks::Command, provider::step};
use serde_json::{Value, json};
use std::time::Duration;
use tokio::sync::mpsc;

/// Observe the gap between native turns before releasing the next result.
async fn parked(store: &SqliteStore, session: &str, turns: usize) -> Result<Exchange> {
    loop {
        let mut exchanges = store.list_exchange(session)?;
        anyhow::ensure!(
            exchanges.len() <= 1,
            "a continuation opened another exchange"
        );
        if let Some(exchange) = exchanges.pop() {
            anyhow::ensure!(
                !exchange.is_finished(),
                "exchange settled early: {:?}",
                exchange.finalization_error
            );
            if exchange.turn.len() == turns && exchange.is_waiting() {
                return Ok(exchange);
            }
        }
        tokio::task::yield_now().await;
    }
}

/// Settle one exchange after a failure and a success arrive on separate continuations.
#[tokio::test]
async fn separate_check_results_keep_one_exchange_open_across_three_turns() -> Result<()> {
    let mut test = Test::new().checks(["first", "second"]).await?;
    test.provider()
        .turn([
            step::run_check("first"),
            step::run_check("second"),
            step::response("Started checks"),
        ])
        .await?;
    test.provider().respond("Saw first check").await?;
    test.provider().respond("Saw both checks").await?;

    let prompt = test.submit("Run both checks").await?;
    let first = test.checks.started("first").await?;
    let second = test.checks.started("second").await?;
    let original = parked(&test.store, &test.session, 1).await?;
    first.exit(1)?;
    assert_eq!(parked(&test.store, &test.session, 2).await?.id, original.id);
    second.exit(0)?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
    assert_eq!(exchange.id, original.id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 3);
    assert!(
        exchange
            .turn
            .iter()
            .all(|turn| turn.provider().scope.exchange_id.as_str() == exchange.id)
    );
    assert_eq!(
        exchange
            .response()
            .context("missing final response")?
            .1
            .text(),
        "Saw both checks"
    );
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the settled exchange owns its durable summary"
    )]
    let history = forge_harness_storage::database::HistoryConnection::read_only(
        &test.state.path().join("data"),
    )?;
    let summary_count: i64 = history.query_row(
        "SELECT count(*) FROM exchange_summary WHERE exchange_id = ?1",
        [&exchange.id],
        |row| row.get(0),
    )?;
    assert_eq!(summary_count, 1);
    test.shutdown().await
}

/// Keep the child pending until the parked parent has received the check result.
#[tokio::test]
async fn check_result_continues_while_the_parent_waits_for_a_child() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{
        forge::TurnKind,
        turn::{TurnCompletionReason, TurnOutcome},
    };
    use forge_test::provider::{activity, address, call_tool, held_provider, message};
    const COMPLETED: TurnOutcome = TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    };

    let (provider, mut turns) = held_provider(super::descriptor());
    let (offered, mut offers) = mpsc::unbounded_channel();
    provider.with_steering(move |_| {
        let _ = offered.send(());
        async { Err(forge_provider_api::ProviderError::NotConsumed) }
    });
    providers.session(crate::with_models(provider)?);
    let mut test = Test::new().provider(providers).checks(["first"]).await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    client
        .call(
            Some(session),
            "session.active.configure",
            json!({"subagent_tools":true,"subagent_limit":1}),
        )
        .await?;
    let mut arrivals = test.providers.hold_children();
    client
        .submit(session, "delegate", "Delegate an inspection")
        .await?;
    let parent = turns.recv().await.context("missing parent")?;
    let parent_id = parent.request.scope.exchange_id.as_str().to_owned();
    let started = call_tool(&parent.request, "check_run", step::check_request("first")).await?;
    assert!(started["run_id"].is_string(), "{started}");
    test.checks.started("first").await?.exit(0)?;

    // Collection reopens child admission. Declining the steer keeps the result owed to this parent.
    offers
        .recv()
        .await
        .context("check result was not offered")?;
    let spawned = call_tool(
        &parent.request,
        "agent_spawn",
        json!({"profile":"worker","text":"Inspect the sources"}),
    )
    .await?;
    assert!(spawned["agent"]["id"].is_string(), "{spawned}");
    let child = arrivals.recv().await.context("missing child")?;
    parent.finish(COMPLETED)?;
    let result = turns.recv().await.context("check result missing")?;
    assert!(matches!(
        result.request.input.kind(),
        TurnKind::CheckResult { .. }
    ));
    assert_eq!(result.request.scope.exchange_id.as_str(), parent_id);
    assert!(
        store
            .list_agent_task(session)?
            .iter()
            .any(|task| task.completed_at_ms.is_none())
    );
    for event in message(
        &address(&result.request.scope),
        "checked",
        Some(forge_provider_api::TestMessageContent::Response),
        "The check passed. I am waiting for the child.",
    ) {
        result.sink.send_wait(activity(event)?).await?;
    }
    result.finish(COMPLETED)?;
    assert_eq!(parked(store, session, 2).await?.id, parent_id);
    child.release().await?;
    let report = turns.recv().await.context("child report missing")?;
    assert!(matches!(
        report.request.input.kind(),
        TurnKind::ChildResults
    ));
    assert_eq!(report.request.input.child_results().len(), 1);
    report.finish(COMPLETED)?;
    let exchange = settled(store, session, 1).await?.remove(0);
    assert_eq!(exchange.id, parent_id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 3);
    assert!(
        serde_json::to_string(&exchange)?.contains("The check passed. I am waiting for the child.")
    );
    test.shutdown().await
}

/// Leave a check in flight while the service interrupts its requesting turn.
async fn checked_chat(
    client: &mut Client,
    session: &str,
    checks: &mut forge_test::checks::Checks,
) -> Result<Command> {
    client
        .provider(session)
        .turn([step::run_check("first"), step::barrier("chat")])
        .await?;
    client.submit(session, "chat", "Inspect startup").await?;
    client.wait(session, "chat").await?;
    checks.started("first").await
}

/// Resume the goal even when the replaced chat still owes a cancelled check result.
#[tokio::test]
async fn resume_over_a_turn_with_cancelled_checks_starts_the_task() -> Result<()> {
    let mut test = Test::new().checks(["first"]).await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let first = client.hold(session).await?;
    client
        .call(
            Some(session),
            "session.active.goal.set",
            json!({"operation_id":"start","text":"Resume over the checked chat turn"}),
        )
        .await?;
    client.wait(session, &first).await?;
    client
        .call(
            Some(session),
            "session.active.goal.pause",
            json!({"operation_id":"pause"}),
        )
        .await?;
    let mut check = checked_chat(client, session, &mut test.checks).await?;
    let chat = store
        .list_exchange(session)?
        .pop()
        .context("missing chat")?;
    let resumed = client.hold(session).await?;
    let resume = client.call(
        Some(session),
        "session.active.command.apply",
        json!({"operation_id":"resume-over-check","action":"resume"}),
    );
    let collect = async {
        check.cancelled().await?;
        check.exit(0)?;
        Ok::<_, anyhow::Error>(())
    };
    let (response, ()) = tokio::try_join!(resume, collect)?;
    assert_ne!(response["state"], "failed", "{response}");
    client.wait(session, &resumed).await?;
    assert_eq!(
        client.state(session).await?["session"]["active_task"]["status"],
        "running"
    );
    assert_ne!(
        store
            .load_exchange(&chat.id)?
            .context("chat disappeared")?
            .state(),
        ExchangeState::Failed
    );
    client.cancel_turn(session).await?;
    test.shutdown().await
}

/// Accept the replacement prompt before the check worker finishes collection.
#[tokio::test]
async fn write_scope_restart_does_not_wait_for_check_collection() -> Result<()> {
    let mut test = Test::new().checks(["first"]).await?;
    let client = &mut test.client;
    let session = &test.session;

    let check = checked_chat(client, session, &mut test.checks).await?;
    let replacement = client.hold(session).await?;
    let change = client.call(Some(session),"session.active.permission.set",
        json!({"operation_id":"write-scope-while-check-runs","change":{"kind":"toggle_write_enabled"}})).await?;
    assert_eq!(change["state"], "completed");
    let replay = client.wait(session, &replacement).await?;
    assert!(
        replay["prompt"]
            .as_str()
            .unwrap_or_default()
            .contains("Inspect startup"),
        "{replay}"
    );
    assert_eq!(
        client.state(session).await?["session"]["access"]["write_access"],
        "off"
    );
    check.exit(0)?;
    client.cancel_turn(session).await?;
    test.shutdown().await
}

/// Delete only the named check at the revision the editor confirmed.
#[tokio::test]
async fn check_deletion_preserves_other_definitions_and_rejects_stale_requests() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::create_dir(fixture.path().join(".forge"))?;
    let original = json!({
        "checks": [
            {"name": "keep", "builtin": "rust-nextest"},
            {"name": "remove", "builtin": "rust-nextest", "ignore": true}
        ],
        "other": {"setting": true}
    });
    let source = serde_json::to_vec(&original)?;
    let revision = forge_plan::digest(&source);
    std::fs::write(&path, &source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let session_id = opened.result().context("session result missing")?["session"]["id"]
        .as_str()
        .context("session id missing")?;
    let mut client = Client::new(&service);
    for (check_id, expected_revision, error) in [
        (
            "remove",
            "stale",
            Some(".forge/checks.json configuration changed"),
        ),
        ("missing", revision.as_str(), Some("unknown check")),
        ("remove", revision.as_str(), None),
    ] {
        let response = client
            .request(
                Some(session_id),
                "session.active.check.delete",
                json!({"check_id":check_id, "expected_revision":expected_revision}),
            )
            .await?;
        if let Some(error) = error {
            let message = response["error"]["message"].as_str().unwrap_or("");
            assert!(message.contains(error), "{response}");
            assert_eq!(std::fs::read(&path)?, source);
        } else {
            assert!(response.get("error").is_none(), "{response}");
        }
    }
    let mut expected = original;
    expected["checks"].as_array_mut().unwrap().remove(1);
    let saved: Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    assert_eq!(saved, expected);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Ignoring a check changes the execution catalog without writing the workspace definition.
#[tokio::test]
async fn check_ignore_updates_preferences_and_execution_catalog() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let legacy = fixture.path().join(".forge.json");
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    let expected = json!({
        "checks": [
            {"name": "build", "command": {"type": "build", "run": {
                "select": [{"type": "all", "argv": ["unused"]}]
            }}},
            {"name": "tests", "builtin": "rust-nextest", "ignore": true}
        ]
    });
    let legacy_source = serde_json::to_vec(&json!({
        "checks": expected["checks"], "branch_prefix": "work/"
    }))?;
    std::fs::write(&legacy, &legacy_source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let session = opened.result().context("session result missing")?["session"]["id"]
        .as_str()
        .context("session id missing")?;
    let mut client = Client::new(&service);
    service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    let hold = client.hold_turn(session).await?;
    let revision = forge_plan::digest(&serde_json::to_vec(&expected)?);
    let method = "session.active.check.ignore.set";
    let params =
        |ignore: bool| json!({"check_id":"build","expected_revision":revision,"ignore":ignore});
    for ignore in [true, false, true] {
        let catalog = client.call(Some(session), method, params(ignore)).await?;
        assert_eq!(catalog["definitions"][0]["ignore"], ignore);
        assert_eq!(catalog["definitions"][1]["ignore"], false);
        assert_eq!(
            catalog["snapshot"]["explicit"].as_array().unwrap().len(),
            if ignore { 1 } else { 2 }
        );
        assert_eq!(catalog["revision"], revision);
        assert!(!path.exists());
        assert_eq!(std::fs::read(&legacy)?, legacy_source);
    }
    #[cfg(unix)]
    {
        let shared = tempfile::tempdir()?;
        let shared_config = serde_json::to_vec(&expected)?;
        std::fs::write(shared.path().join("checks.json"), &shared_config)?;
        std::os::unix::fs::symlink(shared.path(), fixture.path().join(".forge"))?;
        let catalog = client.call(Some(session), method, params(false)).await?;
        assert_eq!(catalog["definitions"][0]["ignore"], false);
        assert_eq!(std::fs::read(&path)?, shared_config);
    }
    client.release(session, &hold).await?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}
