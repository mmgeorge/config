use super::{Client, coordination::hold_children, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{
    checks::{
        CheckCommandExecutor,
        adapter::{AdapterError, AdapterProcesses, ProcessSpec, RunExit},
    },
    exchange::{Exchange, ExchangeState},
    storage::SqliteStore,
};
use serde_json::{Value, json};
use std::{sync::Arc, time::Duration};
use tokio::sync::{mpsc, oneshot};

/// Hold only command execution so the real owner admits, collects, and delivers each run.
struct Commands(mpsc::UnboundedSender<Command>);

struct Command {
    program: String,
    finish: oneshot::Sender<i32>,
    cancelled: oneshot::Receiver<()>,
}

#[async_trait::async_trait]
impl CheckCommandExecutor for Commands {
    async fn execute(
        &self,
        processes: &AdapterProcesses,
        command: ProcessSpec<'_>,
    ) -> Result<RunExit, AdapterError> {
        let (finish, mut finished) = oneshot::channel();
        let (cancel, cancelled) = oneshot::channel();
        self.0
            .send(Command {
                program: command.program.into(),
                finish,
                cancelled,
            })
            .map_err(|_| AdapterError::Cancelled)?;
        tokio::select! {
            result = &mut finished => {
                let code = result.map_err(|_| AdapterError::Cancelled)?;
                Ok(RunExit { code: Some(code), success: code == 0 })
            }
            () = processes.cancelled() => {
                let _ = cancel.send(());
                // Cancellation can precede collection while a process owner drains output.
                let _ = finished.await;
                Err(AdapterError::Cancelled)
            }
        }
    }
}

/// Give each check a distinct argv so the test can identify concurrent runs.
fn check_service(
    root: &tempfile::TempDir,
) -> Result<(
    forge_harness_service::HarnessService,
    mpsc::UnboundedReceiver<Command>,
)> {
    let definitions = ["first", "second"].map(|name| {
        json!({
            "name":name, "command":{"type":"build","run":{"select":[{"type":"all","argv":[name]}]}}
        })
    });
    std::fs::create_dir(root.path().join(".forge"))?;
    std::fs::write(
        root.path().join(forge_checks::config::CHECK_CONFIG_PATH),
        serde_json::to_vec(&json!({"checks":definitions}))?,
    )?;
    let (commands, receiver) = mpsc::unbounded_channel();
    let mut host = service();
    host.sessions = host
        .sessions
        .with_check_commands(Arc::new(Commands(commands)));
    Ok((host, receiver))
}

/// Request an explicit check through the provider's authenticated tool callback.
fn run(name: &str) -> Value {
    json!({"kind":"tool_call","name":"check_run","arguments":{
        "check":name,"operation":"run","select":{"type":"all"}
    }})
}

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
    let root = tempfile::tempdir()?;
    let (host, mut commands) = check_service(&root)?;
    let mut client = Client::new(&host);
    let (session, store) = client.open_with(initialize(&root)?).await?;
    client
        .script(
            &session,
            json!([
                run("first"),run("second"),
                {"kind":"message","content":"response","text":"Started checks"}
            ]),
            json!("completed"),
        )
        .await?;
    for text in ["Saw first check", "Saw both checks"] {
        client
            .script(
                &session,
                json!([
                    {"kind":"message","content":"response","text":text}
                ]),
                json!("completed"),
            )
            .await?;
    }
    client.submit(&session, "start", "Run both checks").await?;
    let mut first = commands.recv().await.context("missing first check")?;
    let mut second = commands.recv().await.context("missing second check")?;
    if first.program == "second" {
        std::mem::swap(&mut first, &mut second);
    }
    assert_eq!(first.program, "first");
    assert_eq!(second.program, "second");
    let original = parked(&store, &session, 1).await?;
    first.finish.send(1).unwrap();
    assert_eq!(parked(&store, &session, 2).await?.id, original.id);
    second.finish.send(0).unwrap();
    let exchange = settled(&store, &session, 1).await?.remove(0);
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
    let history =
        forge_harness_storage::database::HistoryConnection::read_only(&root.path().join("data"))?;
    let summary_count: i64 = history.query_row(
        "SELECT count(*) FROM exchange_summary WHERE exchange_id = ?1",
        [&exchange.id],
        |row| row.get(0),
    )?;
    assert_eq!(summary_count, 1);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Keep the child pending until the parked parent has received the check result.
#[tokio::test]
async fn check_result_continues_while_the_parent_waits_for_a_child() -> Result<()> {
    use forge_provider_api::{
        forge::TurnKind,
        turn::{TurnCompletionReason, TurnOutcome},
    };
    use forge_provider_fixtures::{activity, address, call_tool, held_provider, message};
    const COMPLETED: TurnOutcome = TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    };

    let root = tempfile::tempdir()?;
    let (host, mut commands) = check_service(&root)?;
    let mut client = Client::new(&host);
    let (provider, mut turns) = held_provider(super::descriptor());
    let (offered, mut offers) = mpsc::unbounded_channel();
    provider.with_steering(move |_| {
        let _ = offered.send(());
        async { Err(forge_provider_api::ProviderError::NotConsumed) }
    });
    let registration = super::install(&root, provider)?;
    let (session, store) = client.open_with(initialize(&root)?).await?;
    client
        .call(
            Some(&session),
            "session.active.configure",
            json!({"subagent_tools":true,"subagent_limit":1}),
        )
        .await?;
    drop(registration);
    let (_registration, mut arrivals) = hold_children(&root);
    client
        .submit(&session, "delegate", "Delegate an inspection")
        .await?;
    let parent = turns.recv().await.context("missing parent")?;
    let parent_id = parent.request.scope.exchange_id.as_str().to_owned();
    let started = call_tool(
        &parent.request,
        "check_run",
        run("first")["arguments"].take(),
    )
    .await?;
    assert!(started["run_id"].is_string(), "{started}");
    commands
        .recv()
        .await
        .context("missing check")?
        .finish
        .send(0)
        .unwrap();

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
            .list_agent_task(&session)?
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
    assert_eq!(parked(&store, &session, 2).await?.id, parent_id);
    child.release().await?;
    let report = turns.recv().await.context("child report missing")?;
    assert!(matches!(
        report.request.input.kind(),
        TurnKind::ChildResults
    ));
    assert_eq!(report.request.input.child_results().len(), 1);
    report.finish(COMPLETED)?;
    let exchange = settled(&store, &session, 1).await?.remove(0);
    assert_eq!(exchange.id, parent_id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 3);
    assert!(
        serde_json::to_string(&exchange)?.contains("The check passed. I am waiting for the child.")
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Leave a check in flight while the service interrupts its requesting turn.
async fn checked_chat(
    client: &mut Client<'_>,
    session: &str,
    commands: &mut mpsc::UnboundedReceiver<Command>,
) -> Result<Command> {
    client
        .script(
            session,
            json!([run("first"),{"kind":"barrier","id":"chat"}]),
            json!("completed"),
        )
        .await?;
    client.submit(session, "chat", "Inspect startup").await?;
    client.wait(session, "chat").await?;
    commands.recv().await.context("missing chat check")
}

/// Resume the goal even when the replaced chat still owes a cancelled check result.
#[tokio::test]
async fn resume_over_a_turn_with_cancelled_checks_starts_the_task() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (host, mut commands) = check_service(&root)?;
    let mut client = Client::new(&host);
    let (session, store) = client.open_with(initialize(&root)?).await?;
    let first = client.hold(&session).await?;
    client
        .call(
            Some(&session),
            "session.active.goal.set",
            json!({"operation_id":"start","text":"Resume over the checked chat turn"}),
        )
        .await?;
    client.wait(&session, &first).await?;
    client
        .call(
            Some(&session),
            "session.active.goal.pause",
            json!({"operation_id":"pause"}),
        )
        .await?;
    let check = checked_chat(&mut client, &session, &mut commands).await?;
    let chat = store
        .list_exchange(&session)?
        .pop()
        .context("missing chat")?;
    let resumed = client.hold(&session).await?;
    let resume = client.call(
        Some(&session),
        "session.active.command.apply",
        json!({"operation_id":"resume-over-check","action":"resume"}),
    );
    let collect = async {
        check.cancelled.await?;
        check.finish.send(0).unwrap();
        Ok::<_, anyhow::Error>(())
    };
    let (response, ()) = tokio::try_join!(resume, collect)?;
    assert_ne!(response["state"], "failed", "{response}");
    client.wait(&session, &resumed).await?;
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "running"
    );
    assert_ne!(
        store
            .load_exchange(&chat.id)?
            .context("chat disappeared")?
            .state(),
        ExchangeState::Failed
    );
    client.cancel_turn(&session).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Accept the replacement prompt before the check worker finishes collection.
#[tokio::test]
async fn write_scope_restart_does_not_wait_for_check_collection() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (host, mut commands) = check_service(&root)?;
    let mut client = Client::new(&host);
    let (session, _) = client.open_with(initialize(&root)?).await?;
    let check = checked_chat(&mut client, &session, &mut commands).await?;
    let replacement = client.hold(&session).await?;
    let change = client.call(Some(&session),"session.active.permission.set",
        json!({"operation_id":"write-scope-while-check-runs","change":{"kind":"toggle_write_enabled"}})).await?;
    assert_eq!(change["state"], "completed");
    let replay = client.wait(&session, &replacement).await?;
    assert!(
        replay["prompt"]
            .as_str()
            .unwrap_or_default()
            .contains("Inspect startup"),
        "{replay}"
    );
    assert_eq!(
        client.state(&session).await?["session"]["access"]["write_access"],
        "off"
    );
    check.finish.send(0).unwrap();
    client.cancel_turn(&session).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    client
        .mock(session, json!({"operation":"release","id":hold["id"]}))
        .await?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}
