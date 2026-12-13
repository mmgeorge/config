use super::{Client, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::protocol::CommandCompletionState;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::{
    ConfigurationState, ConfigureSession, PermissionChange, SetPermission,
};
use forge_harness::{
    exchange::{Exchange, ExchangeState},
    storage::SqliteStore,
};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::{
    Test,
    checks::Command,
    provider::{ChildPrompt, HeldTurn, activity, address, call_tool, held_provider, message, step},
};
const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnCompletionReason::Normal,
};
use forge_checks::explicit::{Builtin, Definition};
use forge_harness::protocol::{
    session::SessionSnapshot,
    settings::{DeleteCheck, SetCheckIgnored},
};
use serde::{Deserialize, Serialize};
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
    let follow_up = test.queue("Follow up after both checks").await?;
    first.exit(1)?;
    assert_eq!(parked(&test.store, &test.session, 2).await?.id, original.id);
    // The first continuation must leave the user's prompt queued and editable.
    test.withdraw(follow_up).await?;
    second.exit(0)?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
    assert_eq!(exchange.id, original.id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 3);
    assert_eq!(
        exchange
            .response()
            .context("missing final response")?
            .1
            .text(),
        "Saw both checks"
    );
    assert!(
        test.store
            .has_exchange_summary(&test.session, &exchange.id)?
    );
    test.shutdown().await
}

/// Keep the child pending until the parked parent has received the check result.
#[tokio::test]
async fn check_result_continues_while_the_parent_waits_for_a_child() -> Result<()> {
    use forge_provider_api::forge::TurnKind;
    let (test, mut turns, parent_id, child) = parent_with_pending_child().await?;
    let store = &test.store;
    let session = &test.session;
    let result = turns.recv().await.context("check result missing")?;
    assert!(matches!(
        result.request.input.kind(),
        TurnKind::CheckResult { .. }
    ));
    assert_eq!(result.request.scope.exchange_id.as_str(), parent_id);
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
        exchange.turn[1]
            .messages()
            .iter()
            .any(|message| message.text() == "The check passed. I am waiting for the child.")
    );
    test.shutdown().await
}

async fn parent_with_pending_child()
-> Result<(Test, mpsc::UnboundedReceiver<HeldTurn>, String, ChildPrompt)> {
    let providers = crate::MockProvider::default();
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
    client
        .rpc(
            Some(session),
            ConfigureSession::default()
                .subagent_tools(true)
                .subagent_limit(1)?,
        )
        .await?;
    let mut arrivals = test.providers.hold_children();
    client
        .submit(session, "delegate", "Delegate an inspection")
        .await?;
    let parent = turns.recv().await.context("missing parent")?;
    let parent_id = parent.request.scope.exchange_id.as_str().to_owned();
    call_tool(&parent.request, "check_run", step::check_request("first")).await?;
    test.checks.started("first").await?.exit(0)?;

    // Collection reopens child admission. Declining the steer keeps the result owed to this parent.
    offers
        .recv()
        .await
        .context("check result was not offered")?;
    call_tool(
        &parent.request,
        "agent_spawn",
        forge_harness::agent::SpawnAgentRequest {
            profile: Some("worker".into()),
            text: "Inspect the sources".into(),
            access: None,
        },
    )
    .await?;
    let child = arrivals.recv().await.context("missing child")?;
    parent.finish(COMPLETED)?;
    Ok((test, turns, parent_id, child))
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
        .rpc(
            Some(session),
            SessionCommand::goal("start", "Resume over the checked chat turn"),
        )
        .await?;
    client.wait(session, &first).await?;
    client
        .rpc(Some(session), SessionCommand::pause("pause"))
        .await?;
    let mut check = checked_chat(client, session, &mut test.checks).await?;
    let chat = store
        .list_exchange(session)?
        .pop()
        .context("missing chat")?;
    let resumed = client.hold(session).await?;
    let resume = client.rpc(Some(session), SessionCommand::resume("resume-over-check"));
    let collect = async {
        check.cancelled().await?;
        check.exit(0)?;
        Ok::<_, anyhow::Error>(())
    };
    let (response, ()) = tokio::try_join!(resume, collect)?;
    assert_eq!(
        response.state,
        CommandCompletionState::Completed,
        "{response:?}"
    );
    client.wait(session, &resumed).await?;
    let snapshot = client.state(session).await?;
    let task = snapshot
        .session
        .active_task
        .context("missing resumed task")?;
    assert_eq!(task.status(), forge_harness::task::TaskStatus::Running);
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
    let change = client
        .rpc(
            Some(session),
            SetPermission::new(
                "write-scope-while-check-runs",
                PermissionChange::ToggleWriteEnabled,
            ),
        )
        .await?;
    assert_eq!(change.state, ConfigurationState::Completed);
    let replay = client.wait(session, &replacement).await?;
    assert!(replay.contains("Inspect startup"), "{replay}");
    let snapshot = client.state(session).await?;
    assert_eq!(
        snapshot.session.access.write_access,
        forge_harness::session::WriteScope::Off
    );
    check.exit(0)?;
    client.cancel_turn(session).await?;
    test.shutdown().await
}

#[derive(Debug, Deserialize, PartialEq, Serialize)]
struct CheckFile {
    checks: Vec<LegacyCheck>,
    #[serde(skip_serializing_if = "Option::is_none")]
    other: Option<OtherSettings>,
    #[serde(skip_serializing_if = "Option::is_none")]
    branch_prefix: Option<String>,
}

#[derive(Debug, Deserialize, PartialEq, Serialize)]
struct OtherSettings {
    setting: bool,
}

#[derive(Debug, Deserialize, PartialEq, Serialize)]
struct LegacyCheck {
    #[serde(flatten)]
    definition: Definition,
    #[serde(skip_serializing_if = "Option::is_none")]
    ignore: Option<bool>,
}

impl CheckFile {
    fn new(first: Definition, second: &str) -> Result<Self> {
        Ok(Self {
            checks: vec![
                LegacyCheck {
                    definition: first,
                    ignore: None,
                },
                LegacyCheck {
                    definition: Definition::for_builtin(second, Builtin::RustNextest)?,
                    ignore: Some(true),
                },
            ],
            other: None,
            branch_prefix: None,
        })
    }

    // The check writer hashes the document in map order.
    fn canonical_bytes(&self) -> Result<Vec<u8>> {
        Ok(serde_json::to_vec(&serde_json::to_value(self)?)?)
    }
}

/// Delete only the named check at the revision the editor confirmed.
#[tokio::test]
async fn check_deletion_preserves_other_definitions_and_rejects_stale_requests() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::create_dir(fixture.path().join(".forge"))?;
    let mut original = CheckFile::new(
        Definition::for_builtin("keep", Builtin::RustNextest)?,
        "remove",
    )?;
    original.other = Some(OtherSettings { setting: true });
    let source = original.canonical_bytes()?;
    let revision = forge_plan::digest(&source);
    std::fs::write(&path, &source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let snapshot: SessionSnapshot =
        serde_json::from_value(opened.result().context("session result missing")?.clone())?;
    let session_id = &snapshot.session.id;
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
        let result = client
            .rpc(
                Some(session_id),
                DeleteCheck {
                    check_id: check_id.into(),
                    expected_revision: expected_revision.into(),
                },
            )
            .await;
        if let Some(error) = error {
            let failure = result.err().context("unexpected deletion")?;
            assert!(format!("{failure:#}").contains(error), "{failure:#}");
            assert_eq!(std::fs::read(&path)?, source);
        } else {
            result?;
        }
    }
    original.checks.remove(1);
    let saved: CheckFile = serde_json::from_slice(&std::fs::read(&path)?)?;
    assert_eq!(saved, original);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Ignoring a check changes the execution catalog without writing the workspace definition.
#[tokio::test]
async fn check_ignore_updates_preferences_and_execution_catalog() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let legacy = fixture.path().join(".forge.json");
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    let mut file = CheckFile::new(Definition::build("build", vec!["unused".into()])?, "tests")?;
    let shared_config = file.canonical_bytes()?;
    file.branch_prefix = Some("work/".into());
    let legacy_source = file.canonical_bytes()?;
    std::fs::write(&legacy, &legacy_source)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, _) = client.open_with(initialize(&fixture)?).await?;
    let session = session.as_str();
    let hold = client.hold_turn(session).await?;
    let revision = forge_plan::digest(&shared_config);
    let toggle = |ignore| SetCheckIgnored {
        check_id: "build".into(),
        expected_revision: revision.clone(),
        ignore,
    };
    for ignore in [true, false, true] {
        let catalog = client.rpc(Some(session), toggle(ignore)).await?;
        assert_eq!(catalog.definitions[0].ignore, ignore);
        assert!(!catalog.definitions[1].ignore);
        assert_eq!(
            catalog.snapshot.explicit.context("missing checks")?.len(),
            if ignore { 1 } else { 2 }
        );
        assert_eq!(catalog.revision, revision);
        assert!(!path.exists());
        assert_eq!(std::fs::read(&legacy)?, legacy_source);
    }
    #[cfg(unix)]
    {
        let shared = tempfile::tempdir()?;
        std::fs::write(shared.path().join("checks.json"), &shared_config)?;
        std::os::unix::fs::symlink(shared.path(), fixture.path().join(".forge"))?;
        let catalog = client.rpc(Some(session), toggle(false)).await?;
        assert!(!catalog.definitions[0].ignore);
        assert_eq!(std::fs::read(&path)?, shared_config);
    }
    client.release(session, &hold).await?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}
