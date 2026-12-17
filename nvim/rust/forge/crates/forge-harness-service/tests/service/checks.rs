use super::projection::{Transcript, text};
use super::{Client, initialize, service, settled};
use forge_harness::error::{Context, Result};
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
use forge_provider_api::forge::{CheckResult, CheckResultState};
use forge_provider_api::{
    AdapterActivity, ProviderFailure, ProviderFailureKind, ProviderOperation, TestMessageContent,
    TurnMetadataEvent,
};
use forge_test::{
    Test,
    checks::Command,
    provider::{ChildPrompt, HeldTurn, activity, address, call_tool, held_provider, message, step},
};
const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnCompletionReason::Normal,
};
use forge_checks::explicit::{Builtin, Definition};
use forge_checks::request::{DefinitionDetails, DefinitionList, RunToolRequest};
use forge_harness::protocol::{
    session::SessionSnapshot,
    settings::{DeleteCheck, SetCheckIgnored},
};
use serde::{Deserialize, Serialize};
use std::time::Duration;
use tokio::sync::mpsc;

/// Read the other workspace's catalog instead of the calling session's catalog.
#[tokio::test]
async fn cross_workspace_check_catalog_uses_target_definitions() -> Result<()> {
    let target = cross_workspace_check_target()?;
    let (mut test, mut turns) = cross_workspace_check_session().await?;
    test.submit("List the other workspace's checks").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let catalog: CatalogReply = forge_test::provider::query_tool(
        &turn.request,
        "check_definition_list",
        DefinitionList {
            workspace: Some(target.path().into()),
        },
    )
    .await?;
    assert_eq!(
        catalog
            .definitions
            .into_iter()
            .map(|check| check.name)
            .collect::<Vec<_>>(),
        ["target-build"]
    );
    let details: DefinitionReply = forge_test::provider::query_tool(
        &turn.request,
        "check_definition_details",
        DefinitionDetails {
            check: "target-build".into(),
            workspace: Some(target.path().into()),
        },
    )
    .await?;
    assert_eq!(details.definition.name(), "target-build");
    turn.finish(COMPLETED)?;
    test.shutdown().await
}

/// Run the target's definition and deliver its result to the requesting exchange.
#[tokio::test]
async fn cross_workspace_check_runs_in_target_and_delivers_to_requester() -> Result<()> {
    let target = cross_workspace_check_target()?;
    let (mut test, mut turns) = cross_workspace_check_session().await?;
    test.client
        .rpc(
            Some(&test.session),
            SetPermission::new("allow", PermissionChange::ToggleYolo),
        )
        .await?;
    let prompt = test.submit("Run the target check").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let started: StartedReply = forge_test::provider::query_tool(
        &turn.request,
        "check_run",
        cross_workspace_invocation(target.path()),
    )
    .await?;
    let command = test.checks.started("target-build").await?;
    assert_eq!(
        command.directory.canonicalize()?,
        target.path().canonicalize()?
    );
    let exchange = turn.request.scope.exchange_id.clone();
    turn.finish(COMPLETED)?;
    command.exit(0)?;
    let result = turns.recv().await.context("missing check result")?;
    assert_eq!(result.request.scope.exchange_id, exchange);
    let forge_provider_api::forge::TurnKind::CheckResult { result: delivered } =
        result.request.input.kind()
    else {
        forge_harness::bail!("expected a check result continuation");
    };
    assert_eq!(delivered.run_id, started.run_id);
    result.finish(COMPLETED)?;
    test.settled(&prompt).await?;
    test.shutdown().await
}

/// Refuse a repository-defined build when writes are disabled, even with approval bypassed.
#[tokio::test]
async fn cross_workspace_check_respects_write_off() -> Result<()> {
    let target = cross_workspace_check_target()?;
    let (mut test, mut turns) = cross_workspace_check_session().await?;
    for (id, change) in [
        ("allow", PermissionChange::ToggleYolo),
        ("no-writes", PermissionChange::ToggleWriteEnabled),
    ] {
        test.client
            .rpc(Some(&test.session), SetPermission::new(id, change))
            .await?;
    }
    test.submit("Try to run the target check").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let reply = call_tool(
        &turn.request,
        "check_run",
        cross_workspace_invocation(target.path()),
    )
    .await?;
    assert!(
        reply.is_failure() && reply.text.contains("not authorized"),
        "{}",
        reply.text
    );
    turn.finish(COMPLETED)?;
    test.shutdown().await
}

#[derive(Deserialize)]
struct CatalogReply {
    definitions: Vec<CatalogEntry>,
}

#[derive(Deserialize)]
struct CatalogEntry {
    name: String,
}

#[derive(Deserialize)]
struct DefinitionReply {
    definition: Definition,
}

#[derive(Deserialize)]
struct StartedReply {
    run_id: String,
    superseded_run_id: Option<String>,
}

#[derive(Deserialize)]
struct CheckStatus {
    state: forge_checks::CheckState,
}

#[derive(Serialize)]
struct CheckQuery<'a> {
    run_id: &'a str,
}

fn cross_workspace_check_target() -> Result<tempfile::TempDir> {
    let target = tempfile::tempdir()?;
    std::fs::create_dir(target.path().join(".forge"))?;
    let definition = Definition::build("target-build", vec!["target-build".into()])?;
    let config = forge_checks::config::CheckDocument {
        source_revision: String::new(),
        checks: forge_checks::config::SavedChecks::List(vec![definition]),
    };
    std::fs::write(
        target.path().join(forge_checks::config::CHECK_CONFIG_PATH),
        serde_json::to_vec(&config)?,
    )?;
    Ok(target)
}

async fn cross_workspace_check_session() -> Result<(Test, mpsc::UnboundedReceiver<HeldTurn>)> {
    let providers = crate::MockProvider::default();
    let (provider, turns) = held_provider(super::descriptor());
    providers.session(crate::with_models(provider)?);
    let test = Test::new()
        .provider(providers)
        .checks(["local-build", "target-build"])
        .await?;
    Ok((test, turns))
}

fn cross_workspace_invocation(workspace: &std::path::Path) -> RunToolRequest {
    RunToolRequest {
        workspace: Some(workspace.into()),
        check: "target-build".into(),
        operation: forge_checks::explicit::Operation::Run,
        select: forge_checks::explicit::Selector::All,
    }
}

/// Keep a third identical request queued until the first command actually exits.
#[tokio::test]
async fn duplicate_checks_replace_running_and_queued_requests() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (provider, mut turns) = held_provider(super::descriptor());
    provider.with_steering(|_| async { Err(forge_provider_api::ProviderError::NotConsumed) });
    providers.session(crate::with_models(provider)?);
    let mut test = Test::new().provider(providers).checks(["local-build"]).await?;
    let prompt = test.submit("Verify the latest changes").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let start = || {
        forge_test::provider::query_tool::<StartedReply>(
            &turn.request,
            "check_run",
            step::check_request("local-build"),
        )
    };
    let first = start().await?;
    let mut running = test.checks.started("local-build").await?;
    let second = start().await?;
    assert_eq!(second.superseded_run_id.as_ref(), Some(&first.run_id));
    running.cancelled().await?;
    let status: CheckStatus = forge_test::provider::query_tool(
        &turn.request,
        "check_status",
        CheckQuery {
            run_id: &second.run_id,
        },
    )
    .await?;
    assert_eq!(status.state, forge_checks::CheckState::Pending);
    let third = start().await?;
    assert_eq!(third.superseded_run_id.as_ref(), Some(&second.run_id));
    turn.finish(COMPLETED)?;
    let queued = delivered_check(&mut turns, &second).await?;
    assert_eq!(queued.state, CheckResultState::Cancelled);
    let reason = queued.checks[0].error.as_ref().context("missing reason")?;
    assert!(reason.contains(&third.run_id), "{reason}");
    running.exit(0)?;
    let original = delivered_check(&mut turns, &first).await?;
    assert_eq!(original.state, CheckResultState::Cancelled);
    let reason = original.checks[0].error.as_ref().context("missing reason")?;
    assert!(reason.contains(&second.run_id), "{reason}");
    test.checks.started("local-build").await?.exit(0)?;
    let final_result = delivered_check(&mut turns, &third).await?;
    assert_eq!(final_result.state, CheckResultState::Passed);
    test.settled(&prompt).await?;
    test.shutdown().await
}

/// Read a check result from its continuation before allowing the exchange to resume.
async fn delivered_check(
    turns: &mut mpsc::UnboundedReceiver<HeldTurn>,
    started: &StartedReply,
) -> Result<CheckResult> {
    let turn = turns.recv().await.context("missing check continuation")?;
    let result = turn
        .request
        .input
        .check_results()
        .next()
        .context("missing check result")?
        .clone();
    assert_eq!(result.run_id, started.run_id);
    turn.finish(COMPLETED)?;
    Ok(result)
}

/// Observe the gap between native turns before releasing the next result.
async fn parked(store: &SqliteStore, session: &str, turns: usize) -> Result<Exchange> {
    loop {
        let mut exchanges = store.list_exchange(session)?;
        forge_harness::ensure!(
            exchanges.len() <= 1,
            "a continuation opened another exchange"
        );
        if let Some(exchange) = exchanges.pop() {
            forge_harness::ensure!(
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

/// Keep the last completed answer when the check continuation fails without answering.
#[tokio::test]
async fn failed_check_follow_up_preserves_the_interim_answer() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (provider, mut turns) = held_provider(super::descriptor());
    providers.session(crate::with_models(provider)?);
    let mut test = Test::new().provider(providers).checks(["verify"]).await?;
    test.client
        .rpc(
            Some(&test.session),
            SetPermission::new("allow", PermissionChange::ToggleYolo),
        )
        .await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let prompt = test.submit("Make the edit").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let started: StartedReply =
        forge_test::provider::query_tool(&turn.request, "check_run", step::check_request("verify"))
            .await?;
    let check = test.checks.started("verify").await?;
    for event in message(
        &address(&turn.request.scope),
        "interim",
        Some(TestMessageContent::Response),
        "The edit is ready.",
    ) {
        turn.sink.send_wait(activity(event)?).await?;
    }
    turn.finish(COMPLETED)?;
    let waiting = parked(&test.store, &test.session, 1).await?;
    assert!(waiting.response().is_none());
    check.exit(0)?;
    let follow_up = turns.recv().await.context("missing check follow-up")?;
    let forge_provider_api::forge::TurnKind::CheckResult { result } =
        follow_up.request.input.kind()
    else {
        forge_harness::bail!("expected a check result continuation");
    };
    assert_eq!(result.run_id, started.run_id);
    for event in message(
        &address(&follow_up.request.scope),
        "progress",
        Some(TestMessageContent::Commentary),
        "Reading the check result.",
    ) {
        follow_up.sink.send_wait(activity(event)?).await?;
    }
    follow_up
        .sink
        .send_wait(AdapterActivity::Turn {
            thread_id: follow_up.request.thread_id.clone(),
            turn_id: follow_up.request.turn_id.clone(),
            event: TurnMetadataEvent::Error {
                error: ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Runtime,
                ),
                message: None,
            },
        })
        .await?;
    follow_up.finish(COMPLETED)?;
    let exchange = test.settled(&prompt).await?;
    transcript.reopen().await?;
    let saved = text(&transcript.snapshot().await?);
    assert_eq!(saved.matches("The edit is ready.").count(), 1, "{saved}");
    assert!(
        saved.contains("Provider turn error: provider TurnStart failed: Runtime"),
        "{saved}"
    );
    assert!(!saved.contains("Reading the check result."), "{saved}");
    assert_eq!(
        exchange
            .response()
            .context("missing fallback answer")?
            .1
            .text(),
        "The edit is ready."
    );
    test.wait_idle().await?;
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
    providers.session(provider.with_models(vec![forge_test::model("mock-model")]));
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
        Ok::<_, forge_harness::HarnessError>(())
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
    original.checks[0].ignore = Some(false);
    let source = serde_json::to_vec(&original)?;
    let revision = forge_plan::digest(&source);
    std::fs::write(&path, &source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let snapshot: SessionSnapshot = opened.decode_result()?.context("session result missing")?;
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
    original.other = None;
    original.checks[0].ignore = None;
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
    let shared_config = serde_json::to_vec(&file)?;
    file.branch_prefix = Some("work/".into());
    let legacy_source = serde_json::to_vec(&file)?;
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
