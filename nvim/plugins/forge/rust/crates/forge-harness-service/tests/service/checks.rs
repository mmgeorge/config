use super::projection::{Transcript, text};
use super::{Client, initialize, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::CommandCompletionState;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::{ConfigurationState, PermissionChange, SetPermission};
use forge_harness::{history::SqliteStore, session::ExchangeState};
use forge_provider_api::forge::{CheckResult, CheckResultState};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_provider_api::{
    AdapterActivity, ProviderFailure, ProviderFailureKind, ProviderOperation, TestMessageContent,
    TurnMetadataEvent,
};
use forge_test::{
    SessionFixture,
    checks::Command,
    provider::{HeldTurn, activity, address, call_tool, held_provider, message, step},
};
const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnCompletionReason::Normal,
};
use forge_checks::explicit::Definition;
use forge_checks::request::{DefinitionDetails, DefinitionList, RunToolRequest};
use forge_harness::protocol::{
    session::SessionSnapshot,
    settings::{DeleteCheck, GetSettings, SetCheckIgnored, UpdateSettings},
};
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_protocol::timeout::{InputTimeout, TimeoutUnit};
use serde::{Deserialize, Serialize};
use std::time::Duration;
use tokio::sync::mpsc;

#[derive(Serialize)]
struct CheckCompletion {}

impl forge_protocol::RpcRequest for CheckCompletion {
    const METHOD: &'static str = "session.active.check.complete";
    type Response = CompletionSnapshot;
}

#[derive(Deserialize)]
struct CompletionSnapshot {
    timeline_revision: u64,
}

/// Observe the updated timeline through the check completion snapshot.
#[tokio::test]
async fn check_completion_returns_snapshot_after_settlement() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let before = test
        .client
        .rpc(Some(&test.session), CheckCompletion {})
        .await?;
    test.provider().respond("Cataloged the boats").await?;
    let exchange = test.chat("Catalog the harbor's boats").await?;

    let snapshot = test
        .client
        .rpc(Some(&test.session), CheckCompletion {})
        .await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert!(snapshot.timeline_revision > before.timeline_revision);
    test.shutdown().await
}

/// Read the other workspace's catalog instead of the calling session's catalog.
#[tokio::test]
async fn cross_workspace_check_catalog_uses_target_definitions() -> Result<()> {
    let target = cross_workspace_check_target()?;
    let (mut test, mut turns) = cross_workspace_check_session().await?;
    test.client
        .rpc(
            Some(&test.session),
            SetPermission::new("read-target", PermissionChange::ToggleReadScope),
        )
        .await?;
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
    std::fs::write(
        target.path().join(".forge/checks.toml"),
        "[[checks]]\nname = 'target-build'\n[checks.command]\ntype = 'build'\n\
         [[checks.command.run.select]]\ntype = 'all'\nargv = ['target-build']\n",
    )?;
    Ok(target)
}

async fn cross_workspace_check_session()
-> Result<(SessionFixture, mpsc::UnboundedReceiver<HeldTurn>)> {
    let providers = crate::MockProvider::default();
    let (provider, turns) = held_provider(super::descriptor());
    providers.session(crate::with_models(provider));
    let test = SessionFixture::builder()
        .provider(providers)
        .checks(["local-build", "target-build"])
        .open()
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

/// Enforce the captured execution limit even after check_run and its provider turn finish.
#[tokio::test]
async fn check_deadline_survives_the_requesting_turn() -> Result<()> {
    let (mut test, mut turns) = cross_workspace_check_session().await?;
    set_tool_timeout(&mut test, 15).await?;
    let prompt = test.submit("Verify the index").await?;
    let turn = turns.recv().await.context("missing provider turn")?;
    let started: StartedReply = forge_test::provider::query_tool(
        &turn.request,
        "check_run",
        step::check_request("local-build"),
    )
    .await?;
    let mut command = test.checks.started("local-build").await?;
    turn.finish(COMPLETED)?;
    parked(&mut test.client, &test.store, &test.session).await?;
    set_tool_timeout(&mut test, 60).await?;

    tokio::time::pause();
    tokio::time::advance(Duration::from_secs(16)).await;
    tokio::time::timeout(Duration::from_secs(1), command.cancelled())
        .await
        .context("the running check lost its 15-second deadline")??;
    tokio::time::resume();
    command.exit(0)?;
    let result = delivered_check(&mut turns, &started).await?;
    assert_eq!(result.state, CheckResultState::Failed);
    let error = result.checks[0]
        .error
        .as_deref()
        .context("missing failure")?;
    assert!(error.contains("execution deadline"), "{error}");
    test.settled(&prompt).await?;
    test.shutdown().await
}

async fn set_tool_timeout(test: &mut SessionFixture, amount: u32) -> Result<()> {
    let session = Some(test.session.as_str());
    let settings = test
        .client
        .rpc(session, GetSettings::default())
        .await?
        .settings()?;
    test.client
        .rpc(
            session,
            UpdateSettings::portable(
                SettingScope::User,
                settings.revision,
                PortableSettings {
                    tool_timeout: Some(InputTimeout {
                        amount,
                        unit: TimeoutUnit::S,
                    }),
                    ..settings.layers.user
                },
            ),
        )
        .await?;
    Ok(())
}

/// Keep a third identical request queued until the first command actually exits.
#[tokio::test]
async fn duplicate_checks_replace_running_and_queued_requests() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (provider, mut turns) = held_provider(super::descriptor());
    provider.with_steering(|_| async {
        Err(forge_provider_api::ProviderError::InputNotConsumed(None))
    });
    providers.session(crate::with_models(provider));
    let mut test = SessionFixture::builder()
        .provider(providers)
        .checks(["local-build"])
        .open()
        .await?;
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
    let reason = original.checks[0]
        .error
        .as_ref()
        .context("missing reason")?;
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
async fn parked(
    client: &mut forge_test::client::Client,
    store: &SqliteStore,
    session: &str,
) -> Result<String> {
    use forge_harness::protocol::input::SessionStatus;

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
            let status = client.state(session).await?.status;
            if matches!(
                status,
                SessionStatus::Working {
                    started_at_ms: None,
                    ..
                }
            ) {
                return Ok(exchange.id);
            }
        }
        tokio::task::yield_now().await;
    }
}

/// Settle one exchange after a failure and a success arrive on separate continuations.
#[tokio::test]
async fn separate_check_results_keep_one_exchange_open_across_three_turns() -> Result<()> {
    let mut test = SessionFixture::builder()
        .checks(["first", "second"])
        .open()
        .await?;
    test.provider()
        .turn([
            step::run_check("first"),
            step::run_check("second"),
            step::response("Started checks"),
        ])
        .await?;
    test.provider()
        .turn([
            step::barrier("first-check"),
            step::response("Saw first check"),
        ])
        .await?;
    test.provider().respond("Saw both checks").await?;

    let prompt = test.submit("Run both checks").await?;
    let first = test.checks.started("first").await?;
    let second = test.checks.started("second").await?;
    let original_id = parked(&mut test.client, &test.store, &test.session).await?;
    let follow_up = test.queue("Follow up after both checks").await?;
    first.exit(1)?;
    test.client.wait(&test.session, "first-check").await?;
    test.client.release(&test.session, "first-check").await?;
    assert_eq!(
        parked(&mut test.client, &test.store, &test.session).await?,
        original_id
    );
    // The first continuation must leave the user's prompt queued and editable.
    test.withdraw(follow_up).await?;
    second.exit(0)?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
    assert_eq!(exchange.id, original_id);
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
    providers.session(crate::with_models(provider));
    let mut test = SessionFixture::builder()
        .provider(providers)
        .checks(["verify"])
        .open()
        .await?;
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
    parked(&mut test.client, &test.store, &test.session).await?;
    assert!(
        !transcript.snapshot().await?.block.iter().any(|block| block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")),
        "interim reply presented as final before check completed"
    );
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

/// Offer a check result to Main while its native child is still active.
#[tokio::test]
async fn check_result_continues_while_the_parent_waits_for_a_child() -> Result<()> {
    overlapping_work(FirstLaunch::Check).await
}

/// A running child must not prevent Main from launching and consuming a check.
#[tokio::test]
async fn check_starts_while_a_child_is_running() -> Result<()> {
    overlapping_work(FirstLaunch::Child).await
}

#[derive(Clone, Copy)]
enum FirstLaunch {
    Check,
    Child,
}

async fn overlapping_work(first: FirstLaunch) -> Result<()> {
    use forge_harness::session::agents::ObservedAgentState;
    use forge_provider_api::forge::TurnKind;
    use forge_provider_api::{
        AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentId,
        AgentLifecycleEvent, AgentOutcome,
    };
    use std::sync::Arc;

    let providers = crate::MockProvider::default();
    let (provider, mut turns) = held_provider(super::descriptor());
    let (offered, mut offers) = mpsc::unbounded_channel();
    provider.with_steering(move |_| {
        let _ = offered.send(());
        async { Err(forge_provider_api::ProviderError::InputNotConsumed(None)) }
    });
    providers.session(provider.with_models(vec![forge_test::model("mock-model")]));
    let mut test = SessionFixture::builder()
        .provider(providers)
        .checks(["first"])
        .open()
        .await?;
    let client = &mut test.client;
    let session = &test.session;
    client
        .submit(session, "delegate", "Delegate an inspection")
        .await?;
    let parent = turns.recv().await.context("missing parent")?;
    let parent_id = parent.request.scope.exchange_id.as_str().to_owned();
    let check = async {
        let reply = call_tool(&parent.request, "check_run", step::check_request("first")).await?;
        assert!(!reply.is_failure(), "{}", reply.text);
        test.checks.started("first").await
    };
    let turn = address(&parent.request.scope);
    let agent_id = AgentId::new("surveyor")?;
    let agent = Arc::new(AgentDescription {
        model: None,
        reasoning_effort: None,
        parent_agent_id: None,
        delegation: Some(AgentDelegation {
            parent_thread_id: turn.thread_id.clone(),
            parent_turn_id: turn.turn_id,
            parent_item_id: None,
        }),
        thread_id: Some(
            turn.thread_id
                .child(&agent_id)
                .expect("valid fixture thread"),
        ),
        definition: forge_provider_api::AgentProfile::Known("surveyor".into()),
        nickname: None,
        task: None,
    });
    let lifecycle = |event| AdapterActivity::Agent {
        agent_id: agent_id.clone(),
        event: AgentEvent::Lifecycle { event },
    };
    let child =
        async {
            parent
                .sink
                .send_wait(lifecycle(AgentLifecycleEvent::Started {
                    agent: agent.clone(),
                    state: AgentActiveState::Running,
                }))
                .await?;
            loop {
                let state = client.state(session).await?;
                if state.observed_agents.iter().any(|child| {
                    child.state() == ObservedAgentState::Active(AgentActiveState::Running)
                }) {
                    break;
                }
                tokio::task::yield_now().await;
            }
            Ok::<_, forge_harness::HarnessError>(())
        };
    let check = match first {
        FirstLaunch::Check => {
            let running = check.await?;
            child.await?;
            running
        }
        FirstLaunch::Child => {
            child.await?;
            check.await?
        }
    };
    check.exit(0)?;
    offers
        .recv()
        .await
        .context("check result was not offered")?;
    let active = client.state(session).await?;
    assert_eq!(active.observed_agents.len(), 1);
    assert_eq!(
        active.observed_agents[0].state(),
        ObservedAgentState::Active(AgentActiveState::Running)
    );
    parent
        .sink
        .send_wait(lifecycle(AgentLifecycleEvent::Finished {
            agent,
            outcome: AgentOutcome::Completed,
        }))
        .await?;
    parent.finish(COMPLETED)?;
    let result = turns.recv().await.context("check result missing")?;
    assert!(matches!(
        result.request.input.kind(),
        TurnKind::CheckResult { .. }
    ));
    assert_eq!(result.request.scope.exchange_id.as_str(), parent_id);
    result.finish(COMPLETED)?;
    let exchange = settled(&test.store, session, 1).await?.remove(0);
    assert_eq!(exchange.id, parent_id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 2);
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
    let mut test = SessionFixture::builder().checks(["first"]).open().await?;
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
    assert_eq!(
        task.status(),
        forge_harness::session::tasks::TaskStatus::Running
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
    let mut test = SessionFixture::builder().checks(["first"]).open().await?;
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

/// Delete only the named check at the revision the editor confirmed.
#[tokio::test]
async fn check_deletion_preserves_other_definitions_and_rejects_stale_requests() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::create_dir(fixture.path().join(".forge"))?;
    let source = br#"# Check definitions shared by all worktrees.

# Keep this comment beside the check.
[[checks]]
name = 'keep'
builtin = 'rust-nextest'

[[checks]]
name = 'remove'
builtin = 'rust-nextest'

[other]
# Unrelated settings.
setting = true
"#;
    let revision = forge_plan::digest(source);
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
            Some(".forge/checks.toml configuration changed"),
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
    let saved = std::fs::read_to_string(&path)?;
    assert!(saved.contains("# Keep this comment beside the check."));
    assert!(saved.contains("name = 'keep'"));
    assert!(saved.contains("# Unrelated settings."));
    assert!(saved.contains("setting = true"));
    let document = forge_checks::config::read_document(fixture.path())?;
    let names: Vec<_> = document
        .checks
        .entries()?
        .iter()
        .map(Definition::name)
        .collect();
    assert_eq!(names, ["keep"]);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Ignoring a check changes the execution catalog without writing the workspace definition.
#[tokio::test]
async fn check_ignore_updates_preferences_and_execution_catalog() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    let source = br#"[[checks]]
name = 'build'
[checks.command]
type = 'build'
[[checks.command.run.select]]
type = 'all'
argv = ['unused']

[[checks]]
name = 'tests'
builtin = 'rust-nextest'
"#;
    std::fs::create_dir(fixture.path().join(".forge"))?;
    std::fs::write(&path, source)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, _) = client.open_with(initialize(&fixture)?).await?;
    let session = session.as_str();
    let hold = client.hold_turn(session).await?;
    let revision = forge_plan::digest(source);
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
        assert_eq!(std::fs::read(&path)?, source.as_slice());
    }
    #[cfg(unix)]
    {
        let shared = tempfile::tempdir()?;
        let directory = fixture.path().join(".forge");
        let shared_directory = shared.path().join(".forge");
        std::fs::rename(&directory, &shared_directory)?;
        std::os::unix::fs::symlink(&shared_directory, &directory)?;
        let catalog = client.rpc(Some(session), toggle(false)).await?;
        assert!(!catalog.definitions[0].ignore);
        assert_eq!(
            std::fs::read(shared_directory.join("checks.toml"))?,
            source.as_slice()
        );
    }
    client.release(session, &hold).await?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}
