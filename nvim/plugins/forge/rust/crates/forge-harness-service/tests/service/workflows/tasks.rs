use super::*;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::session::SessionSnapshot;
use forge_harness::protocol::settings::GetTask;
use forge_harness::protocol::{TaskCommandStatus, input::SessionStatus};
use forge_harness::session::ExchangeOpening;
use forge_harness::session::continuation::ContinuationBudget;
use forge_harness::session::tasks::{Task, TaskInputStatus, TaskKind, TaskStatus};
use forge_history::{compaction, database::HistoryConnection};
use forge_provider_api::CompactionState;
use forge_provider_api::testing::TestPromptStep;
use forge_test::storage::WriteFailure;

#[tokio::test]
async fn compaction_restarts_the_interrupted_turn_even_when_declined() -> Result<()> {
    for declined in [false, true] {
        let mut test = SessionFixture::builder().open().await?;
        test.client.hold_turn(&test.session).await?;
        let explanation = "Not enough messages to compact.";
        if declined {
            test.client
                .provider(&test.session)
                .decline_compaction(explanation)
                .await?;
        }
        let result = test
            .client
            .rpc(
                Some(&test.session),
                forge_harness::protocol::input::ContextCommand::Compact {
                    operation_id: "compact".into(),
                },
            )
            .await?;
        use forge_harness::protocol::input::CompactionReceipt;
        match (declined, result) {
            (true, CompactionReceipt::Failed { error }) => {
                assert!(error.contains(explanation), "{error}")
            }
            (false, CompactionReceipt::Completed) => {}
            (_, receipt) => forge_harness::bail!("unexpected compaction receipt: {receipt:?}"),
        }
        let exchanges = settled(&test.store, &test.session, 1).await?;
        let exchange = &exchanges[0];
        assert_eq!(exchange.state(), ExchangeState::Complete);
        assert!(exchange.turn.len() >= 2);
        #[expect(
            clippy::disallowed_methods,
            reason = "verify the compaction retained across the restarted turn"
        )]
        let history = HistoryConnection::read_only(&test.state.path().join("data"))?;
        let compactions = compaction::list(&history, &test.session)?;
        let saved = compactions
            .iter()
            .find(|entry| entry.exchange_id.as_deref() == Some(exchange.id.as_str()))
            .context("no compaction saved for the interrupted exchange")?;
        if declined {
            assert_eq!(saved.state, CompactionState::Failed);
            assert_eq!(saved.provider_explanation.as_deref(), Some(explanation));
        } else {
            assert_eq!(saved.state, CompactionState::Completed);
            assert!(saved.turn_restarted);
        }
        test.shutdown().await?;
    }
    Ok(())
}

async fn active_task(test: &mut SessionFixture) -> Result<Task> {
    test.client
        .state(&test.session)
        .await?
        .session
        .active_task
        .context("missing active task")
}

#[tokio::test]
async fn reopened_goal_reports_a_new_paused_revision() -> Result<()> {
    let template = SessionFixture::builder().open().await?;
    let fixture = template.state.clone();
    let mut saved = template
        .store
        .load_session(&template.session)?
        .context("missing session")?;
    template.shutdown().await?;
    let goal = Task::goal("Survey the orchard".into(), ContinuationBudget::default(), 1);
    saved.id = "orchard".into();
    saved.primary_agent_id = forge_thread_identity::primary_agent_id(&saved.id);
    saved.provider_session_id = Some("orchard-conversation".into());
    saved.active_task = Some(goal.clone());
    let mut options = initialize(&fixture)?;
    options.session_id = Some(saved.id.clone());
    #[expect(
        clippy::disallowed_methods,
        reason = "seed a detached session with a running task"
    )]
    let mut history = HistoryStore::open(std::path::Path::new(&options.data_root))?;
    history.save_session(&saved)?;

    let host = service();
    let opened: SessionSnapshot = host
        .open_session(1, options)
        .await?
        .decode_result()?
        .context("session did not reopen")?;
    let mut client = Client::new(&host);
    let snapshot_task = client
        .state(&saved.id)
        .await?
        .session
        .active_task
        .context("missing task")?;
    let queried_task = client
        .rpc(Some(&saved.id), GetTask {})
        .await?
        .context("missing task")?;
    let opened_task = opened.session.active_task.context("missing initial task")?;
    let revision = opened_task.revision.clone();
    assert_ne!(revision, goal.revision);
    for task in [opened_task, snapshot_task, queried_task] {
        assert_eq!(task.id, goal.id);
        assert_eq!(task.status(), TaskStatus::Paused);
        assert_eq!(task.revision, revision);
    }
    let stored = history
        .load_session(&saved.id)?
        .and_then(|saved| saved.active_task)
        .context("missing saved task")?;
    assert_eq!(stored.status(), TaskStatus::Running);
    assert_eq!(stored.revision, goal.revision);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn task_changes_preserve_the_chat_turn_and_start_the_next_exchange() -> Result<()> {
    for kind in [TaskKind::Goal, TaskKind::Plan] {
        let mut test = SessionFixture::builder().open().await?;
        let chat = test.client.hold_turn(&test.session).await?;
        let successor = test.client.hold(&test.session).await?;
        let command = if kind == TaskKind::Goal {
            SessionCommand::goal("start", "Inspect startup")
        } else {
            SessionCommand::plan("start", "Inspect startup")
        };
        let reply = test
            .client
            .rpc(Some(&test.session), command.clone())
            .await?;
        assert_eq!(reply.state, TaskCommandStatus::Completed, "{reply:?}");
        let task = active_task(&mut test).await?;
        assert_eq!(task.kind(), kind, "{task:?}");
        assert_eq!(
            task.entry.as_ref().context("missing entry")?.status,
            TaskInputStatus::Pending,
            "{task:?}"
        );
        let active = test.store.list_exchange(&test.session)?;
        assert_eq!(active.len(), 1);
        assert!(!active[0].is_finished());
        test.client.release(&test.session, &chat).await?;
        test.client.wait(&test.session, &successor).await?;
        let started = test.store.list_exchange(&test.session)?;
        assert_eq!(started.len(), 2);
        assert_eq!(started[0].state(), ExchangeState::Complete);
        assert!(matches!(
            &started[1].opening,
            ExchangeOpening::TaskStarted { .. }
        ));
        test.client.stop(&test.session, "stop-start").await?;
        let closed = settled(&test.store, &test.session, 2).await?;
        assert_eq!(closed[1].id, started[1].id);
        assert_eq!(closed[1].state(), ExchangeState::Cancelled);
        let paused = active_task(&mut test).await?;
        assert_eq!(paused.status(), TaskStatus::Paused);
        test.client.rpc(Some(&test.session), command).await?;
        assert_eq!(active_task(&mut test).await?.id, paused.id);
        test.shutdown().await?;
    }
    Ok(())
}

#[tokio::test]
async fn replaying_a_replaced_goal_cannot_displace_its_successor() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let original = SessionCommand::goal("original", "First goal");
    let first = test.client.hold(&test.session).await?;
    test.client
        .rpc(Some(&test.session), original.clone())
        .await?;
    test.client.wait(&test.session, &first).await?;
    let original_id = active_task(&mut test).await?.id.clone();
    let next = test.client.hold(&test.session).await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("replacement", "Second goal"),
        )
        .await?;
    test.client.release(&test.session, &first).await?;
    test.client.wait(&test.session, &next).await?;
    let replacement = active_task(&mut test).await?.id.clone();
    assert_ne!(replacement, original_id);
    test.client.rpc(Some(&test.session), original).await?;
    assert_eq!(active_task(&mut test).await?.id, replacement);
    let events = test.store.list_session_event(&test.session)?;
    let replaced = events
        .iter()
        .filter_map(|event| match &event.detail {
            forge_harness::session::timeline::SessionEventKind::TaskFinished { outcome }
                if outcome.summary == "Task replaced" =>
            {
                Some(&outcome.id)
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(replaced, [&original_id]);
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}

#[tokio::test]
async fn retrying_a_goal_requires_the_same_action_and_objective() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let session = Some(test.session.as_str());
    let hold = test.client.hold(&test.session).await?;
    let objective = "Inventory the north greenhouse";
    test.client
        .rpc(session, SessionCommand::goal("greenhouse", objective))
        .await?;
    test.client.wait(&test.session, &hold).await?;
    for command in [
        SessionCommand::goal("greenhouse", format!("{objective} ")),
        SessionCommand::plan("greenhouse", objective),
    ] {
        let response = test.client.rpc_response(session, command).await?;
        assert_eq!(
            response.error().context("changed retry accepted")?.code,
            "command_identity_conflict"
        );
    }
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}

#[tokio::test]
async fn replaying_pause_after_clear_does_not_restore_a_goal() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("goal", "Inspect the code"),
        )
        .await?;
    test.client.wait(&test.session, &hold).await?;
    let pause = SessionCommand::pause("pause");
    test.client.rpc(Some(&test.session), pause.clone()).await?;
    assert_eq!(active_task(&mut test).await?.status(), TaskStatus::Paused);
    let chat = test.client.hold_turn(&test.session).await?;
    let state = test.client.state(&test.session).await?;
    assert!(matches!(state.status, SessionStatus::Working { .. }));
    assert_eq!(state.task_status(), Some(TaskStatus::Paused));
    test.client.release(&test.session, &chat).await?;
    let clear = SessionCommand::clear("clear");
    test.client.rpc(Some(&test.session), clear.clone()).await?;
    test.client.rpc(Some(&test.session), pause).await?;
    test.client.rpc(Some(&test.session), clear).await?;
    assert!(
        test.client
            .state(&test.session)
            .await?
            .session
            .active_task
            .is_none()
    );
    test.shutdown().await
}

#[tokio::test]
async fn resumed_goal_keeps_its_task_check_baseline() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    forge_test::checks::empty_config(&workspace)?;
    let (session, store) = client.open_with(options).await?;
    let owner = Some(session.as_str());
    let first = client.hold(&session).await?;
    client
        .rpc(
            owner,
            SessionCommand::goal("start", "Keep the task change baseline"),
        )
        .await?;
    client.wait(&session, &first).await?;
    let task = client
        .state(&session)
        .await?
        .session
        .active_task
        .context("missing goal")?;
    client.rpc(owner, SessionCommand::pause("pause")).await?;
    let next = client.hold(&session).await?;
    client.rpc(owner, SessionCommand::resume("resume")).await?;
    client.wait(&session, &next).await?;
    let history = store.list_exchange(&session)?;
    let current = history.last().context("missing resumed turn")?;
    assert_eq!(
        current
            .check_scope_id
            .as_deref()
            .context("missing task check scope")?,
        task.id.as_str()
    );
    client.cancel_turn(&session).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn high_context_usage_does_not_request_compaction() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let report = forge_provider_api::context::ContextUsage::reported(195_000, 200_000)
        .context("missing usage")?;
    test.provider().turn([TestPromptStep::ContextUsage { report }]).await?;
    test.chat("Summarize the catalog").await?;
    test.wait_idle().await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify that high context usage leaves no compaction record"
    )]
    let history = HistoryConnection::read_only(&test.state.path().join("data"))?;
    assert!(compaction::list(&history, &test.session)?.is_empty());
    test.shutdown().await
}

#[tokio::test]
async fn rejected_goal_progress_pauses_the_goal_and_releases_the_next_prompt() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("goal", "Fail while recording progress"),
        )
        .await?;
    test.client.wait(&test.session, &hold).await?;
    let failure = test.reject_write(WriteFailure::GoalProgress)?;
    test.client.release(&test.session, &hold).await?;
    let failed = settled(&test.store, &test.session, 1).await?.remove(0);
    failure.restore()?;
    assert_eq!(failed.state(), ExchangeState::Failed);
    loop {
        let state = test.client.state(&test.session).await?;
        if state.task_status() == Some(forge_harness::session::tasks::TaskStatus::Paused) {
            break;
        }
        tokio::task::yield_now().await;
    }
    assert_eq!(
        test.chat("Check the failure").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}
