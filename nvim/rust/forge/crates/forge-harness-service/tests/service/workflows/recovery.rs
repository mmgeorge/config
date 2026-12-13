//! Undo through the editor router while native work is still in flight.
use super::*;
use crate::initialize;
use forge_harness::exchange::HistoryDisposition;
use forge_test::provider::step;

const RECOVERY: &str = "session.active.exchange.recovery";
const PREPARE: &str = "session.active.exchange.rollback.prepare";
const APPLY: &str = "session.active.exchange.rollback.apply";

async fn open(
    client: &Client,
    workspace: &tempfile::TempDir,
    data: &tempfile::TempDir,
) -> Result<(String, SqliteStore)> {
    std::fs::write(workspace.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let mut options = initialize(data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    client.open_with(options).await
}

/// A second client can observe the restore while the native adapter holds rewind.
async fn fail_rewind(
    client: &mut Client,
    session: &str,
    method: &str,
    params: Value,
) -> Result<()> {
    let mut observer = client.observer();
    let hold = observer.provider(session).hold_rewind().await?;
    let id = hold.as_str();
    let (response, ()) = tokio::try_join!(client.request(Some(session), method, params), async {
        observer.wait(session, id).await?;
        let status = observer.call(Some(session), RECOVERY, json!({})).await?;
        assert_eq!(status["pending"], false, "{status}");
        assert_eq!(status["applying"], true, "{status}");
        observer.provider(session).cancel_hold(id).await?;
        Ok::<_, anyhow::Error>(())
    })?;
    let message = response["error"].to_string();
    for expected in [
        "the files were restored, but the conversation was not rolled back",
        "Continue interrupted restore",
        "Restore pre-restore files",
    ] {
        assert!(message.contains(expected), "{response}");
    }
    let status = observer.call(Some(session), RECOVERY, json!({})).await?;
    assert_eq!(status["pending"], true, "{status}");
    Ok(())
}

#[tokio::test]
async fn interrupted_restore_offers_recovery_only_after_native_rewind_fails() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&client, &workspace, &data).await?;
    client
        .submit(&session, "first", "Keep the first exchange")
        .await?;
    settled(&store, &session, 1).await?;
    client
        .submit(&session, "second", "Roll back the second exchange")
        .await?;
    let second = &settled(&store, &session, 2).await?[1];
    let preview = client
        .call(Some(&session), PREPARE, json!({"exchange_id":second.id}))
        .await?;
    fail_rewind(
        &mut client,
        &session,
        APPLY,
        json!({"preview_id":preview["preview_id"]}),
    )
    .await?;
    fail_rewind(
        &mut client,
        &session,
        RECOVERY,
        json!({"action":"continue"}),
    )
    .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_and_reverse_restore_remain_available_while_a_turn_runs() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&client, &workspace, &data).await?;
    client
        .submit(&session, "first", "Keep this exchange")
        .await?;
    settled(&store, &session, 1).await?;
    for reverse in [false, true] {
        let hold = client.hold(&session).await?;
        client
            .submit(&session, &hold, "Running during undo")
            .await?;
        client.wait(&session, &hold).await?;
        let status = client.call(Some(&session), RECOVERY, json!({})).await?;
        let list = client
            .call(Some(&session), "session.exchange.list", json!({}))
            .await?;
        let preview = if reverse {
            assert_eq!(status["pending"], false);
            client
                .call(Some(&session), RECOVERY, json!({"action":"undo"}))
                .await?
        } else {
            assert!(status.is_null(), "{status}");
            assert_eq!(list.as_array().context("missing exchanges")?.len(), 2);
            let preview = client
                .call(
                    Some(&session),
                    PREPARE,
                    json!({"exchange_id":list[0]["id"]}),
                )
                .await?;
            assert_eq!(
                store.list_exchange(&session)?[1].state(),
                ExchangeState::Cancelled
            );
            preview
        };
        client
            .call(
                Some(&session),
                APPLY,
                json!({"preview_id":preview["preview_id"]}),
            )
            .await?;
        if !reverse {
            assert_eq!(
                store.list_exchange(&session)?[0].disposition(),
                HistoryDisposition::RolledBack
            );
        }
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_uses_the_cancelled_turns_late_native_checkpoint() -> Result<()> {
    let mut test = Test::new().await?;
    test.chat("Keep this exchange").await?;
    test.client.hold_turn(&test.session).await?;
    while test
        .store
        .list_exchange(&test.session)?
        .get(1)
        .is_none_or(|exchange| exchange.turn.is_empty())
    {
        tokio::task::yield_now().await;
    }
    test.client
        .call(
            Some(&test.session),
            "session.active.turn.cancel",
            json!({
                "operation_id":"cancel-second","restore_prompt_if_no_output":false
            }),
        )
        .await?;
    settled(&test.store, &test.session, 2).await?;
    test.client
        .submit(&test.session, "last", "Roll back the third exchange")
        .await?;
    let exchanges = settled(&test.store, &test.session, 3).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
    let native = test.provider().history().await?;
    let checkpoints = native["checkpoints"]
        .as_array()
        .context("missing history")?;
    assert_eq!(checkpoints.len(), 3);
    assert_eq!(exchanges[1].native_checkpoint(), checkpoints[1].as_str());
    for i in [2, 1] {
        crate::history::undo(
            &mut test.client,
            &test.session,
            &exchanges[i].id,
            &exchanges[2].id,
        )
        .await?;
        let after = test.provider().history().await?;
        assert_eq!(after["checkpoints"], json!(checkpoints[..i]));
    }
    test.shutdown().await
}

#[tokio::test]
async fn undo_across_a_paused_goal_removes_only_the_rewound_task_history() -> Result<()> {
    let mut test = Test::new().await?;
    test.chat("Before the goal").await?;
    for (index, method) in ["session.active.goal.set", "session.active.command.apply"]
        .into_iter()
        .enumerate()
    {
        let barrier = format!("output-{index}");
        test.provider()
            .turn([step::response("I updated a file"), step::barrier(&barrier)])
            .await?;
        let params = if index == 0 {
            json!({"operation_id":"goal","text":"Finish the edits"})
        } else {
            json!({"operation_id":"resume","action":"resume"})
        };
        test.client
            .call(Some(&test.session), method, params)
            .await?;
        test.client.wait(&test.session, &barrier).await?;
        while test
            .store
            .list_exchange(&test.session)?
            .get(index + 1)
            .is_none_or(|e| e.is_output_free_continuation())
        {
            tokio::task::yield_now().await;
        }
        test.client
            .call(
                Some(&test.session),
                "session.active.goal.pause",
                json!({"operation_id":format!("pause-{index}")}),
            )
            .await?;
        settled(&test.store, &test.session, index + 2).await?;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    let current = &exchanges[2].id;
    crate::history::undo(&mut test.client, &test.session, current, current).await?;
    let restored = test.store.list_exchange(&test.session)?;
    assert_eq!(restored[2].state(), ExchangeState::Cancelled);
    assert_eq!(restored[2].disposition(), HistoryDisposition::RolledBack);
    let state = test.client.state(&test.session).await?;
    assert_eq!(
        state["session"]["active_task"]["status"], "paused",
        "{state}"
    );
    crate::history::undo(&mut test.client, &test.session, &exchanges[1].id, current).await?;
    let state = test.client.state(&test.session).await?;
    assert!(state["session"]["active_task"].is_null(), "{state}");
    test.shutdown().await
}

/// Drop the first runtime without shutdown, leaving a running exchange on disk.
#[test]
fn host_loss_does_not_treat_offline_edits_as_a_closing_checkpoint() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
    };
    let (session, id) = runtime()?.block_on(async {
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = open(&client, &workspace, &data).await?;
        client.hold_turn(&session).await?;
        let exchange = store
            .list_exchange(&session)?
            .pop()
            .context("turn missing")?;
        assert!(exchange.checkpoint_before.is_some());
        Ok::<_, anyhow::Error>((session, exchange.id))
    })?;
    let file = workspace.path().join("seed.txt");
    std::fs::write(&file, "Offline change")?;
    runtime()?.block_on(async {
        let host = service();
        let mut client = Client::new(&host);
        host.initialize_services(1, options.clone()).await?;
        let preview = client
            .call(None, "session.preview", json!({"session_id":session}))
            .await?;
        assert!(
            preview["block"].to_string().contains("Interrupted"),
            "{preview}"
        );
        options.session_id = Some(session.clone());
        let reopened = host.open_session(3, options).await?;
        reopened.result().context("reopen failed")?;
        let response = client
            .request(Some(&session), PREPARE, json!({"exchange_id":id}))
            .await?;
        assert_eq!(
            response["error"]["code"], "rollback_missing_closing_checkpoint",
            "{response}"
        );
        assert_eq!(std::fs::read_to_string(&file)?, "Offline change");
        host.sessions.shutdown(Duration::from_secs(5)).await
    })
}

#[tokio::test]
async fn losing_the_fork_reply_still_finishes_the_native_copy() -> Result<()> {
    use forge_harness::session::ProviderForkState;
    let mut test = Test::new().await?;
    test.chat("Remember the word harbor").await?;
    let (sink, receiver) = forge_protocol::outbound::channel();
    drop(receiver);
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.fork".into(),
        params: json!({"session_id":test.session}),
    };
    assert!(
        test.client
            .service
            .dispatch(Some(test.session.clone()), request, &sink)
            .await
            .is_err()
    );
    loop {
        let child = test
            .store
            .list_session(None)?
            .into_iter()
            .find(|s| s.id != test.session)
            .context("child not persisted")?;
        match child.provider_fork_state {
            ProviderForkState::Preparing { .. } => tokio::task::yield_now().await,
            ProviderForkState::Ready => break,
            state => anyhow::bail!("fork did not finish: {state:?}"),
        }
    }
    test.shutdown().await
}

#[tokio::test]
async fn rejected_forks_leave_the_working_source_as_the_only_session() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    for (provider, reason) in [
        ("claude", "while the chat is working"),
        ("mock", "only when the provider differs"),
    ] {
        let error = test.fork_to(provider).await.unwrap_err();
        assert!(format!("{error:#}").contains(reason), "{error:#}");
    }
    assert_eq!(test.store.list_session(None)?.len(), 1);
    test.client.release(&test.session, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn opening_another_provider_leaves_the_source_turn_live() -> Result<()> {
    let providers = crate::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = Test::new().provider(providers).await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let other = test
        .client
        .call(
            Some(&test.session),
            "session.new",
            json!({
                "source_session_id": test.session, "provider": "claude",
                "wait_for_provider": true, "model": "alternate-model", "reasoning_effort": "high"
            }),
        )
        .await?;
    assert_eq!(other["session"]["model"], "alternate-model");
    assert_eq!(other["session"]["effort"], "high");
    assert_eq!(
        test.client.state(&test.session).await?["status"]["kind"],
        "working"
    );
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 1).await?;
    assert_eq!(
        test.chat("Still here?").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn an_idle_source_cannot_fork_until_its_check_finishes() -> Result<()> {
    let providers = crate::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = Test::new().provider(providers).await?;
    let exchange = test.chat("Review the change").await?;
    test.wait_idle().await?;
    let check = test.seed_running_check(&exchange, "review")?;
    let error = test.fork_to("claude").await.unwrap_err();
    assert!(
        format!("{error:#}").contains("checks are running"),
        "{error:#}"
    );
    check.finish()?;
    test.fork_to("claude").await?;
    test.shutdown().await
}

#[tokio::test]
async fn provider_fork_sends_the_source_history_only_on_the_first_turn() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut turns = providers.record_turns("claude", "alternate-model")?;
    let mut test = Test::new().provider(providers).await?;
    test.chat("Remember the word harbor").await?;
    test.wait_idle().await?;
    let child = test.fork_to("claude").await?;

    test.client.submit(&child, "ask", "Which word?").await?;
    settled(&test.store, &child, 1).await?;
    let handoff = turns
        .try_recv()?
        .context
        .handoff
        .context("missing handoff")?;
    assert_eq!(handoff.source_session_id, test.session);
    assert_eq!(handoff.from_provider, "mock");
    assert_eq!(handoff_prompts(&handoff), ["Remember the word harbor"]);

    test.client.submit(&child, "thanks", "Thanks").await?;
    settled(&test.store, &child, 2).await?;
    assert!(turns.try_recv()?.context.handoff.is_none());
    test.chat("Still here?").await?;
    test.shutdown().await
}

fn handoff_prompts(handoff: &forge_provider_api::forge::Handoff) -> Vec<&str> {
    handoff
        .exchanges
        .iter()
        .flat_map(|exchange| &exchange.entries)
        .filter_map(|entry| match entry {
            forge_provider_api::forge::HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
            _ => None,
        })
        .collect()
}
