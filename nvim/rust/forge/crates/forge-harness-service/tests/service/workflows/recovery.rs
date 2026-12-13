//! Undo through the editor router while native work is still in flight.
use super::*;
use crate::initialize;
use forge_harness::exchange::HistoryDisposition;

const RECOVERY: &str = "session.active.exchange.recovery";
const PREPARE: &str = "session.active.exchange.rollback.prepare";
const APPLY: &str = "session.active.exchange.rollback.apply";

async fn open(
    client: &Client<'_>,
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
    client: &mut Client<'_>,
    session: &str,
    method: &str,
    params: Value,
) -> Result<()> {
    let mut observer = Client::new(client.service);
    let hold = observer
        .mock(session, json!({"operation":"hold_rewind"}))
        .await?;
    let id = hold["id"].as_str().context("missing rewind hold")?;
    let (response, ()) = tokio::try_join!(client.request(Some(session), method, params), async {
        observer.wait(session, id).await?;
        let status = observer.call(Some(session), RECOVERY, json!({})).await?;
        assert_eq!(status["pending"], false, "{status}");
        assert_eq!(status["applying"], true, "{status}");
        observer
            .mock(session, json!({"operation":"cancel","id":id}))
            .await?;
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
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "first", "Keep this exchange")
        .await?;
    settled(&store, &session, 1).await?;
    client.hold_turn(&session).await?;
    while store
        .list_exchange(&session)?
        .get(1)
        .is_none_or(|exchange| exchange.turn.is_empty())
    {
        tokio::task::yield_now().await;
    }
    client
        .call(
            Some(&session),
            "session.active.turn.cancel",
            json!({
                "operation_id":"cancel-second","restore_prompt_if_no_output":false
            }),
        )
        .await?;
    settled(&store, &session, 2).await?;
    client
        .submit(&session, "last", "Roll back the third exchange")
        .await?;
    let exchanges = settled(&store, &session, 3).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
    let native = client
        .mock(&session, json!({"operation":"history"}))
        .await?;
    let checkpoints = native["checkpoints"]
        .as_array()
        .context("missing history")?;
    assert_eq!(checkpoints.len(), 3);
    assert_eq!(exchanges[1].native_checkpoint(), checkpoints[1].as_str());
    for i in [2, 1] {
        crate::history::undo(&mut client, &session, &exchanges[i].id, &exchanges[2].id).await?;
        let after = client
            .mock(&session, json!({"operation":"history"}))
            .await?;
        assert_eq!(after["checkpoints"], json!(checkpoints[..i]));
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_across_a_paused_goal_removes_only_the_rewound_task_history() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client.submit(&session, "before", "Before the goal").await?;
    settled(&store, &session, 1).await?;
    for (index, method) in ["session.active.goal.set", "session.active.command.apply"]
        .into_iter()
        .enumerate()
    {
        let barrier = format!("output-{index}");
        client
            .script(
                &session,
                json!([
                    {"kind":"message","content":"response","text":"I updated a file"},
                    {"kind":"barrier","id":barrier}
                ]),
                json!("completed"),
            )
            .await?;
        let params = if index == 0 {
            json!({"operation_id":"goal","text":"Finish the edits"})
        } else {
            json!({"operation_id":"resume","action":"resume"})
        };
        client.call(Some(&session), method, params).await?;
        client.wait(&session, &barrier).await?;
        while store
            .list_exchange(&session)?
            .get(index + 1)
            .is_none_or(|e| e.is_output_free_continuation())
        {
            tokio::task::yield_now().await;
        }
        client
            .call(
                Some(&session),
                "session.active.goal.pause",
                json!({"operation_id":format!("pause-{index}")}),
            )
            .await?;
        settled(&store, &session, index + 2).await?;
    }
    let exchanges = store.list_exchange(&session)?;
    let current = &exchanges[2].id;
    crate::history::undo(&mut client, &session, current, current).await?;
    let restored = store.list_exchange(&session)?;
    assert_eq!(restored[2].state(), ExchangeState::Cancelled);
    assert_eq!(restored[2].disposition(), HistoryDisposition::RolledBack);
    let state = client.state(&session).await?;
    assert_eq!(
        state["session"]["active_task"]["status"], "paused",
        "{state}"
    );
    crate::history::undo(&mut client, &session, &exchanges[1].id, current).await?;
    let state = client.state(&session).await?;
    assert!(state["session"]["active_task"].is_null(), "{state}");
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (source, store) = client.open_session(&fixture).await?;
    client
        .submit(&source, "first", "Remember the word harbor")
        .await?;
    settled(&store, &source, 1).await?;
    let (sink, receiver) = forge_protocol::outbound::channel();
    drop(receiver);
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.fork".into(),
        params: json!({"session_id":source}),
    };
    assert!(
        host.dispatch(Some(source.clone()), request, &sink)
            .await
            .is_err()
    );
    loop {
        let child = store
            .list_session(None)?
            .into_iter()
            .find(|s| s.id != source)
            .context("child not persisted")?;
        match child.provider_fork_state {
            ProviderForkState::Preparing { .. } => tokio::task::yield_now().await,
            ProviderForkState::Ready => break,
            state => anyhow::bail!("fork did not finish: {state:?}"),
        }
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn switching_providers_keeps_the_source_live_and_sends_the_handoff_once() -> Result<()> {
    use forge_provider_api::{
        registration::ProviderInstance,
        turn::{TurnCompletionReason, TurnOutcome},
    };
    use forge_provider_fixtures::{EventFixtureProvider, native_result};
    let root = tempfile::tempdir()?;
    let catalog = forge_provider_fixtures::catalog();
    let alternate = catalog.select("claude")?;
    let (send, mut received) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(
        catalog.descriptor(&alternate)?,
        move |request, _, start, _| {
            let send = send.clone();
            async move {
                start.observed(1).await?;
                let _ = send.send(request.context.handoff.clone());
                Ok(native_result(
                    &request,
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    native.with_models(vec![serde_json::from_value(json!({
        "id":"alternate-model","reasoning":["high"],"context_window":[],"vision":false,"is_default":true
    }))?]);
    let _registration =
        forge_provider_fixtures::register(root.path(), move |launch, path, generation| {
            if launch.kind == alternate && !generation {
                Ok(ProviderInstance {
                    adapter: native.clone(),
                    test_control: None,
                })
            } else {
                (forge_provider_mock::REGISTRATION.create)(launch, path, generation)
            }
        });
    let host = service();
    let mut client = Client::new(&host);
    let (source, store) = client.open_session(&root).await?;
    let hold = client.hold(&source).await?;
    client
        .submit(&source, "first", "Remember the word harbor")
        .await?;
    client.wait(&source, &hold).await?;
    let fork = |provider| json!({"source_session_id":source,"provider":provider,"fork":true,"wait_for_provider":true});
    for (provider, reason) in [
        ("claude", "while the chat is working"),
        ("mock", "only when the provider differs"),
    ] {
        let error = client
            .request(Some(&source), "session.new", fork(provider))
            .await
            .unwrap_err();
        assert!(format!("{error:#}").contains(reason), "{error:#}");
    }
    assert_eq!(store.list_session(None)?.len(), 1);
    let other = client
        .call(
            Some(&source),
            "session.new",
            json!({
                "source_session_id":source,"provider":"claude","wait_for_provider":true,
                "model":"alternate-model","reasoning_effort":"high"
            }),
        )
        .await?;
    assert_eq!(other["session"]["model"], "alternate-model", "{other}");
    assert_eq!(other["session"]["effort"], "high");
    assert_eq!(client.state(&source).await?["status"]["kind"], "working");
    client.release(&source, &hold).await?;
    settled(&store, &source, 1).await?;
    while client.state(&source).await?["status"]["kind"] != "idle" {
        tokio::task::yield_now().await;
    }
    // An idle conversation may still have a check producing evidence for the source turn.
    #[expect(
        clippy::disallowed_methods,
        reason = "seed an outstanding check without executing a command"
    )]
    let database = rusqlite::Connection::open(forge_harness::storage::state::database(
        &root.path().join("data"),
    ))?;
    let exchange = store.list_exchange(&source)?.remove(0);
    database.execute(
        "INSERT INTO \"check\" (id,exchange_id,name,state,admitted_at_ms)
         VALUES ('pending',?1,'review',1,10)",
        [&exchange.id],
    )?;
    let error = client
        .request(Some(&source), "session.new", fork("claude"))
        .await
        .unwrap_err();
    assert!(
        format!("{error:#}").contains("checks are running"),
        "{error:#}"
    );
    database.execute("UPDATE \"check\" SET state = 2 WHERE id = 'pending'", [])?;
    drop(database);
    let reply = client
        .call(Some(&source), "session.new", fork("claude"))
        .await
        .context("fork after release")?;
    let child = reply["session"]["id"].as_str().context("missing fork")?;
    assert_eq!(reply["session"]["provider"], "claude");
    client.submit(child, "ask", "Which word?").await?;
    settled(&store, child, 1).await?;
    let handoff = received.recv().await.flatten().context("missing handoff")?;
    assert_eq!(handoff.source_session_id, source);
    assert_eq!(handoff.from_provider, "mock");
    let prompts: Vec<_> = handoff
        .exchanges
        .iter()
        .flat_map(|e| &e.entries)
        .filter_map(|entry| match entry {
            forge_provider_api::forge::HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
            _ => None,
        })
        .collect();
    assert_eq!(prompts, ["Remember the word harbor"]);
    client.submit(child, "thanks", "Thanks").await?;
    settled(&store, child, 2).await?;
    assert!(
        received
            .recv()
            .await
            .context("missing second prompt")?
            .is_none()
    );
    client.submit(&source, "follow-up", "Still here?").await?;
    settled(&store, &source, 2).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
