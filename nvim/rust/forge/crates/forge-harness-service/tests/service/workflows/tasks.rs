use super::*;
use forge_harness::exchange::ExchangeOpening;

#[tokio::test]
async fn compaction_restarts_the_interrupted_turn_even_when_declined() -> Result<()> {
    for declined in [false, true] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = client.open_session(&root).await?;
        client.hold_turn(&session).await?;
        let explanation = "Not enough messages to compact.";
        if declined {
            client
                .mock(
                    &session,
                    json!({"operation":"decline_compaction","explanation":explanation}),
                )
                .await?;
        }
        let result = client
            .request(
                Some(&session),
                "session.active.command.apply",
                json!({
                    "operation_id":"compact","action":"compact"
                }),
            )
            .await?;
        if declined {
            assert!(result.to_string().contains(explanation), "{result}");
        } else {
            assert!(result["error"].is_null(), "{result}");
        }
        let exchanges = settled(&store, &session, 1).await?;
        let exchange = &exchanges[0];
        assert_eq!(exchange.state(), ExchangeState::Complete);
        assert!(exchange.turn.len() >= 2);
        #[expect(
            clippy::disallowed_methods,
            reason = "read the saved compaction associated with this exchange"
        )]
        let db = forge_harness_storage::database::HistoryConnection::read_only(
            &root.path().join("data"),
        )?;
        let saved: (i64,bool,Option<String>) = db.query_row(
            "SELECT state, turn_restarted, provider_explanation FROM compaction WHERE session_id = ?1 AND exchange_id = ?2",
            (&session,&exchange.id),|row|Ok((row.get(0)?,row.get(1)?,row.get(2)?)))?;
        if declined {
            assert_eq!(saved.0, 2);
            assert_eq!(saved.2.as_deref(), Some(explanation));
        } else {
            assert_eq!((saved.0, saved.1), (1, true));
        }
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn task_changes_preserve_the_chat_turn_and_start_the_next_exchange() -> Result<()> {
    for kind in ["goal", "plan"] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = client.open_session(&root).await?;
        let chat = client.hold_turn(&session).await?;
        let successor = client.hold(&session).await?;
        let command = json!({"operation_id":"start","action":kind,"text":"Inspect startup"});
        let reply = client
            .call(
                Some(&session),
                "session.active.command.apply",
                command.clone(),
            )
            .await?;
        assert_ne!(reply["state"], "failed", "{reply}");
        let state = client.state(&session).await?;
        let task = &state["session"]["active_task"];
        assert_eq!(task["kind"], kind, "{task}");
        assert_eq!(task["entry"]["delivery"], "pending", "{task}");
        let active = store.list_exchange(&session)?;
        assert_eq!(active.len(), 1);
        assert!(!active[0].is_finished());
        client
            .release(&session, chat["id"].as_str().unwrap())
            .await?;
        client.wait(&session, &successor).await?;
        let started = store.list_exchange(&session)?;
        assert_eq!(started.len(), 2);
        assert_eq!(started[0].state(), ExchangeState::Complete);
        assert!(matches!(
            &started[1].opening,
            ExchangeOpening::TaskStarted { .. }
        ));
        client
            .call(
                Some(&session),
                "session.active.turn.cancel",
                json!({
                    "operation_id":"stop-start","restore_prompt_if_no_output":true
                }),
            )
            .await?;
        let closed = settled(&store, &session, 2).await?;
        assert_eq!(closed[1].id, started[1].id);
        assert_eq!(closed[1].state(), ExchangeState::Cancelled);
        let state = client.state(&session).await?;
        assert_eq!(state["session"]["active_task"]["status"], "paused");
        let pause_id = state["session"]["active_task"]["id"].clone();
        client
            .call(Some(&session), "session.active.command.apply", command)
            .await?;
        assert_eq!(
            client.state(&session).await?["session"]["active_task"]["id"],
            pause_id
        );
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn replaying_a_replaced_goal_cannot_displace_its_successor() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    let start = "session.active.goal.set";
    let original = json!({"operation_id":"original","text":"First goal"});
    let first = client.hold(&session).await?;
    client.call(Some(&session), start, original.clone()).await?;
    client.wait(&session, &first).await?;
    let original_id = client.state(&session).await?["session"]["active_task"]["id"].clone();
    let next = client.hold(&session).await?;
    client
        .call(
            Some(&session),
            start,
            json!({"operation_id":"replacement","text":"Second goal"}),
        )
        .await?;
    client.release(&session, &first).await?;
    client.wait(&session, &next).await?;
    let replacement = client.state(&session).await?["session"]["active_task"]["id"].clone();
    assert_ne!(replacement, original_id);
    client.call(Some(&session), start, original).await?;
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["id"],
        replacement
    );
    let events = serde_json::to_string(&store.list_session_event(&session)?)?;
    assert_eq!(events.matches("Task replaced").count(), 1);
    let pause = json!({"operation_id":"pause"});
    client
        .call(Some(&session), "session.active.goal.pause", pause.clone())
        .await?;
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "paused"
    );
    let chat = client.hold_turn(&session).await?;
    let state = client.state(&session).await?;
    assert_eq!(state["status"]["kind"], "working");
    assert_eq!(state["session"]["active_task"]["status"], "paused");
    client
        .release(&session, chat["id"].as_str().unwrap())
        .await?;
    let clear = json!({"operation_id":"clear"});
    client
        .call(Some(&session), "session.active.goal.clear", clear.clone())
        .await?;
    client
        .call(Some(&session), "session.active.goal.pause", pause)
        .await?;
    client
        .call(Some(&session), "session.active.goal.clear", clear)
        .await?;
    assert!(client.state(&session).await?["session"]["active_task"].is_null());
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn resumed_goal_keeps_its_original_checkpoint_owner() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    std::fs::write(workspace.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let (session, store) = client.open_with(options).await?;
    let owner = Some(session.as_str());
    let first = client.hold(&session).await?;
    client
        .call(
            owner,
            "session.active.goal.set",
            json!({"operation_id":"start","text":"Keep the task change baseline"}),
        )
        .await?;
    client.wait(&session, &first).await?;
    let task = client.state(&session).await?["session"]["active_task"]["id"].clone();
    client
        .call(
            owner,
            "session.active.goal.pause",
            json!({"operation_id":"pause"}),
        )
        .await?;
    let next = client.hold(&session).await?;
    client
        .call(
            owner,
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    client.wait(&session, &next).await?;
    let history = store.list_exchange(&session)?;
    let current = history.last().context("missing resumed turn")?;
    assert_eq!(
        current
            .check_owner
            .as_deref()
            .context("missing change owner")?,
        task.as_str().unwrap()
    );
    client.cancel_turn(&session).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
