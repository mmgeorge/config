use super::*;
use forge_harness::exchange::ExchangeOpening;
use forge_provider_api::CompactionState;

#[tokio::test]
async fn compaction_restarts_the_interrupted_turn_even_when_declined() -> Result<()> {
    for declined in [false, true] {
        let mut test = Test::new().await?;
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
            .request(
                Some(&test.session),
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
        let exchanges = settled(&test.store, &test.session, 1).await?;
        let exchange = &exchanges[0];
        assert_eq!(exchange.state(), ExchangeState::Complete);
        assert!(exchange.turn.len() >= 2);
        let compactions = test.store.list_compaction(&test.session)?;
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

async fn active_task(test: &mut Test) -> Result<Value> {
    Ok(test.client.state(&test.session).await?["session"]["active_task"].take())
}

#[tokio::test]
async fn task_changes_preserve_the_chat_turn_and_start_the_next_exchange() -> Result<()> {
    for kind in ["goal", "plan"] {
        let mut test = Test::new().await?;
        let chat = test.client.hold_turn(&test.session).await?;
        let successor = test.client.hold(&test.session).await?;
        let command = json!({"operation_id":"start","action":kind,"text":"Inspect startup"});
        let reply = test
            .client
            .call(
                Some(&test.session),
                "session.active.command.apply",
                command.clone(),
            )
            .await?;
        assert_ne!(reply["state"], "failed", "{reply}");
        let state = test.client.state(&test.session).await?;
        let task = &state["session"]["active_task"];
        assert_eq!(task["kind"], kind, "{task}");
        assert_eq!(task["entry"]["delivery"], "pending", "{task}");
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
        let state = test.client.state(&test.session).await?;
        assert_eq!(state["session"]["active_task"]["status"], "paused");
        let pause_id = state["session"]["active_task"]["id"].clone();
        test.client
            .call(Some(&test.session), "session.active.command.apply", command)
            .await?;
        assert_eq!(
            active_task(&mut test).await?["id"],
            pause_id
        );
        test.shutdown().await?;
    }
    Ok(())
}

#[tokio::test]
async fn replaying_a_replaced_goal_cannot_displace_its_successor() -> Result<()> {
    let mut test = Test::new().await?;
    let start = "session.active.goal.set";
    let original = json!({"operation_id":"original","text":"First goal"});
    let first = test.client.hold(&test.session).await?;
    test.client
        .call(Some(&test.session), start, original.clone())
        .await?;
    test.client.wait(&test.session, &first).await?;
    let original_id = active_task(&mut test).await?["id"].clone();
    let next = test.client.hold(&test.session).await?;
    test.client
        .call(
            Some(&test.session),
            start,
            json!({"operation_id":"replacement","text":"Second goal"}),
        )
        .await?;
    test.client.release(&test.session, &first).await?;
    test.client.wait(&test.session, &next).await?;
    let replacement = active_task(&mut test).await?["id"].clone();
    assert_ne!(replacement, original_id);
    test.client
        .call(Some(&test.session), start, original)
        .await?;
    assert_eq!(
        active_task(&mut test).await?["id"],
        replacement
    );
    let events = serde_json::to_string(&test.store.list_session_event(&test.session)?)?;
    assert_eq!(events.matches("Task replaced").count(), 1);
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}

#[tokio::test]
async fn replaying_pause_after_clear_does_not_restore_a_goal() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client.call(Some(&test.session), "session.active.goal.set", json!({"operation_id":"goal","text":"Inspect the code"})).await?;
    test.client.wait(&test.session, &hold).await?;
    let pause = json!({"operation_id":"pause"});
    test.client
        .call(
            Some(&test.session),
            "session.active.goal.pause",
            pause.clone(),
        )
        .await?;
    assert_eq!(
        active_task(&mut test).await?["status"],
        "paused"
    );
    let chat = test.client.hold_turn(&test.session).await?;
    let state = test.client.state(&test.session).await?;
    assert_eq!(state["status"]["kind"], "working");
    assert_eq!(state["session"]["active_task"]["status"], "paused");
    test.client.release(&test.session, &chat).await?;
    let clear = json!({"operation_id":"clear"});
    test.client
        .call(
            Some(&test.session),
            "session.active.goal.clear",
            clear.clone(),
        )
        .await?;
    test.client
        .call(Some(&test.session), "session.active.goal.pause", pause)
        .await?;
    test.client
        .call(Some(&test.session), "session.active.goal.clear", clear)
        .await?;
    assert!(active_task(&mut test).await?.is_null());
    test.shutdown().await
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
