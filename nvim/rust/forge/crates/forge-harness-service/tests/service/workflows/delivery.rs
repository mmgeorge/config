use super::*;
use forge_provider_api::{ProviderFailureKind, testing::TestPromptTerminal};
use forge_test::provider::step;

#[tokio::test]
async fn idle_interrupt_keeps_input_unchanged() -> Result<()> {
    let mut test = Test::new().await?;
    let before = test.client.state(&test.session).await?;
    let reply = test
        .client
        .call(
            Some(&test.session),
            "session.active.turn.interrupt",
            json!({}),
        )
        .await?;
    assert_eq!(reply["outcome"]["result"]["disposition"], "no_work");
    test.client.cancel_turn(&test.session).await?;
    let idle = test.client.state(&test.session).await?;
    assert_eq!(idle["status"]["kind"], "idle");
    assert_eq!(idle["input"]["messages"], before["input"]["messages"]);
    test.shutdown().await
}

#[tokio::test]
async fn permission_replays_are_idempotent() -> Result<()> {
    let mut test = Test::new().await?;
    let before = test.client.state(&test.session).await?;
    let initial = &before["session"]["access"]["write_access"];
    for (operation, changed) in [("first", true), ("second", false), ("first", false)] {
        test.client
            .call(
                Some(&test.session),
                "session.active.permission.set",
                json!({
                    "operation_id":operation,"change":{"kind":"toggle_write_enabled"}
                }),
            )
            .await?;
        let current = test.client.state(&test.session).await?;
        let write = &current["session"]["access"]["write_access"];
        assert_eq!(write != initial, changed, "operation {operation}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn usage_and_context_inspection_leave_the_live_prompt_alone() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let owner = Some(test.session.as_str());
    let before = test
        .client
        .call(owner, "session.active.input.get", json!({}))
        .await?;
    let report = test
        .client
        .call(
            owner,
            "session.active.provider.context.get",
            json!({"kind":"snapshot"}),
        )
        .await?;
    assert_eq!(report["session_id"], test.session);
    assert_eq!(
        test.client
            .call(owner, "session.active.provider.usage.get", json!({}))
            .await?,
        Value::Null
    );
    assert!(
        test.client
            .call(owner, "session.usage.tokens.get", json!({}))
            .await?["main"]
            .is_array()
    );
    let after = test
        .client
        .call(owner, "session.active.input.get", json!({}))
        .await?;
    assert_eq!(before["messages"], after["messages"]);
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 1).await?[0].turn.len(),
        1
    );
    test.shutdown().await
}

async fn failed_input(test: &mut Test, id: &str) -> Result<Value> {
    loop {
        let state = test.client.state(&test.session).await?;
        if state["status"]["kind"] == "idle"
            && let Some(message) = state["input"]["messages"]
                .as_array()
                .unwrap()
                .iter()
                .find(|m| m["id"] == id && m["delivery"] == "failed")
        {
            return Ok(message.clone());
        }
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn retry_after_pre_dispatch_failure_keeps_one_authored_prompt() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    test.provider()
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(ProviderFailureKind::Timeout),
        )
        .await?;
    test.client
        .queue(&test.session, "retry-message", "Try once more")
        .await?;
    test.client.release(&test.session, &hold).await?;
    let failed = failed_input(&mut test, "retry-message").await?;
    assert!(
        failed.to_string().to_lowercase().contains("timeout"),
        "{failed}"
    );
    let authored = test
        .store
        .latest_prompt_id(&test.session)?
        .context("missing authored prompt after dispatch failure")?;
    let retry = json!({"id":"retry","action":{"kind":"retry","id":"retry-message","revision":failed["revision"]}});
    for _ in 0..2 {
        let response = test
            .client
            .call(
                Some(&test.session),
                "session.active.input.apply",
                retry.clone(),
            )
            .await?;
        assert!(response["error"].is_null(), "{response}");
    }
    loop {
        let state = test.client.state(&test.session).await?;
        if state["input"]["messages"] == json!([]) && state["status"]["kind"] == "idle" {
            break;
        }
        tokio::task::yield_now().await;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    // The rejected attempt also owns a history row for this input.
    let mut deliveries = exchanges.iter().filter(|exchange| {
        exchange.input_message_id.as_deref() == Some("retry-message")
            && exchange.state() == ExchangeState::Complete
    });
    let delivered = deliveries.next().context("missing retried exchange")?;
    assert_eq!(test.store.opening_prompt_id(&delivered.id)?, Some(authored));
    assert!(deliveries.next().is_none(), "retry delivered twice");
    assert_eq!(test.store.latest_prompt_id(&test.session)?, Some(authored));
    test.shutdown().await
}

#[tokio::test]
async fn steering_a_child_report_continuation_keeps_the_parent_exchange() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;
    test.provider()
        .turn([
            step::barrier("before-delegation"),
            step::tool(
                "agent_spawn",
                json!({"profile":"worker","text":"Inspect the sources"}),
            ),
            step::response("Waiting for the child"),
        ])
        .await?;
    test.submit("Delegate an inspection").await?;
    test.client.wait(&test.session, "before-delegation").await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .release(&test.session, "before-delegation")
        .await?;
    let report = test.client.wait(&test.session, &hold).await?;
    assert!(
        report["prompt"].as_str().unwrap().contains("final_answer"),
        "{report}"
    );
    let instructions = ["Name the exported types", "Include source paths"];
    for text in instructions {
        test.submit(text).await?;
    }
    loop {
        let queue = test
            .client
            .call(Some(&test.session), "session.active.input.get", json!({}))
            .await?;
        if queue["messages"]
            .as_array()
            .unwrap()
            .iter()
            .all(|m| m["delivery"] == "accepted")
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, &hold).await?;
    let exchanges = settled(&test.store, &test.session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let content = serde_json::to_string(&exchanges[0])?;
    for expected in instructions {
        assert!(content.contains(expected), "{content}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn automatic_handoff_never_publishes_idle_between_turns() -> Result<()> {
    for goal in [false, true] {
        let mut test = Test::new().await?;
        let first = test.client.hold(&test.session).await?;
        if goal {
            test.client
                .call(
                    Some(&test.session),
                    "session.active.goal.set",
                    json!({"operation_id":"start-goal","objective":"Keep working"}),
                )
                .await?;
        } else {
            test.submit("Inspect the sources").await?;
        }
        test.client.wait(&test.session, &first).await?;
        if !goal {
            test.queue("Read the report").await?;
        }
        let next = test.client.hold(&test.session).await?;
        // Only publications after the hold reply describe the handoff.
        test.client.discard_buffered_notifications();
        test.client.send_release(&test.session, &first).await?;
        let waiting = test.client.send_wait(&test.session, &next).await?;
        // Delivery of the RPC reply is independent of the visual publication lane.
        // Observe the actual transition through the first working frame of the successor.
        let mut handoff = false;
        let mut working = false;
        let mut reached = false;
        while !(reached && working) {
            let message = test.client.frame().await?;
            if message["id"] == waiting {
                assert!(message["error"].is_null(), "{message}");
                reached = true;
                continue;
            }
            let status = match message["event"].as_str() {
                Some("document_changed") if !goal => &message["payload"]["status"],
                Some("session_changed") if goal => &message["payload"]["snapshot"]["status"],
                _ => continue,
            };
            assert_ne!(status["kind"], "idle", "{message}");
            if status["activity"] == "handing_off" {
                handoff = true;
            } else if handoff && status["kind"] == "working" {
                working = true;
            }
        }
        test.client
            .provider(&test.session)
            .cancel_hold(&next)
            .await?;
        test.shutdown().await?;
    }
    Ok(())
}
