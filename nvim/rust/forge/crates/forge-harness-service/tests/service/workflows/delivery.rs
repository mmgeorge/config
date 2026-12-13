use super::*;

#[tokio::test]
async fn idle_interrupt_keeps_input_unchanged_and_permission_replays_are_idempotent() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let before = client.state(&session).await?;
    let reply = client
        .call(Some(&session), "session.active.turn.interrupt", json!({}))
        .await?;
    assert_eq!(reply["outcome"]["result"]["disposition"], "no_work");
    client.cancel_turn(&session).await?;
    let idle = client.state(&session).await?;
    assert_eq!(idle["status"]["kind"], "idle");
    assert_eq!(idle["input"]["messages"], before["input"]["messages"]);
    let initial = &before["session"]["access"]["write_access"];
    for operation in ["first", "second", "first"] {
        client
            .call(
                Some(&session),
                "session.active.permission.set",
                json!({
                    "operation_id":operation,"change":{"kind":"toggle_write_enabled"}
                }),
            )
            .await?;
        let current = client.state(&session).await?;
        let write = &current["session"]["access"]["write_access"];
        if operation == "second" {
            assert_eq!(write, initial);
        }
    }
    assert_eq!(
        client.state(&session).await?["session"]["access"]["write_access"],
        *initial
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn usage_and_context_inspection_leave_the_live_prompt_alone() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    let hold = client.hold_turn(&session).await?;
    let owner = Some(session.as_str());
    let before = client
        .call(owner, "session.active.input.get", json!({}))
        .await?;
    let report = client
        .call(
            owner,
            "session.active.provider.context.get",
            json!({"kind":"snapshot"}),
        )
        .await?;
    assert_eq!(report["session_id"], session);
    assert_eq!(
        client
            .call(owner, "session.active.provider.usage.get", json!({}))
            .await?,
        Value::Null
    );
    assert!(
        client
            .call(owner, "session.usage.tokens.get", json!({}))
            .await?["main"]
            .is_array()
    );
    let after = client
        .call(owner, "session.active.input.get", json!({}))
        .await?;
    assert_eq!(before["messages"], after["messages"]);
    client
        .release(&session, hold["id"].as_str().unwrap())
        .await?;
    assert_eq!(settled(&store, &session, 1).await?[0].turn.len(), 1);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn retry_after_pre_dispatch_failure_keeps_one_authored_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let hold = client.hold_turn(&session).await?;
    client
        .script(
            &session,
            json!([]),
            json!({"rejected_before_dispatch":"timeout"}),
        )
        .await?;
    client
        .call(
            Some(&session),
            "session.active.input.apply",
            json!({
                "id":"queue-retry","action":{"kind":"submit","message":{
                    "id":"retry-message","text":"Try once more","intent":"queue","attachments":[]
                }}
            }),
        )
        .await?;
    client
        .release(&session, hold["id"].as_str().unwrap())
        .await?;
    let failed = loop {
        let state = client.state(&session).await?;
        if let Some(message) = state["input"]["messages"]
            .as_array()
            .unwrap()
            .iter()
            .find(|m| m["id"] == "retry-message" && m["delivery"] == "failed")
            && state["status"]["kind"] == "idle"
        {
            break message.clone();
        }
        tokio::task::yield_now().await;
    };
    assert!(
        failed.to_string().to_lowercase().contains("timeout"),
        "{failed}"
    );
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the retry keeps the authored prompt record"
    )]
    let database =
        forge_harness_storage::database::HistoryConnection::read_only(&root.path().join("data"))?;
    let authored: i64 = database.query_row(
        "SELECT MAX(id) FROM prompt WHERE session_id = ?1",
        [&session],
        |row| row.get(0),
    )?;
    let retry = json!({"id":"retry","action":{"kind":"retry","id":"retry-message","revision":failed["revision"]}});
    for _ in 0..2 {
        let response = client
            .call(Some(&session), "session.active.input.apply", retry.clone())
            .await?;
        assert!(response["error"].is_null(), "{response}");
    }
    loop {
        let state = client.state(&session).await?;
        if state["input"]["messages"] == json!([]) && state["status"]["kind"] == "idle" {
            break;
        }
        tokio::task::yield_now().await;
    }
    let delivered: (usize,i64) = database.query_row(
        "SELECT count(*), MAX(opening_prompt_id) FROM exchange WHERE session_id=?1 AND opening_input_id='retry-message' AND state=3",
        [&session], |row| Ok((row.get(0)?,row.get(1)?)))?;
    assert_eq!(delivered, (1, authored));
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn steering_a_child_report_continuation_keeps_the_parent_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .call(
            Some(&session),
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;
    client.script(&session,json!([
        {"kind":"barrier","id":"before-delegation"},
        {"kind":"tool_call","name":"agent_spawn","arguments":{"profile":"worker","text":"Inspect the sources"}},
        {"kind":"message","content":"response","text":"Waiting for the child"}
    ]), json!("completed")).await?;
    client
        .submit(&session, "delegate", "Delegate an inspection")
        .await?;
    client.wait(&session, "before-delegation").await?;
    let hold = client.hold(&session).await?;
    client.release(&session, "before-delegation").await?;
    let report = client.wait(&session, &hold).await?;
    assert!(
        report["prompt"].as_str().unwrap().contains("final_answer"),
        "{report}"
    );
    for id in ["Name the exported types", "Include source paths"] {
        client.submit(&session, id, id).await?;
    }
    loop {
        let queue = client
            .call(Some(&session), "session.active.input.get", json!({}))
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
    client.release(&session, &hold).await?;
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let content = serde_json::to_string(&exchanges[0])?;
    for expected in ["Name the exported types", "Include source paths"] {
        assert!(content.contains(expected), "{content}");
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn automatic_handoff_never_publishes_idle_between_turns() -> Result<()> {
    for goal in [false, true] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, _) = client.open_session(&root).await?;
        let first = client.hold(&session).await?;
        if goal {
            client
                .call(
                    Some(&session),
                    "session.active.goal.set",
                    json!({"operation_id":"start-goal","objective":"Keep working"}),
                )
                .await?;
        } else {
            client
                .submit(&session, "first", "Inspect the sources")
                .await?;
        }
        client.wait(&session, &first).await?;
        if !goal {
            client
                .call(
                    Some(&session),
                    "session.active.input.apply",
                    json!({
                        "id":"queue-next","action":{"kind":"submit","message":{
                            "id":"next","text":"Read the report","intent":"queue","attachments":[]
                        }}
                    }),
                )
                .await?;
        }
        let next = client.hold(&session).await?;
        // Only publications after the hold reply describe the handoff.
        client.pending.clear();
        let method = "session.active.provider.mock_response";
        client
            .send(
                Some(&session),
                method,
                json!({"operation":"release","id":first}),
            )
            .await?;
        let waiting = client
            .send(
                Some(&session),
                method,
                json!({"operation":"wait","id":next}),
            )
            .await?;
        // Delivery of the RPC reply is independent of the visual publication lane.
        // Observe the actual transition through the first working frame of the successor.
        let mut handoff = false;
        let mut working = false;
        let mut reached = false;
        while !(reached && working) {
            let message = client.frame().await?;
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
        client
            .mock(&session, json!({"operation":"cancel","id":next}))
            .await?;
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}
