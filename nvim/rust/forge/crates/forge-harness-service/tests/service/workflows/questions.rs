use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::{buffer::session::PresentationRequest, plan::PlanState};

fn ask(wait: bool) -> Value {
    json!({"kind":"tool_call","name":"question_ask","arguments":{
        "wait":wait,"questions":[{"header":"Points","question":"How are points computed?",
        "options":[{"label":"Per unit of subtotal","description":"One point per currency unit."}]}]
    }})
}

async fn pending(client: &mut Client<'_>, session: &str) -> Result<Value> {
    loop {
        let state = client.state(session).await?;
        let question = &state["questions"]["questions"][0];
        if question["resolution"]["kind"] == "pending" {
            return Ok(question.clone());
        }
        tokio::task::yield_now().await;
    }
}

fn answer(question: &Value) -> Value {
    json!({"operation_id":"answer-points","answers":[{
        "question_id":question["id"],"revision":question["content"]["revision"],
        "action":{"kind":"answer","answer":{"kind":"other","text":"One per unit"}}
    }]})
}

#[tokio::test]
async fn required_goal_answer_is_delivered_once_and_replay_keeps_its_receipt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .script(&session, json!([ask(true)]), json!("completed"))
        .await?;
    client
        .call(
            Some(&session),
            "session.active.goal.set",
            json!({
                "operation_id":"goal","objective":"Review the point system"
            }),
        )
        .await?;
    let question = pending(&mut client, &session).await?;
    client
        .script(
            &session,
            json!([
                {"kind":"barrier","id":"answer-successor"},
                {"kind":"tool_call","name":"goal_blocked","arguments":{"reason":"Confirm scope"}}
            ]),
            json!("completed"),
        )
        .await?;
    let method = "session.active.question.answer_batch";
    let reply = client
        .call(Some(&session), method, answer(&question))
        .await?;
    assert_eq!(reply["questions"][0]["resolution"]["kind"], "answered");
    let repeated = client
        .call(Some(&session), method, answer(&question))
        .await?;
    assert_eq!(repeated, reply);
    client.wait(&session, "answer-successor").await?;
    let state = client.state(&session).await?;
    assert!(state["input"]["messages"].as_array().unwrap().is_empty());
    client.release(&session, "answer-successor").await?;
    loop {
        let state = client.state(&session).await?;
        if state["session"]["active_task"]["status"] == "blocked" {
            break;
        }
        tokio::task::yield_now().await;
    }
    let exchanges = store.list_exchange(&session)?;
    assert_eq!(
        exchanges
            .iter()
            .map(|exchange| exchange.turn.len())
            .sum::<usize>(),
        2,
        "answer replay admitted another turn"
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

async fn plan(client: &mut Client<'_>, session: &str) -> Result<()> {
    client
        .call(
            Some(session),
            "session.active.command.apply",
            json!({
                "operation_id":"plan","action":"plan","text":"Add a loyalty points field"
            }),
        )
        .await?;
    Ok(())
}

#[tokio::test]
async fn waiting_question_shows_the_answer_before_native_completion() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join("answer & source.txt"), "Points policy")?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let document = DocumentId("live-answer".into());
    host.document(
        Some(session.clone()),
        PresentationRequest::Open {
            document: document.clone(),
            view: ViewId("answer-view".into()),
            width: WidthProfile::default(),
        },
        &client.sink,
    )
    .await?;
    client
        .script(
            &session,
            json!([
                ask(true),{"kind":"barrier","id":"after-answer"},
                {"kind":"message","content":"response","text":"I will plan with that rate."}
            ]),
            json!("completed"),
        )
        .await?;
    plan(&mut client, &session).await?;
    let question = pending(&mut client, &session).await?;
    let mut decision = answer(&question);
    decision["answers"][0]["attachments"] = json!(["answer & source.txt"]);
    let mut stale = decision.clone();
    stale["answers"][0]["revision"] = json!(2);
    let method = "session.active.question.answer_batch";
    let error = client.request(Some(&session), method, stale).await;
    assert!(error.is_err() || error?["error"].is_object());
    let answered = client.call(Some(&session), method, decision).await?;
    let text = answered["questions"][0]["resolution"]["answer"]["text"]
        .as_str()
        .context("missing freeform answer")?;
    assert_eq!(text.matches("answer &amp; source.txt").count(), 1, "{text}");
    client.wait(&session, "after-answer").await?;
    let snapshot = host
        .document(
            Some(session.clone()),
            PresentationRequest::Snapshot { document },
            &client.sink,
        )
        .await?
        .to_string();
    assert!(snapshot.contains("Answered 1 question"), "{snapshot}");
    assert!(!snapshot.contains("Awaiting answer"));
    client.release(&session, "after-answer").await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn planning_questions_pause_progress_until_answer_or_cancellation() -> Result<()> {
    for cancel in [false, true] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = client.open_session(&root).await?;
        client.script(&session,json!([
            ask(false),{"kind":"message","content":"response","text":"I will plan once you answer."}
        ]),json!("completed")).await?;
        plan(&mut client, &session).await?;
        let question = pending(&mut client, &session).await?;
        while client.state(&session).await?["status"]["kind"] != "awaiting_input" {
            tokio::task::yield_now().await;
        }
        let draft = store.list_plan(&session)?.pop().context("missing draft")?;
        assert_eq!(draft.generation.budget.consecutive_no_progress, 0);
        assert_eq!(store.list_exchange(&session)?.len(), 1);
        if cancel {
            client
                .call(
                    Some(&session),
                    "session.active.goal.clear",
                    json!({"operation_id":"clear-plan"}),
                )
                .await?;
            let state = client.state(&session).await?;
            assert!(state["session"]["active_task"].is_null());
            let preview = client
                .call(
                    Some(&session),
                    "session.preview",
                    json!({"session_id":session}),
                )
                .await?;
            assert!(!preview.to_string().contains("Question lost"));
        } else {
            client
                .call(
                    Some(&session),
                    "session.active.question.answer_batch",
                    answer(&question),
                )
                .await?;
            while store.load_plan(&draft.id)?.context("missing plan")?.state
                != PlanState::AwaitingReview
            {
                tokio::task::yield_now().await;
            }
        }
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn reopening_a_lost_question_pauses_planning_and_accepts_a_typed_answer() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .script(
            &session,
            json!([ask(false),{"kind":"message","content":"response","text":"Please answer."}]),
            json!("completed"),
        )
        .await?;
    plan(&mut client, &session).await?;
    while client.state(&session).await?["status"]["kind"] != "awaiting_input" {
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    reopened.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&reopened);
    client
        .call(
            Some(&session),
            "session.resume",
            json!({"session_id":session}),
        )
        .await?;
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "paused"
    );
    let timeline = serde_json::to_string(&store.list_session_event(&session)?)?;
    assert!(
        timeline.contains("Question lost: Points") && timeline.contains("/task resume"),
        "{timeline}"
    );
    let typed = "One point per unit of subtotal.";
    client.submit(&session, "typed", typed).await?;
    loop {
        if store
            .list_exchange(&session)?
            .iter()
            .any(|e| e.prompt == typed && e.state() == ExchangeState::Complete)
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    client
        .call(
            Some(&session),
            "session.active.goal.resume",
            json!({"operation_id":"resume-plan"}),
        )
        .await?;
    while store.list_plan(&session)?.pop().context("lost plan")?.state != PlanState::AwaitingReview
    {
        tokio::task::yield_now().await;
    }
    reopened.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn a_stopped_goals_answer_skips_chat_and_follows_the_resumed_goal_once() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let owner = Some(session.as_str());
    client
        .script(
            &session,
            json!([ask(false),{"kind":"barrier","id":"working"}]),
            json!("completed"),
        )
        .await?;
    client
        .call(
            owner,
            "session.active.goal.set",
            json!({"operation_id":"goal","objective":"Review the point system"}),
        )
        .await?;
    client.wait(&session, "working").await?;
    let question = pending(&mut client, &session).await?;
    client.cancel_turn(&session).await?;
    let reply = client
        .call(
            owner,
            "session.active.question.answer_batch",
            answer(&question),
        )
        .await?;
    assert_eq!(reply["questions"][0]["resolution"]["kind"], "answered");
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "paused"
    );
    let chat = client.hold(&session).await?;
    client.submit(&session, "chat", "Inspect startup").await?;
    let prompt = client.wait(&session, &chat).await?;
    let text = prompt["prompt"].as_str().context("missing chat prompt")?;
    assert!(
        text.contains("Inspect startup") && !text.contains("One per unit"),
        "{text}"
    );
    client.release(&session, &chat).await?;
    while client.state(&session).await?["status"]["kind"] == "working" {
        tokio::task::yield_now().await;
    }
    let next = client.hold(&session).await?;
    client
        .call(
            owner,
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    let prompt = client.wait(&session, &next).await?;
    let text = prompt["prompt"]
        .as_str()
        .context("missing resumed goal prompt")?;
    assert_eq!(text.matches("One per unit").count(), 1, "{text}");
    client
        .mock(&session, json!({"operation":"cancel","id":next}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
