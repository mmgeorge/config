use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::{buffer::session::PresentationRequest, plan::PlanState};
use forge_test::provider::step;

use forge_provider_api::testing::TestPromptStep;

fn ask(wait: bool) -> TestPromptStep {
    step::tool(
        "question_ask",
        json!({
            "wait":wait,"questions":[{"header":"Points","question":"How are points computed?",
            "options":[{"label":"Per unit of subtotal","description":"One point per currency unit."}]}]
        }),
    )
}

async fn pending(client: &mut Client, session: &str) -> Result<Value> {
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
    let mut test = Test::new().await?;
    test.provider().turn([ask(true)]).await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.goal.set",
            json!({
                "operation_id":"goal","objective":"Review the point system"
            }),
        )
        .await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.provider()
        .turn([
            step::barrier("answer-successor"),
            step::tool("goal_blocked", json!({"reason":"Confirm scope"})),
        ])
        .await?;
    let method = "session.active.question.answer_batch";
    let reply = test
        .client
        .call(Some(&test.session), method, answer(&question))
        .await?;
    assert_eq!(reply["questions"][0]["resolution"]["kind"], "answered");
    let repeated = test
        .client
        .call(Some(&test.session), method, answer(&question))
        .await?;
    assert_eq!(repeated, reply);
    test.client.wait(&test.session, "answer-successor").await?;
    let state = test.client.state(&test.session).await?;
    assert!(state["input"]["messages"].as_array().unwrap().is_empty());
    test.client
        .release(&test.session, "answer-successor")
        .await?;
    loop {
        let state = test.client.state(&test.session).await?;
        if state["session"]["active_task"]["status"] == "blocked" {
            break;
        }
        tokio::task::yield_now().await;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    assert_eq!(
        exchanges
            .iter()
            .map(|exchange| exchange.turn.len())
            .sum::<usize>(),
        2,
        "answer replay admitted another turn"
    );
    test.shutdown().await
}

async fn plan(client: &mut Client, session: &str) -> Result<()> {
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
    let mut test = Test::new().state(root.into()).await?;
    let document = DocumentId("live-answer".into());
    test.client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("answer-view".into()),
                width: WidthProfile::default(),
            },
            &test.client.sink,
        )
        .await?;
    test.provider()
        .turn([
            ask(true),
            step::barrier("after-answer"),
            step::response("I will plan with that rate."),
        ])
        .await?;
    plan(&mut test.client, &test.session).await?;
    let question = pending(&mut test.client, &test.session).await?;
    let mut decision = answer(&question);
    decision["answers"][0]["attachments"] = json!(["answer & source.txt"]);
    let mut stale = decision.clone();
    stale["answers"][0]["revision"] = json!(2);
    let method = "session.active.question.answer_batch";
    let error = test
        .client
        .request(Some(&test.session), method, stale)
        .await;
    assert!(error.is_err() || error?["error"].is_object());
    let answered = test
        .client
        .call(Some(&test.session), method, decision)
        .await?;
    let text = answered["questions"][0]["resolution"]["answer"]["text"]
        .as_str()
        .context("missing freeform answer")?;
    assert_eq!(text.matches("answer &amp; source.txt").count(), 1, "{text}");
    test.client.wait(&test.session, "after-answer").await?;
    let snapshot = test
        .client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::Snapshot { document },
            &test.client.sink,
        )
        .await?
        .to_string();
    assert!(snapshot.contains("Answered 1 question"), "{snapshot}");
    assert!(!snapshot.contains("Awaiting answer"));
    test.client.release(&test.session, "after-answer").await?;
    test.shutdown().await
}

#[tokio::test]
async fn planning_questions_pause_progress_until_answer_or_cancellation() -> Result<()> {
    for cancel in [false, true] {
        let mut test = Test::new().await?;
        test.provider()
            .turn([ask(false), step::response("I will plan once you answer.")])
            .await?;
        plan(&mut test.client, &test.session).await?;
        let question = pending(&mut test.client, &test.session).await?;
        while test.client.state(&test.session).await?["status"]["kind"] != "awaiting_input" {
            tokio::task::yield_now().await;
        }
        let draft = test
            .store
            .list_plan(&test.session)?
            .pop()
            .context("missing draft")?;
        assert_eq!(draft.generation.budget.consecutive_no_progress, 0);
        assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
        if cancel {
            test.client
                .call(
                    Some(&test.session),
                    "session.active.goal.clear",
                    json!({"operation_id":"clear-plan"}),
                )
                .await?;
            let state = test.client.state(&test.session).await?;
            assert!(state["session"]["active_task"].is_null());
            let preview = test
                .client
                .call(
                    Some(&test.session),
                    "session.preview",
                    json!({"session_id":test.session}),
                )
                .await?;
            assert!(!preview.to_string().contains("Question lost"));
        } else {
            test.client
                .call(
                    Some(&test.session),
                    "session.active.question.answer_batch",
                    answer(&question),
                )
                .await?;
            while test
                .store
                .load_plan(&draft.id)?
                .context("missing plan")?
                .state
                != PlanState::AwaitingReview
            {
                tokio::task::yield_now().await;
            }
        }
        test.shutdown().await?;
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
        .provider(&session)
        .turn([ask(false), step::response("Please answer.")])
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
    let mut test = Test::new().await?;
    test.provider()
        .turn([ask(false), step::barrier("working")])
        .await?;
    let owner = Some(test.session.as_str());
    test.client
        .call(
            owner,
            "session.active.goal.set",
            json!({"operation_id":"goal","objective":"Review the point system"}),
        )
        .await?;
    test.client.wait(&test.session, "working").await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.client.cancel_turn(&test.session).await?;
    let reply = test
        .client
        .call(
            owner,
            "session.active.question.answer_batch",
            answer(&question),
        )
        .await?;
    assert_eq!(reply["questions"][0]["resolution"]["kind"], "answered");
    assert_eq!(
        test.client.state(&test.session).await?["session"]["active_task"]["status"],
        "paused"
    );
    let chat = test.client.hold(&test.session).await?;
    test.client
        .submit(&test.session, "chat", "Inspect startup")
        .await?;
    let prompt = test.client.wait(&test.session, &chat).await?;
    let text = prompt["prompt"].as_str().context("missing chat prompt")?;
    assert!(
        text.contains("Inspect startup") && !text.contains("One per unit"),
        "{text}"
    );
    test.client.release(&test.session, &chat).await?;
    while test.client.state(&test.session).await?["status"]["kind"] == "working" {
        tokio::task::yield_now().await;
    }
    let next = test.client.hold(&test.session).await?;
    test.client
        .call(
            owner,
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    let prompt = test.client.wait(&test.session, &next).await?;
    let text = prompt["prompt"]
        .as_str()
        .context("missing resumed goal prompt")?;
    assert_eq!(text.matches("One per unit").count(), 1, "{text}");
    test.client
        .provider(&test.session)
        .cancel_hold(&next)
        .await?;
    test.shutdown().await
}
