use super::*;
use forge_harness::plan::PlanState;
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

async fn start_goal(client: &mut Client, session: &str) -> Result<()> {
    client
        .call(
            Some(session),
            "session.active.goal.set",
            json!({"operation_id":"goal","objective":"Review the point system"}),
        )
        .await?;
    Ok(())
}

async fn send_answer(test: &mut Test, question: &Value) -> Result<Value> {
    test.client
        .call(
            Some(&test.session),
            "session.active.question.answer_batch",
            answer(question),
        )
        .await
}

fn answer(question: &Value) -> Value {
    json!({"operation_id":"answer-points","answers":[{
        "question_id":question["id"],"revision":question["content"]["revision"],
        "action":{"kind":"answer","answer":{"kind":"other","text":"One per unit"}}
    }]})
}

#[tokio::test]
async fn clarification_does_not_answer_and_revision_rejects_stale_choices_atomically() -> Result<()>
{
    let mut test = Test::new().await?;
    test.provider().turn([ask(false)]).await?;
    test.chat("Discuss the point system").await?;
    let original = pending(&mut test.client, &test.session).await?;
    let id = &original["id"];
    let revision = &original["content"]["revision"];
    test.provider()
        .turn([
            step::tool(
                "question_reply",
                json!({
                    "question_id":id, "revision":revision, "message_id":"clarify",
                    "text":"Only new purchases change."
                }),
            ),
            step::tool(
                "question_revise",
                json!({
                    "question_id":id, "revision":revision,
                    "draft":{"header":"Points","question":"How should new purchases count?",
                        "options":[{"label":"Per item","description":"One point per item."}]}
                }),
            ),
            step::barrier("revised"),
        ])
        .await?;
    let owner = Some(test.session.as_str());
    let method = "session.active.question.answer";
    test.client
        .call(
            owner,
            method,
            json!({"command":{
                "operation_id":"clarify", "question_id":id, "revision":revision,
                "action":{"kind":"clarify","text":"Does this change existing purchases?"}
            }}),
        )
        .await?;
    test.client.wait(&test.session, "revised").await?;
    let before = test.client.state(&test.session).await?;
    let revised = &before["questions"]["questions"][0];
    assert_eq!(revised["content"]["revision"], 2, "{revised}");
    assert_eq!(revised["content"]["options"][0]["label"], "Per item");
    assert_eq!(revised["resolution"]["kind"], "pending");
    assert_eq!(revised["discussion"][1]["reply_to"], "clarify");
    let stale = test
        .client
        .request(
            owner,
            method,
            json!({"command":{
                "operation_id":"stale", "question_id":id, "revision":revision,
                "action":{"kind":"answer","answer":{
                    "kind":"selected","option_id":original["content"]["options"][0]["id"]
                }}
            }}),
        )
        .await?;
    assert!(stale.get("error").is_some(), "{stale}");
    let after = test.client.state(&test.session).await?;
    assert_eq!(after["questions"], before["questions"]);
    assert_eq!(after["input"]["messages"], before["input"]["messages"]);
    test.client.release(&test.session, "revised").await?;
    test.shutdown().await
}

#[tokio::test]
async fn required_goal_answer_is_delivered_once_and_replay_keeps_its_receipt() -> Result<()> {
    let mut test = Test::new().await?;
    test.provider().turn([ask(true)]).await?;
    start_goal(&mut test.client, &test.session).await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.provider()
        .turn([
            step::barrier("answer-successor"),
            step::tool("goal_blocked", json!({"reason":"Confirm scope"})),
        ])
        .await?;
    let reply = send_answer(&mut test, &question).await?;
    assert_eq!(reply["questions"][0]["resolution"]["kind"], "answered");
    let repeated = send_answer(&mut test, &question).await?;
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
    let document = open_transcript(&test).await?;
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
    let snapshot = transcript_snapshot(&test, &document).await?.to_string();
    assert!(snapshot.contains("Answered 1 question"), "{snapshot}");
    assert!(!snapshot.contains("Awaiting answer"));
    test.client.release(&test.session, "after-answer").await?;
    test.shutdown().await
}

async fn plan_awaiting_answer() -> Result<(Test, Value, String)> {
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
    Ok((test, question, draft.id))
}

#[tokio::test]
async fn cancelling_a_plan_withdraws_its_question_without_losing_it() -> Result<()> {
    let (mut test, _, _) = plan_awaiting_answer().await?;
    let owner = Some(test.session.as_str());
    test.client
        .call(
            owner,
            "session.active.goal.clear",
            json!({"operation_id":"clear-plan"}),
        )
        .await?;
    let state = test.client.state(&test.session).await?;
    assert!(state["session"]["active_task"].is_null());
    let preview = test
        .client
        .call(owner, "session.preview", json!({"session_id":test.session}))
        .await?;
    assert!(!preview.to_string().contains("Question lost"));
    test.shutdown().await
}

#[tokio::test]
async fn answering_a_planning_question_resumes_the_draft() -> Result<()> {
    let (mut test, question, draft) = plan_awaiting_answer().await?;
    send_answer(&mut test, &question).await?;
    while test.store.load_plan(&draft)?.context("missing plan")?.state != PlanState::AwaitingReview
    {
        tokio::task::yield_now().await;
    }
    test.shutdown().await
}

#[tokio::test]
async fn reopening_a_lost_question_pauses_planning_and_accepts_a_typed_answer() -> Result<()> {
    let (test, _, draft) = plan_awaiting_answer().await?;
    let state = test.state.clone();
    let session = test.session.clone();
    test.shutdown().await?;
    let mut test = Test::new().state(state).resume(session).await?;
    let state = test.client.state(&test.session).await?;
    assert_eq!(state["session"]["active_task"]["status"], "paused");
    let timeline = serde_json::to_string(&test.store.list_session_event(&test.session)?)?;
    assert!(
        timeline.contains("Question lost: Points") && timeline.contains("/task resume"),
        "{timeline}"
    );
    let typed = "One point per unit of subtotal.";
    let response = test.chat(typed).await?;
    assert_eq!(response.prompt, typed);
    assert_eq!(response.state(), ExchangeState::Complete);
    test.client
        .call(
            Some(&test.session),
            "session.active.goal.resume",
            json!({"operation_id":"resume-plan"}),
        )
        .await?;
    while test.store.load_plan(&draft)?.context("lost plan")?.state != PlanState::AwaitingReview {
        tokio::task::yield_now().await;
    }
    test.shutdown().await
}

#[tokio::test]
async fn a_stopped_goals_answer_skips_chat_and_follows_the_resumed_goal_once() -> Result<()> {
    let mut test = Test::new().await?;
    test.provider()
        .turn([ask(false), step::barrier("working")])
        .await?;
    let owner = Some(test.session.as_str());
    start_goal(&mut test.client, &test.session).await?;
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
