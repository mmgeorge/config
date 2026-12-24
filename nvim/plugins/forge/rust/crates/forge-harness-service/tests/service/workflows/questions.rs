use super::*;
use forge_harness::attachment::PromptDraft;
use forge_harness::protocol::{SessionCommand, TaskCommandStatus};
use forge_harness::protocol::input::{ApplyInput, InputIntent, InputSubmissionTarget, SessionStatus};
use forge_harness::session::planning::{PlanElicitation, PlanQuestion, PlanQuestionSet, PlanState};
use forge_test::provider::step;

use forge_provider_api::testing::TestPromptStep;

use forge_harness::protocol::question::{
    Answer, AnswerBatch, ContinueQuestion, DecisionAction, PlanQuestionSource, PlanQuestionTarget,
    QuestionAnswer, QuestionDecision, QuestionRecord, QuestionResolution, QuestionSnapshot,
};
use forge_harness::session::Exchange;
use forge_harness::session::tasks::TaskStatus;
use serde::Serialize;

#[derive(Serialize)]
struct Blocked {
    reason: &'static str,
}

fn ask(wait: bool) -> TestPromptStep {
    step::ask(
        step::question(
            "Points",
            "How are points computed?",
            &[("Per unit of subtotal", "One point per currency unit.")],
        ),
        wait,
    )
}

async fn pending(client: &mut Client, session: &str) -> Result<QuestionRecord> {
    loop {
        let state = client.state(session).await?;
        if let Some(question) = state
            .questions
            .questions
            .into_iter()
            .find(QuestionRecord::pending)
        {
            return Ok(question);
        }
        tokio::task::yield_now().await;
    }
}

async fn start_goal(client: &mut Client, session: &str) -> Result<()> {
    client
        .rpc(
            Some(session),
            SessionCommand::goal("goal", "Review the point system"),
        )
        .await?;
    Ok(())
}

async fn send_answer(
    test: &mut SessionFixture,
    question: &QuestionRecord,
) -> Result<QuestionSnapshot> {
    test.client.rpc(Some(&test.session), answer(question)).await
}

fn answer(question: &QuestionRecord) -> AnswerBatch {
    AnswerBatch {
        operation_id: "answer-points".into(),
        answers: vec![QuestionDecision {
            question_id: question.id.clone(),
            revision: question.content.revision,
            action: DecisionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "One per unit".into(),
                },
            },
            attachments: vec![],
        }],
    }
}

#[tokio::test]
async fn clarification_does_not_answer_and_revision_rejects_stale_choices_atomically() -> Result<()>
{
    let mut test = SessionFixture::builder().open().await?;
    test.provider().turn([ask(false)]).await?;
    test.chat("Discuss the point system").await?;
    let original = pending(&mut test.client, &test.session).await?;
    test.provider()
        .turn([
            step::reply(&original, "clarify", "Only new purchases change."),
            step::revise(
                &original,
                step::question(
                    "Points",
                    "How should new purchases count?",
                    &[("Per item", "One point per item.")],
                ),
            ),
            step::barrier("revised"),
        ])
        .await?;
    let session_id = Some(test.session.as_str());
    test.client
        .rpc(
            session_id,
            Answer::clarify("clarify", &original, "Does this change existing purchases?"),
        )
        .await?;
    test.client.wait(&test.session, "revised").await?;
    let before = test.client.state(&test.session).await?;
    let revised = &before.questions.questions[0];
    assert_eq!(revised.content.revision, 2);
    assert_eq!(revised.content.options[0].label, "Per item");
    assert!(revised.pending());
    assert_eq!(revised.discussion[1].reply_to.as_deref(), Some("clarify"));
    let selected = QuestionAnswer::Selected {
        option_id: original.content.options[0].id.clone(),
        feedback: None,
    };
    let stale = test
        .client
        .rpc_response(session_id, Answer::resolve("stale", &original, selected))
        .await?;
    assert!(stale.error().is_some(), "{stale:?}");
    let after = test.client.state(&test.session).await?;
    assert_eq!(after.questions.revision, before.questions.revision);
    assert!(after.questions.questions[0].pending());
    assert_eq!(after.input.revision, before.input.revision);
    assert_eq!(after.input.messages.len(), before.input.messages.len());
    test.client.release(&test.session, "revised").await?;
    test.shutdown().await
}

#[tokio::test]
async fn targeted_question_clarification_keeps_available_attachments() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join("rates & tiers.txt"), "Points by tier")?;
    let mut test = SessionFixture::builder().state(root.into()).open().await?;
    test.provider().turn([ask(false)]).await?;
    test.chat("Discuss the point system").await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.provider()
        .turn([step::reply(&question, "clarify-tiers", "The rate is fixed.")])
        .await?;

    let mut input = ApplyInput::submit_draft(
        "clarify-tiers",
        "clarify-tiers",
        InputIntent::Auto,
        PromptDraft {
            text: "Does the rate change by tier?".into(),
            attachments: vec!["rates & tiers.txt".into(), "missing.txt".into()],
        },
        None,
    )?;
    input.target = Some(InputSubmissionTarget::Question {
        question_id: question.id,
        revision: question.content.revision.try_into()?,
    });
    test.client.rpc(Some(&test.session), input).await?;
    let state = test.client.state(&test.session).await?;
    let clarification = state.questions.questions[0]
        .discussion
        .iter()
        .find(|message| message.id == "clarify-tiers")
        .context("missing clarification")?;
    let text = &clarification.text;
    assert!(text.starts_with("Does the rate change by tier?"), "{text}");
    assert_eq!(text.matches("rates &amp; tiers.txt").count(), 1, "{text}");
    assert!(!text.contains("missing.txt"), "{text}");
    test.shutdown().await
}

#[tokio::test]
async fn required_goal_answer_reaches_the_turn_once_and_replay_keeps_its_receipt() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.provider().turn([ask(true)]).await?;
    start_goal(&mut test.client, &test.session).await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.provider()
        .turn([
            step::barrier("answer-successor"),
            step::tool(
                "goal_blocked",
                Blocked {
                    reason: "Confirm scope",
                },
            ),
        ])
        .await?;
    let reply = send_answer(&mut test, &question).await?;
    assert!(matches!(
        reply.questions[0].resolution,
        QuestionResolution::Answered { .. }
    ));
    assert!(!reply.required_pending());
    // A waiting tool receives its answer directly and does not stop the exchange.
    assert!(!reply.required_in_exchange(&question.exchange_id));
    assert!(reply.prompt_questions().questions.is_empty());
    let repeated = send_answer(&mut test, &question).await?;
    assert_eq!(repeated.revision, reply.revision);
    assert_eq!(repeated.questions[0].id, reply.questions[0].id);
    test.client.wait(&test.session, "answer-successor").await?;
    let state = test.client.state(&test.session).await?;
    assert!(state.input.messages.is_empty());
    test.client
        .release(&test.session, "answer-successor")
        .await?;
    loop {
        let state = test.client.state(&test.session).await?;
        if state.task_status() == Some(TaskStatus::Blocked) {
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
        .rpc(
            Some(session),
            SessionCommand::plan("plan", "Add a loyalty points field"),
        )
        .await?;
    Ok(())
}

#[tokio::test]
async fn waiting_question_shows_the_answer_before_the_provider_finishes() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join("answer & source.txt"), "Points policy")?;
    let mut test = SessionFixture::builder().state(root.into()).open().await?;
    let transcript = super::super::transcript::Transcript::open(&test, Default::default()).await?;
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
    decision.answers[0]
        .attachments
        .push("answer & source.txt".into());
    let mut stale = decision.clone();
    stale.answers[0].revision = 2;
    let error = test.client.rpc_response(Some(&test.session), stale).await;
    assert!(error.is_err() || error?.error().is_some());
    let answered = test.client.rpc(Some(&test.session), decision).await?;
    let QuestionResolution::Answered {
        answer: QuestionAnswer::Other { text },
        ..
    } = &answered.questions[0].resolution
    else {
        forge_harness::bail!("missing freeform answer");
    };
    assert_eq!(text.matches("answer &amp; source.txt").count(), 1, "{text}");
    test.client.wait(&test.session, "after-answer").await?;
    transcript
        .expand(&transcript.snapshot().await?, 1, |node| {
            node.kind == forge_buffer::node::NodeKind::Exchange
        })
        .await?;
    let snapshot = transcript
        .snapshot()
        .await?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(snapshot.contains("Answered 1 question"), "{snapshot}");
    assert!(!snapshot.contains("Awaiting answer"));
    test.client.release(&test.session, "after-answer").await?;
    test.shutdown().await
}

async fn plan_awaiting_answer() -> Result<(SessionFixture, QuestionRecord, String)> {
    let mut test = SessionFixture::builder().open().await?;
    test.provider()
        .turn([ask(false), step::response("I will plan once you answer.")])
        .await?;
    plan(&mut test.client, &test.session).await?;
    let question = pending(&mut test.client, &test.session).await?;
    while !matches!(
        test.client.state(&test.session).await?.status,
        SessionStatus::AwaitingInput { .. }
    ) {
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
    let session_id = Some(test.session.as_str());
    test.client
        .rpc(session_id, SessionCommand::clear("clear-plan"))
        .await?;
    let state = test.client.state(&test.session).await?;
    assert!(state.session.active_task.is_none());
    let preview = test
        .client
        .rpc(
            session_id,
            forge_harness::protocol::session::SessionPreviewRequest::new(&test.session, 24),
        )
        .await?;
    assert!(
        !preview
            .transcript
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Question lost"))
    );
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
    let mut test = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let state = test.client.state(&test.session).await?;
    assert_eq!(state.task_status(), Some(TaskStatus::Paused));
    let timeline = test.store.list_session_event(&test.session)?;
    assert!(
        timeline.iter().any(|event| matches!(&event.detail,
            forge_harness::session::timeline::SessionEventKind::TaskAdvancement{message}
                if message.contains("Question lost: Points") && message.contains("/task resume")
        )),
        "{timeline:?}"
    );
    let typed = "One point per unit of subtotal.";
    let response = test.chat(typed).await?;
    assert_eq!(response.prompt, typed);
    assert_eq!(response.state(), ExchangeState::Complete);
    test.client
        .rpc(Some(&test.session), SessionCommand::resume("resume-plan"))
        .await?;
    while test.store.load_plan(&draft)?.context("lost plan")?.state != PlanState::AwaitingReview {
        tokio::task::yield_now().await;
    }
    test.shutdown().await
}

#[tokio::test]
async fn continuing_an_unanswered_saved_question_keeps_the_exchange_waiting() -> Result<()> {
    let mut question = PlanElicitation::new(PlanQuestionSet {
        id: "nursery-layout".into(),
        questions: vec![PlanQuestion {
            id: "bed".into(),
            header: "Planting bed".into(),
            question: "Which bed should we use for seedlings?".into(),
            options: Vec::new(),
            allow_freeform: true,
        }],
    });
    question.revision = 2;
    let (mut test, exchange) = reopen_with_saved_question(&question).await?;
    let session = Some(test.session.as_str());
    let target = PlanQuestionTarget {
        source: PlanQuestionSource::Interaction,
        id: exchange.id.clone(),
        set_id: question.question_set.id.clone(),
        revision: question.revision,
    };
    let receipt = test
        .client
        .rpc(
            session,
            ContinueQuestion {
                operation_id: Some("continue-layout".into()),
                target: Some(target.clone()),
                ..Default::default()
            },
        )
        .await?;
    assert!(
        matches!(receipt.state, TaskCommandStatus::Completed),
        "{receipt:?}"
    );

    let stale = test
        .client
        .rpc_response(
            session,
            ContinueQuestion {
                operation_id: Some("continue-stale-layout".into()),
                target: Some(PlanQuestionTarget {
                    revision: 1,
                    ..target
                }),
                ..Default::default()
            },
        )
        .await
        .expect_err("continuation accepted an older question revision");
    assert!(
        stale.display_message().contains("selected question set changed"),
        "{stale:#}"
    );

    let saved = test.store.list_exchange(&test.session)?;
    let [saved] = saved.as_slice() else {
        forge_harness::bail!("expected one saved exchange, found {}", saved.len());
    };
    assert_eq!(saved.id, exchange.id);
    assert_eq!(saved.turn.len(), exchange.turn.len());
    assert_eq!(saved.elicitation(), Some(&question));
    test.shutdown().await
}

async fn reopen_with_saved_question(
    question: &PlanElicitation,
) -> Result<(SessionFixture, Exchange)> {
    let mut test = SessionFixture::builder().open().await?;
    test.provider().respond("Choose a planting bed.").await?;
    let exchange = test.chat("Plan a seedling nursery").await?;
    let state = test.state.clone();
    let session = test.session.clone();
    test.shutdown().await?;
    {
        #[expect(
            clippy::disallowed_methods,
            reason = "seed a saved question while the disposable service is closed"
        )]
        let mut database =
            forge_history::database::HistoryConnection::open(&state.path().join("data"))?;
        let transaction = database.transaction()?;
        forge_history::question::interaction::save(
            &transaction,
            &session,
            &exchange.id,
            question,
            exchange.created_at_ms,
        )?;
        transaction.commit()?;
    }
    let test = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    Ok((test, exchange))
}

#[tokio::test]
async fn a_stopped_goals_answer_skips_chat_and_follows_the_resumed_goal_once() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.provider()
        .turn([ask(false), step::barrier("working")])
        .await?;
    let session_id = Some(test.session.as_str());
    start_goal(&mut test.client, &test.session).await?;
    test.client.wait(&test.session, "working").await?;
    let question = pending(&mut test.client, &test.session).await?;
    test.client.cancel_turn(&test.session).await?;
    let reply = test.client.rpc(session_id, answer(&question)).await?;
    assert!(matches!(
        reply.questions[0].resolution,
        QuestionResolution::Answered { .. }
    ));
    assert_eq!(
        test.client.state(&test.session).await?.task_status(),
        Some(TaskStatus::Paused)
    );
    let chat = test.client.hold(&test.session).await?;
    test.client
        .submit(&test.session, "chat", "Inspect startup")
        .await?;
    let prompt = test.client.wait(&test.session, &chat).await?;
    let text = prompt;
    assert!(
        text.contains("Inspect startup") && !text.contains("One per unit"),
        "{text}"
    );
    test.client.release(&test.session, &chat).await?;
    while matches!(
        test.client.state(&test.session).await?.status,
        SessionStatus::Working { .. }
    ) {
        tokio::task::yield_now().await;
    }
    let next = test.client.hold(&test.session).await?;
    test.client
        .rpc(session_id, SessionCommand::resume("resume"))
        .await?;
    let prompt = test.client.wait(&test.session, &next).await?;
    let text = prompt;
    assert_eq!(text.matches("One per unit").count(), 1, "{text}");
    test.client
        .provider(&test.session)
        .cancel_hold(&next)
        .await?;
    test.shutdown().await
}
