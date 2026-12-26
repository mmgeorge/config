use super::*;
use crate::plan::PlanQuestionResponse;
use crate::plan_answer::{AnswerPlanQuestion, PlanQuestionTarget};
use forge_protocol::outbound::MessageReceiver;

const ANSWER_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(3600);

/// Create a plan whose review waits for an execution approval mode.
async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionHandle>, AnswerPlanQuestion)> {
    use crate::session::ApprovalMode;
    let (root, handle) = super::question_event_test::question_session().await?;
    let session = handle.services.view.session_id();
    let review = crate::plan::PlanReview::new(
        "sample-digest".into(),
        &[ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow],
    )?;
    let elicitation = &review.elicitation;
    let request = AnswerPlanQuestion {
        operation_id: "plan-answer".into(),
        target: PlanQuestionTarget {
            id: "sample-plan".into(),
            set_id: elicitation.question_set.id.clone(),
        },
        question_id: elicitation.question_set.questions[0].id.clone(),
        response: approval("ask"),
        answer_order: Some(("view".into(), 1)),
        attachments: Vec::new(),
    };
    let plan = crate::plan::PlanRecord {
        id: "sample-plan".into(),
        session_id: session.into(),
        request: "Clarify the scope".into(),
        title: String::new(),
        state: crate::plan::PlanState::AwaitingReview,
        working_path: String::new(),
        model_revision: 1,
        user_revision: 0,
        document_version: 0,
        submitted_version: None,
        accepted_revision: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: Some("sample-digest".into()),
        accepted_digest: None,
        review: Some(review),
        generation: Default::default(),
        created_at_ms: 1,
        updated_at_ms: 1,
    };
    let mut store = HistoryStore::open(&handle.services.view.data_root)?;
    handle
        .services
        .tasks
        .start_test_task(&mut store, crate::task::Task::plan(plan, 1)?, 1)?;
    Ok((root, handle, request))
}

fn approval(option: &str) -> PlanQuestionResponse {
    PlanQuestionResponse::Selected {
        option: option.into(),
        feedback: None,
    }
}

fn question_output(handle: &SessionHandle) -> Result<(MessageSender, MessageReceiver)> {
    let (sink, output) = forge_protocol::outbound::channel();
    handle.attach_editor(&sink)?;
    Ok((sink, output))
}

use crate::session::ActiveElicitation;

async fn read_answers(
    handle: &SessionHandle,
    mut output: MessageReceiver,
) -> Result<Vec<ActiveElicitation>> {
    let boundary = "plan-answer event marker";
    handle.services.editor.send(provider_error(
        handle.services.view.session_id(),
        boundary,
        None,
    ))?;
    let mut updates = Vec::new();
    loop {
        let frame = tokio::time::timeout(ANSWER_TIMEOUT, output.recv())
            .await
            .context("the plan answer event marker did not reach the wire")??
            .context("the session closed its plan answer output")?;
        let event: forge_protocol::message::SessionEvent = frame.decode()?;
        if super::tests::output::diagnostic(&event).is_some_and(|error| error.text == boundary) {
            return Ok(updates);
        }
        if event.event == "question_updated" {
            updates.push(event.decode_payload::<ActiveElicitation>()?);
        }
    }
}

/// The next mutation may enter as soon as the session has the decision, before it records a receipt.
#[tokio::test]
async fn plan_decision_releases_ordering_before_receipt_commit() -> Result<()> {
    use crate::plan_answer::PlanQuestionAnswerRequest;
    use crate::session::ordering;
    use std::{future::poll_fn, task::Poll};

    for skip in [false, true] {
        let (_root, handle, mut request) = fixture().await?;
        if skip {
            request.response = PlanQuestionResponse::Skipped;
        }
        let events = handle.sender.question_events();
        let mut order = ordering::SessionOrder::default();
        let (ticket, next) = (order.ticket("session"), order.ticket("session"));
        let answer = PlanQuestionAnswerRequest::try_from(request.clone())?;
        let decision = ticket.run(events.answer_plan(answer));
        tokio::pin!(decision);
        assert!(poll_fn(|cx| Poll::Ready(decision.as_mut().poll(cx).is_pending())).await);
        let mut following = std::pin::pin!(next.run(async {}));
        assert!(
            poll_fn(|cx| Poll::Ready(following.as_mut().poll(cx).is_ready())).await,
            "decision must release its turn on enqueue"
        );
        let committed = decision.await?;
        let replay = events
            .answer_plan(PlanQuestionAnswerRequest::try_from(request)?)
            .await?;
        assert_eq!(committed.active_elicitation, replay.active_elicitation);
    }
    Ok(())
}

/// Rejecting the stored receipt must roll back the answer and task update.
#[tokio::test(start_paused = true)]
async fn plan_answer_receipt_failure_rolls_back_decision_and_task() -> Result<()> {
    let (_root, handle, request) = fixture().await?;
    let (_sink, output) = question_output(&handle)?;
    let session = handle.services.view.session_id();

    let database = crate::history::test::raw_connection(&handle.services.view.data_root)?;
    let (reject, receipts) = {
        (
            "CREATE TRIGGER fail_plan_answer_receipt BEFORE INSERT ON command_receipt
             WHEN NEW.command_id='plan-question-answer:plan-answer'
             BEGIN SELECT RAISE(ABORT,'answer receipt rejected'); END;",
            "SELECT COUNT(*) FROM command_receipt WHERE session_id=?1 AND command_id='plan-question-answer:plan-answer'",
        )
    };
    database.execute_batch(reject)?;
    let events = handle.sender.question_events();
    let error = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
            request.clone(),
        )?),
    )
    .await
    .context("the session did not report the injected plan answer failure")?
    .err()
    .context("answer committed despite rejecting its final retained fact")?;
    database.execute_batch("DROP TRIGGER fail_plan_answer_receipt")?;
    assert_eq!(error.code(), "question_answer_state_unavailable");
    let error = crate::error::HarnessError::from(error);
    assert!(
        format!("{error:#}").contains("answer receipt rejected"),
        "{error:#}"
    );
    let plan = HistoryStore::read_only(&handle.services.view.data_root)?
        .load_plan("sample-plan")?
        .unwrap();
    assert!(plan.review.unwrap().elicitation.answer.is_empty());
    let current = handle.services.tasks.current()?.unwrap();
    let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow else {
        crate::error::bail!("planning task was displaced")
    };
    assert!(
        plan.artifact
            .review
            .as_ref()
            .unwrap()
            .elicitation
            .answer
            .is_empty()
    );
    let receipt_count: i64 = database.query_row(receipts, [session], |row| row.get(0))?;
    assert_eq!(receipt_count, 0);
    let first = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
            request.clone(),
        )?),
    )
    .await
    .context("the session did not commit the first plan answer")??;
    let first_update = first.active_elicitation.clone();
    let mut newer = request.clone();
    newer.operation_id = "newer-plan-answer".into();
    newer.answer_order = Some(("view".into(), 2));
    newer.response = approval("allow");
    let second_update = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
            newer.clone(),
        )?),
    )
    .await
    .context("the session did not commit the newer plan answer")??
    .active_elicitation
    .clone();
    let replay = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
            request.clone(),
        )?),
    )
    .await
    .context("the session did not replay the original plan answer")??;
    assert_eq!(replay.active_elicitation, first_update);
    let mut delayed = request.clone();
    delayed.operation_id = "delayed-plan-answer".into();
    let delayed_update = events
        .answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
            delayed,
        )?)
        .await?
        .active_elicitation;
    assert_eq!(
        delayed_update, second_update,
        "an older answer replaced a newer one"
    );

    let plan = HistoryStore::read_only(&handle.services.view.data_root)?
        .load_plan("sample-plan")?
        .unwrap();
    let answers = plan.review.unwrap().elicitation;
    assert_eq!(answers.answer_revision, 2);
    assert_eq!(answers.answer[0].response, newer.response);
    let mut conflict = request;
    conflict.response = approval("deny");
    assert!(matches!(
        events
            .answer_plan(crate::plan_answer::PlanQuestionAnswerRequest::try_from(
                conflict
            )?)
            .await,
        Err(crate::session::QuestionEventError::PlanAnswer(
            crate::plan_answer::PlanQuestionAnswerError::IdentityConflict
        ))
    ));
    assert_eq!(
        read_answers(&handle, output).await?,
        [first_update, second_update.clone(), second_update]
    );
    tokio::time::timeout(ANSWER_TIMEOUT, handle.finish_session_task())
        .await
        .context("the session did not finish shutdown")??;
    Ok(())
}
