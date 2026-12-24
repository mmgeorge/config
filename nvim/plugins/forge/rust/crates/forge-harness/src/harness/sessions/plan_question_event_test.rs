use super::*;
use crate::session::planning::{
    PlanQuestionResponse,
    question_answer::{AnswerPlanQuestion, PlanQuestionSource, PlanQuestionTarget},
};
use forge_protocol::outbound::MessageReceiver;

const ANSWER_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(3600);

/// Create plan questions without depending on a provider's question protocol.
async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionHandle>, AnswerPlanQuestion)> {
    let (root, handle) = super::question_event_test::question_session().await?;
    let session = handle.services.observer.session_id();
    let questions = crate::session::planning::PlanQuestionSet::freeform(
        "Which scope should be implemented?".into(),
    )
    .normalize()?;
    let elicitation = crate::session::planning::PlanElicitation::new(questions);
    let request = AnswerPlanQuestion {
        operation_id: "plan-answer".into(),
        target: PlanQuestionTarget {
            source: PlanQuestionSource::Plan,
            id: "sample-plan".into(),
            set_id: elicitation.question_set.id.clone(),
            revision: elicitation.revision,
        },
        question_id: elicitation.question_set.questions[0].id.clone(),
        response: PlanQuestionResponse::Other {
            text: "Keep the current public API".into(),
        },
        answer_order: Some(("view".into(), 1)),
        attachments: Vec::new(),
    };
    let plan = crate::session::planning::PlanRecord {
        id: "sample-plan".into(),
        session_id: session.into(),
        request: "Clarify the scope".into(),
        title: String::new(),
        state: crate::session::planning::PlanState::AwaitingInput,
        working_path: String::new(),
        model_revision: 1,
        user_revision: 0,
        document_version: 0,
        submitted_version: None,
        accepted_revision: None,
        manual_changes: Vec::new(),
        unplaced_review_comments: Vec::new(),
        review_digest: None,
        accepted_digest: None,
        elicitation: Some(elicitation),
        review: None,
        question_ledger: Default::default(),
        generation: Default::default(),
        validation_warning: Vec::new(),
        created_at_ms: 1,
        updated_at_ms: 1,
    };
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    handle.services.tasks.start_test_task(&mut store, crate::session::tasks::Task::plan(plan, 1)?, 1)?;
    Ok((root, handle, request))
}

async fn question_output(handle: &SessionHandle) -> Result<(MessageSender, MessageReceiver)> {
    let (sink, output) = forge_protocol::outbound::channel();
    tokio::time::timeout(
        ANSWER_TIMEOUT,
        handle.sender.schedule_next_message(sink.clone()),
    )
    .await
    .context("the session did not attach its output stream")??;
    Ok((sink, output))
}

use crate::session::ActiveElicitation;

async fn published_answers(
    handle: &SessionHandle,
    mut output: MessageReceiver,
) -> Result<Vec<ActiveElicitation>> {
    let boundary = "plan-answer publication boundary";
    handle.services.publications.publish(
        ProviderNotice::error(boundary.into(), None).event(handle.services.observer.session_id().into()),
    )?;
    let mut updates = Vec::new();
    loop {
        let frame = tokio::time::timeout(ANSWER_TIMEOUT, output.recv())
            .await
            .context("the plan answer publication boundary did not reach the wire")??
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
    use crate::session::{ordering, planning::PlanQuestionAnswerRequest};
    use std::{future::poll_fn, task::Poll};

    for skip in [false, true] {
        let (_root, handle, mut request) = fixture().await?;
        if skip {
            request.response = PlanQuestionResponse::Skipped;
        }
        let events = handle.sender.question_events();
        let (signal, mut admitted) = tokio::sync::oneshot::channel();
        let answer = PlanQuestionAnswerRequest::try_from(request.clone())?;
        let decision = ordering::observe(Some(signal), events.answer_plan(answer));
        tokio::pin!(decision);
        assert!(poll_fn(|cx| Poll::Ready(decision.as_mut().poll(cx).is_pending())).await);
        admitted
            .try_recv()
            .context("decision must release its turn on enqueue")?;
        let committed = decision.await?;
        let replay = events
            .answer_plan(PlanQuestionAnswerRequest::try_from(request)?)
            .await?;
        assert_eq!(committed.active_elicitation(), replay.active_elicitation());
    }
    Ok(())
}

/// Failure at the retained publication or receipt boundary rolls back the answer and task update.
#[tokio::test(start_paused = true)]
async fn plan_answer_publication_failure_rolls_back_decision_and_receipt() -> Result<()> {
    let (_root, handle, request) = fixture().await?;
    let (_sink, output) = question_output(&handle).await?;
    let session = handle.services.observer.session_id();

    let database = crate::history::test::raw_connection(&handle.services.observer.data_root)?;
    let (reject, receipts) = {
        (
            "CREATE TRIGGER fail_plan_answer_publication BEFORE INSERT ON command_receipt
             WHEN NEW.command_id='plan-question-answer:plan-answer'
             BEGIN SELECT RAISE(ABORT,'answer receipt rejected'); END;",
            "SELECT COUNT(*) FROM command_receipt WHERE session_id=?1 AND command_id='plan-question-answer:plan-answer'",
        )
    };
    database.execute_batch(reject)?;
    let events = handle.sender.question_events();
    let error = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the session did not report the injected plan answer failure")?
    .err()
    .context("answer committed despite rejecting its final retained fact")?;
    database.execute_batch("DROP TRIGGER fail_plan_answer_publication")?;
    assert_eq!(error.code(), "question_answer_state_unavailable");
    let error = crate::error::HarnessError::from(error);
    assert!(
        format!("{error:#}").contains("answer receipt rejected"),
        "{error:#}"
    );
    let plan = HistoryStore::read_only(&handle.services.observer.data_root)?
        .load_plan("sample-plan")?
        .unwrap();
    assert!(plan.elicitation.unwrap().answer.is_empty());
    let current = handle.services.tasks.current()?.unwrap();
    let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &current.workflow else {
        crate::error::bail!("planning task was displaced")
    };
    assert!(
        plan.artifact
            .elicitation
            .as_ref()
            .unwrap()
            .answer
            .is_empty()
    );
    let receipt_count: i64 = database.query_row(receipts, [session], |row| row.get(0))?;
    assert_eq!(receipt_count, 0);
    let first = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the session did not commit the first plan answer")??;
    let first_update = first.active_elicitation().clone();
    let mut newer = request.clone();
    newer.operation_id = "newer-plan-answer".into();
    newer.answer_order = Some(("view".into(), 2));
    newer.response = PlanQuestionResponse::Other {
        text: "Extend the public API".into(),
    };
    let second_update = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(newer.clone())?,
        ),
    )
    .await
    .context("the session did not commit the newer plan answer")??
    .active_elicitation()
    .clone();
    let replay = tokio::time::timeout(
        ANSWER_TIMEOUT,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the session did not replay the original plan answer")??;
    assert_eq!(replay.active_elicitation(), &first_update);
    let plan = HistoryStore::read_only(&handle.services.observer.data_root)?
        .load_plan("sample-plan")?
        .unwrap();
    let answers = plan.elicitation.unwrap();
    assert_eq!(answers.answer_revision, 2);
    assert_eq!(answers.answer[0].response, newer.response);
    let mut conflict = request;
    conflict.response = PlanQuestionResponse::Other {
        text: "Different retry content".into(),
    };
    assert!(matches!(
        events
            .answer_plan(crate::session::planning::PlanQuestionAnswerRequest::try_from(conflict)?)
            .await,
        Err(crate::session::QuestionEventError::PlanAnswer(
            crate::session::planning::PlanQuestionAnswerError::IdentityConflict
        ))
    ));
    assert_eq!(
        published_answers(&handle, output).await?,
        [first_update, second_update]
    );
    tokio::time::timeout(ANSWER_TIMEOUT, handle.finish_session_task())
        .await
        .context("the session did not finish shutdown")??;
    Ok(())
}
