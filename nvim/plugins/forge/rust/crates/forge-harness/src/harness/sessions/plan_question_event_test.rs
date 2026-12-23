use super::*;
use crate::session::planning::{
    PlanQuestionResponse,
    question_answer::{AnswerPlanQuestion, PlanQuestionOwner, PlanQuestionTarget},
};
use forge_protocol::outbound::MessageReceiver;

const OWNER_TEST_BOUND: std::time::Duration = std::time::Duration::from_secs(3600);

/// Install normalized plan questions without depending on a provider's question protocol.
async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionControl>, AnswerPlanQuestion)> {
    let (root, controller) = super::question_event_test::controller_fixture().await?;
    let session = controller.observer.session_id();
    let questions = crate::session::planning::PlanQuestionSet::freeform(
        "Which scope should be implemented?".into(),
    )
    .normalize()?;
    let elicitation = crate::session::planning::PlanElicitation::new(questions);
    let request = AnswerPlanQuestion {
        operation_id: "plan-answer".into(),
        target: PlanQuestionTarget {
            owner: PlanQuestionOwner::Plan,
            id: "owner-plan".into(),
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
        id: "owner-plan".into(),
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
    let mut store = SqliteStore::open(&controller.data_root)?;
    let current = controller.task_controller.current()?;
    controller.task_controller.change(
        &mut store,
        current.as_ref().map(|task| &task.revision),
        crate::session::tasks::TaskChange::Install(Box::new(crate::session::tasks::Task::plan(
            plan, 1,
        )?)),
        1,
    )?;
    Ok((root, controller, request))
}

async fn question_output(controller: &SessionControl) -> Result<(MessageSender, MessageReceiver)> {
    let (sink, output) = forge_protocol::outbound::channel();
    tokio::time::timeout(
        OWNER_TEST_BOUND,
        controller.executor.schedule_next_message(sink.clone()),
    )
    .await
    .context("the plan question owner did not attach outbound delivery")??;
    Ok((sink, output))
}

use crate::session::state::ActiveElicitation;

async fn published_answers(
    controller: &SessionControl,
    sink: &MessageSender,
    mut output: MessageReceiver,
) -> Result<Vec<ActiveElicitation>> {
    let boundary = "plan-answer publication boundary";
    controller.publications.publish(
        ProviderNotice::error(boundary.into(), None).event(controller.observer.session_id().into()),
        Some(sink),
    )?;
    let mut updates = Vec::new();
    loop {
        let frame = tokio::time::timeout(OWNER_TEST_BOUND, output.recv())
            .await
            .context("the plan answer publication boundary did not reach the wire")??
            .context("the owner closed its plan answer output")?;
        let event: forge_protocol::message::SessionEvent = frame.decode()?;
        if super::tests::output::diagnostic(&event).is_some_and(|error| error.text == boundary) {
            return Ok(updates);
        }
        if event.event == "question_updated" {
            updates.push(event.decode_payload::<ActiveElicitation>()?);
        }
    }
}

/// The next mutation may enter as soon as the owner has the decision, before it records a receipt.
#[tokio::test]
async fn plan_decision_releases_ordering_before_receipt_commit() -> Result<()> {
    use crate::session::{ordering, planning::PlanQuestionAnswerRequest};
    use std::{future::poll_fn, task::Poll};

    for skip in [false, true] {
        let (_root, controller, mut request) = fixture().await?;
        if skip {
            request.response = PlanQuestionResponse::Skipped;
        }
        let events = controller.executor.question_events();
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
    let (_root, controller, request) = fixture().await?;
    let (sink, output) = question_output(&controller).await?;
    let session = controller.observer.session_id();

    let database = crate::history::test::raw_connection(&controller.data_root)?;
    let (reject, receipts) = {
        (
            "CREATE TRIGGER fail_plan_answer_publication BEFORE INSERT ON command_receipt
             WHEN NEW.command_id='plan-question-answer:plan-answer'
             BEGIN SELECT RAISE(ABORT,'answer receipt rejected'); END;",
            "SELECT COUNT(*) FROM command_receipt WHERE session_id=?1 AND command_id='plan-question-answer:plan-answer'",
        )
    };
    database.execute_batch(reject)?;
    let events = controller.executor.question_events();
    let error = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the owner did not report the injected plan answer failure")?
    .err()
    .context("answer committed despite rejecting its final retained fact")?;
    database.execute_batch("DROP TRIGGER fail_plan_answer_publication")?;
    assert_eq!(error.code(), "question_answer_state_unavailable");
    let error = crate::error::HarnessError::from(error);
    assert!(
        format!("{error:#}").contains("answer receipt rejected"),
        "{error:#}"
    );
    let plan = SqliteStore::read_only(&controller.data_root)?
        .load_plan("owner-plan")?
        .unwrap();
    assert!(plan.elicitation.unwrap().answer.is_empty());
    let current = controller.task_controller.current()?.unwrap();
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
        OWNER_TEST_BOUND,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the owner did not commit the first plan answer")??;
    let first_update = first.active_elicitation().clone();
    let mut newer = request.clone();
    newer.operation_id = "newer-plan-answer".into();
    newer.answer_order = Some(("view".into(), 2));
    newer.response = PlanQuestionResponse::Other {
        text: "Extend the public API".into(),
    };
    let second_update = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(newer.clone())?,
        ),
    )
    .await
    .context("the owner did not commit the newer plan answer")??
    .active_elicitation()
    .clone();
    let replay = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(
            crate::session::planning::PlanQuestionAnswerRequest::try_from(request.clone())?,
        ),
    )
    .await
    .context("the owner did not replay the original plan answer")??;
    assert_eq!(replay.active_elicitation(), &first_update);
    let plan = SqliteStore::read_only(&controller.data_root)?
        .load_plan("owner-plan")?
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
        published_answers(&controller, &sink, output).await?,
        [first_update, second_update]
    );
    tokio::time::timeout(OWNER_TEST_BOUND, controller.finish_exchange_owner())
        .await
        .context("the plan question owner did not finish shutdown")??;
    Ok(())
}
