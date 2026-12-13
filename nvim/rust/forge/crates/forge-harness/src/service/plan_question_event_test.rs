use super::*;
use crate::plan::{
    PlanQuestionResponse,
    question_answer::{AnswerPlanQuestion, PlanQuestionOwner, PlanQuestionTarget},
};
use forge_protocol::outbound::MessageReceiver;

const OWNER_TEST_BOUND: std::time::Duration = std::time::Duration::from_secs(3600);

/// Install normalized plan questions without depending on a provider's question protocol.
async fn fixture() -> Result<(
    tempfile::TempDir,
    Arc<SessionController>,
    AnswerPlanQuestion,
)> {
    let (root, controller) = super::question_event_test::controller_fixture().await?;
    let session = controller.observer.session_id();
    let questions =
        crate::plan::PlanQuestionSet::freeform("Which scope should be implemented?".into())
            .normalize()?;
    let elicitation = crate::plan::PlanElicitation::new(questions);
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
    let plan = crate::plan::PlanRecord {
        id: "owner-plan".into(),
        session_id: session.into(),
        request: "Clarify the scope".into(),
        title: String::new(),
        state: crate::plan::PlanState::AwaitingInput,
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
        crate::task::TaskChange::Install(Box::new(crate::task::Task::plan(plan, 1)?)),
        1,
    )?;
    Ok((root, controller, request))
}

async fn question_output(
    controller: &SessionController,
) -> Result<(MessageSender, MessageReceiver)> {
    let (sink, output) = forge_protocol::outbound::channel();
    tokio::time::timeout(
        OWNER_TEST_BOUND,
        controller.exchange_owner.input_ready(sink.clone()),
    )
    .await
    .context("the plan question owner did not attach outbound delivery")??;
    Ok((sink, output))
}

async fn published_answers(
    controller: &SessionController,
    sink: &MessageSender,
    mut output: MessageReceiver,
) -> Result<Vec<Value>> {
    let boundary = "plan-answer publication boundary";
    controller.publications.publish(
        forge_protocol::message::SessionEvent {
            session_id: controller.observer.session_id().into(),
            event: "provider_event".into(),
            payload: ProviderNotice::error(boundary.into(), None),
        },
        Some(sink),
    )?;
    let mut updates = Vec::new();
    loop {
        let frame = tokio::time::timeout(OWNER_TEST_BOUND, output.recv())
            .await
            .context("the plan answer publication boundary did not reach the wire")??
            .context("the owner closed its plan answer output")?;
        let event: forge_protocol::message::SessionEvent = serde_json::from_slice(frame.bytes())?;
        if event.event == "provider_event" && event.payload["text"] == boundary {
            return Ok(updates);
        }
        if event.event == "question_updated" {
            let mut payload = event.payload;
            let fields = payload
                .as_object_mut()
                .context("the plan answer notification has no fields")?;
            fields.remove("_publication");
            fields.remove("_live_publication");
            updates.push(payload);
        }
    }
}

/// Failure at the retained publication or receipt boundary rolls back the answer and task update.
#[tokio::test(start_paused = true)]
async fn plan_answer_publication_failure_rolls_back_decision_and_receipt() -> Result<()> {
    let (_root, controller, request) = fixture().await?;
    let (sink, output) = question_output(&controller).await?;
    let session = controller.observer.session_id();

    let database = crate::storage::test::raw_connection(&controller.data_root)?;
    let (reject, receipts) = {
        (
            "CREATE TRIGGER fail_plan_answer_publication BEFORE INSERT ON command_receipt
             WHEN NEW.command_id='plan-question-answer:plan-answer'
             BEGIN SELECT RAISE(ABORT,'answer receipt rejected'); END;",
            "SELECT COUNT(*) FROM command_receipt WHERE session_id=?1 AND command_id='plan-question-answer:plan-answer'",
        )
    };
    database.execute_batch(reject)?;
    let events = controller.exchange_owner.question_events();
    let error = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(crate::plan::PlanQuestionAnswerRequest::parse(
            serde_json::to_value(&request)?,
        )?),
    )
    .await
    .context("the owner did not report the injected plan answer failure")?
    .err()
    .context("answer committed despite rejecting its final retained fact")?;
    database.execute_batch("DROP TRIGGER fail_plan_answer_publication")?;
    assert_eq!(error.code(), "question_answer_state_unavailable");
    let error = anyhow::Error::new(error);
    assert!(
        format!("{error:#}").contains("answer receipt rejected"),
        "{error:#}"
    );
    let plan = SqliteStore::read_only(&controller.data_root)?
        .load_plan("owner-plan")?
        .unwrap();
    assert!(plan.elicitation.unwrap().answer.is_empty());
    let current = controller.task_controller.current()?.unwrap();
    let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow else {
        anyhow::bail!("planning task was displaced")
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
        events.answer_plan(crate::plan::PlanQuestionAnswerRequest::parse(
            serde_json::to_value(&request)?,
        )?),
    )
    .await
    .context("the owner did not commit the first plan answer")??;
    let first_update = first.notification_payload()?;
    let first = serde_json::to_value(first)?;
    let mut newer = request.clone();
    newer.operation_id = "newer-plan-answer".into();
    newer.answer_order = Some(("view".into(), 2));
    newer.response = PlanQuestionResponse::Other {
        text: "Extend the public API".into(),
    };
    let second_update = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(crate::plan::PlanQuestionAnswerRequest::parse(
            serde_json::to_value(&newer)?,
        )?),
    )
    .await
    .context("the owner did not commit the newer plan answer")??
    .notification_payload()?;
    let replay = tokio::time::timeout(
        OWNER_TEST_BOUND,
        events.answer_plan(crate::plan::PlanQuestionAnswerRequest::parse(
            serde_json::to_value(&request)?,
        )?),
    )
    .await
    .context("the owner did not replay the original plan answer")??;
    assert_eq!(serde_json::to_value(replay)?, first);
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
            .answer_plan(crate::plan::PlanQuestionAnswerRequest::parse(
                serde_json::to_value(conflict)?
            )?)
            .await,
        Err(crate::exchange::QuestionEventError::PlanAnswer(
            crate::plan::PlanQuestionAnswerError::IdentityConflict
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
