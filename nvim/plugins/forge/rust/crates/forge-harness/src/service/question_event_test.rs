use super::*;

/// Initialize the actual question owner without a native provider protocol.
pub(super) async fn controller_fixture() -> Result<(tempfile::TempDir, Arc<SessionController>)> {
    let root = tempfile::tempdir()?;
    let broker = HarnessBroker::initialize(
        forge_test::provider::catalog(),
        mock_session(root.path(), "question-owner-events"),
    )?;
    let controller = SessionController::new(broker).await?;
    Ok((root, controller))
}

/// Admit an unfinished root exchange to the live presentation used by question intake.
pub(super) async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionController>, String)> {
    let (root, controller) = controller_fixture().await?;
    let session = controller.observer.session_id();
    let exchange = crate::exchange::Exchange {
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_owner: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: forge_thread_identity::primary_agent_id(session),
        id: "1".into(),
        session_id: session.into(),
        ordinal: 1,
        prompt: "Clarify the workspace".into(),
        opening: crate::exchange::ExchangeOpening::user_text("Clarify the workspace".into()),
        opening_access_label: None,
        approval_mode: None,
        phase: crate::exchange::ExchangePhase::Running,
        checkpoint_before: None,
        checkpoint_after: None,
        attributed_diff_text: None,
        checkpoint_diff_text: None,
        attributed_matches_checkpoint: false,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        tool_timeout: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: None,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: 1,
        tool_counter: Default::default(),
        content_index: Default::default(),
        entry: Default::default(),
        node_list: Default::default(),
        metrics: Default::default(),
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),
        question: crate::exchange::ExchangeQuestion::None,
        clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 0 },
    };
    let mut store = SqliteStore::open(&controller.data_root)?;
    store.save_event_exchange_opening(&exchange)?;
    let id = exchange.id.clone();
    controller
        .presentation
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected(
                "question fixture presentation unavailable".to_owned(),
            )
        })?
        .update_live(
            Some(exchange),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
    Ok((root, controller, id))
}

fn settle_fixture(controller: &SessionController, exchange_id: &str) -> Result<()> {
    let mut store = SqliteStore::open(&controller.data_root)?;
    let exchange = store
        .load_exchange(exchange_id)?
        .context("missing question fixture exchange")?;
    close_fixture_exchange(
        controller,
        &mut store,
        exchange,
        crate::exchange::ExchangeOutcome::Interrupted,
    )
}

fn close_fixture_exchange(
    controller: &SessionController,
    store: &mut SqliteStore,
    mut exchange: crate::exchange::Exchange,
    outcome: crate::exchange::ExchangeOutcome,
) -> Result<()> {
    let now = crate::provider::retry::now_ms();
    exchange.begin_finalization(outcome, now)?;
    store.save_event_finalization(&exchange, now)?;
    exchange.finish(outcome, now)?;
    store.save_event_exchange_close(&exchange)?;
    controller
        .presentation
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected(
                "question fixture presentation unavailable".to_owned(),
            )
        })?
        .update_live(
            Some(exchange),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
    Ok(())
}

#[tokio::test]
async fn resolved_chat_continuation_dispatches_without_entering_the_user_queue() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    let (_root, controller, exchange_id) = fixture().await?;
    let session = controller.observer.session_id();
    let ids = controller.questions.ask(
        "automatic-continuation",
        &exchange_id,
        crate::question::QuestionOrigin::Chat,
        vec![crate::question::QuestionDraft {
            header: "Scope".into(),
            question: "What should change?".into(),
            requirement: crate::question::QuestionRequirement::Required,
            options: Vec::new(),
        }],
    )?;
    controller
        .questions
        .apply(crate::question::QuestionCommand {
            operation_id: "automatic-answer".into(),
            attachments: Vec::new(),
            question_id: ids[0].clone(),
            revision: 1,
            action: crate::question::QuestionAction::Answer {
                answer: crate::question::QuestionAnswer::Other {
                    text: "Inspect the existing behavior".into(),
                },
            },
        })?;
    controller.questions.admitted("automatic-answer")?;
    settle_fixture(&controller, &exchange_id)?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("missing mock controls")?;
    let held = script
        .dispatch(
            session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let crate::provider::mock_response::MockReply::Held { id } = held else {
        crate::error::bail!("missing continuation hold")
    };
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), crate::error::HarnessError>(())
    });
    {
        let history = crate::storage::HistoryReader::current(&controller.data_root)?;
        let connection = crate::storage::test::fixture_connection(&history);
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "exchange",
                column_name: "opening_stream_id",
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    }
    controller.attach_input(&sink).await?;
    let continued = script
        .dispatch(session, MockResponseCommand::Wait { id: id.clone() })
        .await?;
    assert!(
        matches!(continued, crate::provider::mock_response::MockReply::Pending { prompt, .. }
            if prompt.contains("Clarify the workspace"))
    );
    {
        let history = crate::storage::HistoryReader::current(&controller.data_root)?;
        crate::storage::test::fixture_connection(&history)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    }
    let admitted = crate::input::has_admitted_input(
        &controller.coordinator.submissions,
        &format!("question-continuation:{exchange_id}"),
    )?;
    script
        .dispatch(session, MockResponseCommand::Release { id })
        .await?;
    controller.finish_exchange_owner().await?;
    reader.abort();
    assert!(
        !admitted,
        "question continuation entered the shared input queue"
    );
    Ok(())
}

/// Capture the real owner event handle and task authority used by a tool callback.
pub(super) fn context(
    controller: &Arc<SessionController>,
    exchange: &str,
) -> crate::tools::ControlTurnContext {
    let mut context = crate::tools::ControlTurnContext::inactive(crate::provider::PromptMode::Chat);
    context.bind_test_task_controller(controller.task_controller.clone());
    context.questions = Some(controller.questions.clone());
    context.question_events = Some(controller.exchange_owner.question_events());
    context.question_exchange_id = Some(exchange.into());
    context
}

/// Capture immutable creation input before async intake so a replacement task cannot retarget it.
pub(super) fn creation(
    context: &crate::tools::ControlTurnContext,
    exchange: &str,
    operation: &str,
) -> Result<crate::exchange::QuestionCreation> {
    Ok(crate::exchange::QuestionCreation::new(
        crate::exchange::QuestionOperationId::new(operation.into())?,
        exchange.into(),
        None,
        vec![crate::question::QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: crate::question::QuestionRequirement::Optional,
            options: Vec::new(),
        }],
        crate::exchange::QuestionCreationOrigin::Workflow,
        crate::tools::TaskAuthority::capture(context).unwrap(),
    )?)
}
