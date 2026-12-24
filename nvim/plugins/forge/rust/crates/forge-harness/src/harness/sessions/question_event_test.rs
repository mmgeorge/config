use super::*;

/// Start a session that can process questions without a native provider.
pub(super) async fn question_session() -> Result<(tempfile::TempDir, Arc<SessionHandle>)> {
    let root = tempfile::tempdir()?;
    let live = Session::initialize(
        forge_provider_fixtures::catalog(),
        mock_session(root.path(), "question-events"),
    )?;
    let handle = SessionHandle::start(live)?;
    Ok((root, handle))
}

/// Admit an unfinished root exchange to the session timeline used by question intake.
pub(super) async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionHandle>, String)> {
    let (root, handle) = question_session().await?;
    let session = handle.services.observer.session_id();
    let exchange = crate::session::Exchange {
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_scope_id: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: forge_thread_identity::primary_agent_id(session),
        id: "1".into(),
        session_id: session.into(),
        ordinal: 1,
        prompt: "Clarify the workspace".into(),
        opening: crate::session::ExchangeOpening::user_text("Clarify the workspace".into()),
        opening_access_label: None,
        approval_mode: None,
        phase: crate::session::ExchangePhase::Running,
        checkpoint_before: None,
        checkpoint_after: None,
        checkpoint_diff_text: None,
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
        question: crate::session::ExchangeQuestion::None,
        clock: crate::session::ExchangeClock::Paused { elapsed_ms: 0 },
    };
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    store.save_exchange_opening(&exchange)?;
    let id = exchange.id.clone();
    handle
        .services.observer.timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected(
                "question fixture timeline unavailable".to_owned(),
            )
        })?
        .update_live(
            Some(exchange),
            crate::session::phase::SessionPhase::Idle,
            false,
        )?;
    Ok((root, handle, id))
}

fn settle_fixture(handle: &SessionHandle, exchange_id: &str) -> Result<()> {
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    let exchange = store
        .load_exchange(exchange_id)?
        .context("missing question fixture exchange")?;
    close_fixture_exchange(
        handle,
        &mut store,
        exchange,
        crate::session::ExchangeOutcome::Interrupted,
    )
}

fn close_fixture_exchange(
    handle: &SessionHandle,
    store: &mut HistoryStore,
    mut exchange: crate::session::Exchange,
    outcome: crate::session::ExchangeOutcome,
) -> Result<()> {
    let now = crate::session::provider::retry::now_ms();
    exchange.begin_finalization(outcome, now)?;
    store.begin_exchange_close(&exchange, now)?;
    exchange.finish(outcome, now)?;
    store.save_exchange_close(&exchange, &[])?;
    handle
        .services.observer.timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected(
                "question fixture timeline unavailable".to_owned(),
            )
        })?
        .update_live(
            Some(exchange),
            crate::session::phase::SessionPhase::Idle,
            false,
        )?;
    Ok(())
}

#[tokio::test]
async fn answered_question_resumes_the_turn_without_queuing_user_input() -> Result<()> {
    use crate::session::provider::mock_response::MockResponseCommand;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    let (_root, handle, exchange_id) = fixture().await?;
    let session = handle.services.observer.session_id();
    let ids = handle.services.observer.questions.ask(
        "automatic-continuation",
        &exchange_id,
        crate::session::questions::QuestionOrigin::Chat,
        vec![crate::session::questions::QuestionDraft {
            header: "Scope".into(),
            question: "What should change?".into(),
            requirement: crate::session::questions::QuestionRequirement::Required,
            options: Vec::new(),
        }],
    )?;
    handle
        .services.observer.questions
        .apply(crate::session::questions::QuestionCommand {
            operation_id: "automatic-answer".into(),
            attachments: Vec::new(),
            question_id: ids[0].clone(),
            revision: 1,
            action: crate::session::questions::QuestionAction::Answer {
                answer: crate::session::questions::QuestionAnswer::Other {
                    text: "Inspect the existing behavior".into(),
                },
            },
        })?;
    handle.services.observer.questions.admitted("automatic-answer")?;
    settle_fixture(&handle, &exchange_id)?;
    let script = handle
        .provider_handle()
        .mock_response_control()
        .context("missing mock controls")?;
    let held = script
        .apply_command(
            session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let crate::session::provider::mock_response::MockReply::Held { id } = held else {
        crate::error::bail!("missing continuation hold")
    };
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), crate::error::HarnessError>(())
    });
    {
        let history = crate::history::ReadStore::current(&handle.services.observer.data_root)?;
        let connection = crate::history::test::fixture_connection(&history);
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "exchange",
                column_name: "opening_stream_id",
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    }
    handle.attach_input(&sink).await?;
    let continued = script
        .apply_command(session, MockResponseCommand::Wait { id: id.clone() })
        .await?;
    assert!(
        matches!(continued, crate::session::provider::mock_response::MockReply::Pending { prompt, .. }
            if prompt.contains("Clarify the workspace"))
    );
    {
        let history = crate::history::ReadStore::current(&handle.services.observer.data_root)?;
        crate::history::test::fixture_connection(&history)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    }
    let continuation_id = format!("question-continuation:{exchange_id}");
    let admitted_before_release = crate::session::input::has_admitted_input(
        &handle.services.observer.input,
        &continuation_id,
    )?;
    script
        .apply_command(session, MockResponseCommand::Release { id })
        .await?;
    handle.finish_session_task().await?;
    reader.abort();
    assert!(
        !admitted_before_release,
        "continuation entered the shared input queue before provider release"
    );
    assert!(
        !crate::session::input::has_admitted_input(
            &handle.services.observer.input,
            &continuation_id,
        )?,
        "continuation entered the shared input queue while the session finished"
    );
    Ok(())
}

/// Build a tool context with the session's questions, event sender and task access.
pub(super) fn context(
    handle: &Arc<SessionHandle>,
    exchange: &str,
) -> crate::session::tools::ControlTurnContext {
    let mut context = crate::session::tools::ControlTurnContext::inactive(
        crate::session::provider::PromptMode::Chat,
    );
    context.bind_test_tasks(handle.services.tasks.clone());
    context.questions = Some(handle.services.observer.questions.clone());
    context.question_events = Some(handle.sender.question_events());
    context.question_exchange_id = Some(exchange.into());
    context
}

/// Capture immutable creation input before async intake so a replacement task cannot retarget it.
pub(super) fn creation(
    context: &crate::session::tools::ControlTurnContext,
    exchange: &str,
    operation: &str,
) -> Result<crate::session::QuestionCreation> {
    Ok(crate::session::QuestionCreation::new(
        crate::session::QuestionOperationId::new(operation.into())?,
        exchange.into(),
        None,
        vec![crate::session::questions::QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: crate::session::questions::QuestionRequirement::Optional,
            options: Vec::new(),
        }],
        crate::session::QuestionCreationOrigin::Workflow,
        context.callback_permit().unwrap(),
    )?)
}
