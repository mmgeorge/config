use super::*;
use crate::exchange::command::ExchangeContinuationAuthority as _;

/// Initialize the actual question owner without a native provider protocol.
pub(super) async fn controller_fixture() -> Result<(tempfile::TempDir, Arc<SessionController>)> {
    let root = tempfile::tempdir()?;
    let broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"question-owner-events",
            "provider":{"kind":"mock","command":[]},
        }))?,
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
        .map_err(|_| anyhow::anyhow!("question fixture presentation unavailable"))?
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
        .map_err(|_| anyhow::anyhow!("question fixture presentation unavailable"))?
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
    let id = held["id"]
        .as_str()
        .context("missing continuation hold")?
        .to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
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
        continued["prompt"]
            .as_str()
            .is_some_and(|prompt| prompt.contains("Clarify the workspace"))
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

#[tokio::test]
async fn explicit_question_continue_dispatches_without_entering_the_user_queue() -> Result<()> {
    use crate::exchange::command::{
        Command, CommandId, CommandOutcome, CommandRequest, ExchangeContinuationSelection,
        InputControl, PlanQuestionSetSelection, QuestionContinuationSelection, QuestionWorkflow,
        TaskCommandOutcome, WorkflowContinuationRequest, WorkflowContinuationTarget,
    };
    let (_root, controller, exchange_id) = fixture().await?;
    let session = controller.observer.session_id();
    let mut store = SqliteStore::open(&controller.data_root)?;
    let source = save_question_set(&controller, &mut store, &exchange_id)?;
    close_fixture_exchange(
        &controller,
        &mut store,
        source,
        crate::exchange::ExchangeOutcome::Complete,
    )?;
    store.answer_question_command(
        session,
        &json!({
            "operation_id":"answer-explicit-continue",
            "target":{"owner":"interaction","id":exchange_id,"set_id":"continue-set","revision":1},
            "question_id":"question","response":{"kind":"selected","option":"First"}
        }),
    )?;
    let source = store
        .load_exchange(&exchange_id)?
        .context("missing answered source")?;
    let questions =
        PlanQuestionSetSelection::capture(source.elicitation().context("missing answered set")?)?;
    let exchange = ExchangeContinuationSelection::capture(&source, None)?;
    drop(store);
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    let operation = CommandRequest {
        id: CommandId::new("explicit-question-continue")?,
        command: Command::ContinueWorkflow(WorkflowContinuationRequest {
            target: WorkflowContinuationTarget::Questions(QuestionContinuationSelection {
                questions,
                workflow: QuestionWorkflow::Exchange(exchange),
            }),
            message: None,
        }),
        input_control: InputControl::AtExecution,
    };
    let outcome = controller.execute_command(operation, &sink).await?;
    let CommandOutcome::Task(TaskCommandOutcome::Continued { input, scope, .. }) = outcome.outcome
    else {
        anyhow::bail!(
            "question continuation did not start a provider turn: {:?}",
            outcome.outcome
        );
    };
    assert!(!crate::input::has_admitted_input(
        &controller.coordinator.submissions,
        input.as_str()
    )?);
    assert_ne!(scope.exchange_id.as_str(), exchange_id);
    let retained = SqliteStore::read_only(&controller.data_root)?
        .load_exchange(&exchange_id)?
        .context("missing completed question source after continuation")?;
    assert_eq!(retained.state(), crate::exchange::ExchangeState::Complete);
    assert!(retained.elicitation().is_none());
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

#[tokio::test]
async fn targeted_clarification_starts_discussion_without_entering_the_user_queue() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;

    let (_root, controller, exchange_id) = fixture().await?;
    let session = controller.observer.session_id();
    save_question_set(
        &controller,
        &mut SqliteStore::open(&controller.data_root)?,
        &exchange_id,
    )?;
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
    let hold_id = held["id"]
        .as_str()
        .context("missing clarification hold")?
        .to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let control = controller.coordinator.submissions.snapshot()?;
    controller
        .input_request(
            Request {
                id: 1,
                method: "session.active.input.apply".into(),
                params: json!({
                    "id":"clarify-operation","control_revision":control.control_revision,
                    "target":{"owner":"interaction","id":exchange_id,"set_id":"continue-set",
                        "revision":1,"question_id":"question"},
                    "action":{"kind":"submit","message":{"id":"clarify-input","intent":"auto",
                        "text":"Why is the first choice recommended?"}}
                }),
            },
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    assert!(
        controller
            .questions
            .has_clarification_operation("clarify-operation")?
    );
    script
        .dispatch(
            session,
            MockResponseCommand::Wait {
                id: hold_id.clone(),
            },
        )
        .await?;
    assert!(!crate::input::has_admitted_input(
        &controller.coordinator.submissions,
        "clarify-input"
    )?);
    script
        .dispatch(session, MockResponseCommand::Release { id: hold_id })
        .await?;
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

fn save_question_set(
    controller: &SessionController,
    store: &mut SqliteStore,
    exchange_id: &str,
) -> Result<crate::exchange::Exchange> {
    let mut source = controller
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("question fixture presentation unavailable"))?
        .live_exchange(exchange_id)
        .cloned()
        .context("missing question source")?;
    source.set_awaiting_input(true);
    source.set_elicitation(Some(crate::plan::PlanElicitation::new(
        serde_json::from_value(json!({
            "id":"continue-set","questions":[{"id":"question","header":"Choice","question":"Which?",
                "options":[{"label":"First","description":"First choice","recommended":true}],
                "allow_freeform":true}]
        }))?,
    )));
    store.save_interaction_question(&source, 2)?;
    controller
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("question fixture presentation unavailable"))?
        .replace_owned_exchange(
            source.clone(),
            crate::session::state_machine::SessionPhase::Idle,
            false,
            None,
        )?;
    Ok(source)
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

/// Waiting publication must not hold the runtime lock, lose a fast answer, or manufacture input delivery.
#[tokio::test(start_paused = true)]
async fn waiting_question_owner_publishes_before_barrier_and_allows_revision_and_answer()
-> Result<()> {
    let bound = std::time::Duration::from_secs(3600);
    let (_root, controller, exchange) = fixture().await?;
    let mut context = context(&controller, &exchange);
    // Owner intake authenticates tool-created questions against a live native invocation,
    // which this fixture never starts. The local question controller exercises the same
    // publication barrier, revision, and answer delivery without that admission proof;
    // authenticated owner routing is covered by live session tests.
    context.question_events = None;
    let executor = crate::tools::ControlToolExecutor::new(context);
    let broker = controller.broker.lock().await;
    let (barrier, published) = tokio::sync::oneshot::channel();
    let mut waiting = Box::pin(executor.execute_with_barrier(crate::tools::ControlToolInvocation { item_id: None, call_id: None,
        task_permit: None, name: "question_ask".into(), arguments: json!({"wait":true,"questions":[{"header":"Scope","question":"Which scope?","options":[]}]}).into(),
    }, Some(barrier)));
    tokio::time::timeout(bound, async {
        tokio::select! {
            result = waiting.as_mut() => Err(anyhow::anyhow!("waiting question settled before an answer: {}", result.is_ok())),
            ready = published => ready.context("question publication barrier was lost"),
        }
    }).await.context("the waiting tool never published its initial question")??;
    let question = controller.questions.snapshot()?.questions[0].clone();
    assert!(question.pending());
    assert_eq!(
        question.delivery,
        crate::question::QuestionDelivery::ToolResult
    );
    {
        let revised = tokio::time::timeout(bound, executor.execute(crate::tools::ControlToolInvocation { item_id: None, call_id: None,
            task_permit: None, name: "question_revise".into(), arguments: json!({"question_id":question.id,"revision":1,"draft":{"header":"Scope","question":"Which project scope?","options":[]}}).into(),
        })).await.context("the question revision did not settle")??;
        assert!(revised.result.is_ok());
    }
    assert_eq!(
        controller.questions.snapshot()?.questions[0]
            .content
            .revision,
        2
    );
    tokio::time::timeout(
        bound,
        controller
            .exchange_owner
            .question_events()
            .change(crate::exchange::QuestionChange::user(
                crate::question::QuestionCommand {
                    operation_id: "fast-answer".into(),
                    attachments: Vec::new(),
                    question_id: question.id,
                    revision: 2,
                    action: crate::question::QuestionAction::Answer {
                        answer: crate::question::QuestionAnswer::Other {
                            text: "Workspace".into(),
                        },
                    },
                },
            )?),
    )
    .await
    .context("the question owner did not acknowledge the answer")??;
    let outcome = tokio::time::timeout(bound, waiting.as_mut())
        .await
        .context("the waiting tool did not receive the committed answer")??;
    let answer: Value = serde_json::from_str(&outcome.result?.message)?;
    assert_eq!(
        answer["answers"][0]["resolution"]["answer"]["text"],
        "Workspace"
    );
    let outbox = controller.questions.outbox()?;
    assert_eq!(outbox.len(), 1);
    assert_eq!(outbox[0].id, "fast-answer");
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    drop(broker);
    settle_fixture(&controller, &exchange)?;
    tokio::time::timeout(bound, controller.finish_exchange_owner())
        .await
        .context("the question owner did not finish shutdown")??;
    Ok(())
}
