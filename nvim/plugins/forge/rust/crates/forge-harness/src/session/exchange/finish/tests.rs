use super::*;

#[tokio::test]
async fn indexed_mock_exchange_closes_after_interrupted_check_and_native_ack() -> Result<()> {
    use crate::history::HistoryStore;
    use crate::session::checks::{CheckState, ConfigSnapshot};
    use crate::session::provider::{events::QueueItem, mock_response::MockResponseCommand};
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptTerminal,
    };

    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(workspace.path());
    let mut live = Session::initialize(
        forge_provider_fixtures::catalog(),
        crate::session::test::initialize_request(
            workspace.path(),
            data.path(),
            "indexed-check-owner",
        ),
    )?;
    let id = live.info.id.clone();
    live.checkpoint = None;
    live
        .provider_runtime
        .provider
        .mock_response_control()
        .context("mock provider control")?
        .apply_command(
            &id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: Vec::new(),
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;

    let (sink, _updates) = updates::channel();
    let mut start = InputStart::begin(
        &mut live,
        "finish".into(),
        Default::default(),
        sink,
    )?;
    let staged = live.stage_turn(
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    live.start_exchange(&staged.exchange, live.clock.now_ms())?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(id.as_str()))
        .await?;
    let mut stream =
        live.start_provider_turn(&mut Some(staged), engine)?;

    let exchange_id = live.exchange.as_ref().context("open exchange")?.record().id.clone();
    let mut check =
        forge_exchange::test_support::check_run("explicit-run", &id, &exchange_id, 2);
    check.workspace = workspace.path().to_string_lossy().into_owned();
    check.state = CheckState::Running;
    check.context = Some(forge_exchange::checks::model::CheckRunContext {
        automatic: false,
        trigger: "Explicit project checks".into(),
        task_id: None,
        snapshot: ConfigSnapshot::load(workspace.path())?,
        overrides: Default::default(),
        task_overrides: Default::default(),
        changed_files: Vec::new(),
    });
    assert!(
        live
            .store
            .save_check_run(&check, None)?
            .is_some()
    );

    stream.send();
    loop {
        match ProviderStream::next_provider_event(
            &mut stream.events,
            &mut stream.stream_open,
            &mut stream.state,
        ).await? {
            ExchangeEvent::ProviderEvent(event) => {
                stream.pending_events.push_back(event);
            }
            ExchangeEvent::ProviderReady => break,
            _ => crate::error::bail!("unexpected provider wake"),
        }
    }
    let attempt = stream.state.take_reply()?;
    let ProviderAttempt::Ready(outcome) = attempt else {
        crate::error::bail!("mock attempt was stale");
    };
    let outcome = (*outcome)?;
    stream.drain_events()?;
    let mut active = live.exchange.take().context("open exchange")?;
    while let Some(event_item) = stream.pending_events.pop_front() {
        if matches!(&event_item, QueueItem::Event(crate::session::provider::HarnessEvent::Native { event, .. })
            if matches!(event.as_ref(), forge_provider_api::ProviderEvent::Turn { .. }))
        {
            live
                .apply_root_event(&mut active, &mut stream, event_item)?
                .send()
                .await?;
        }
    }
    assert!(
        active.record()
            .turn
            .last()
            .is_some_and(|turn| turn.completed().is_some())
    );
    stream.settlement.seal_mutations(&[])?;
    let mut finalization = ExchangeFinish::new(
        start.take_submission()?,
        PromptMode::Chat,
        Vec::new(),
        Ok(outcome),
        stream.settlement.clone(),
        None,
        None,
    );
    finalization.phase = FinalizationPhase::SendingUpdates;
    finalization.after_updates(
        &mut live,
        &mut stream.checkpoint,
        &mut active,
        crate::session::ExchangeOutcome::Complete,
        &[],
    )?;
    assert!(matches!(
        finalization.next_signal(),
        Some(ExchangeEvent::FinalizeResponseRequested)
    ));
    assert_eq!(
        active.record().state(),
        ExchangeState::Finalizing
    );
    let reopened = HistoryStore::open(data.path())?;
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Running
    );
    check.state = CheckState::Interrupted;
    check.completed_at_ms = Some(3);
    live.store.save_check_run(&check, None)?;
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Running
    );

    finalization.set_collection(StopReason::Cancel(
        crate::session::command::CancelledInputPolicy::Retain,
    ));
    stream.finalization = Some(finalization);
    live.exchange = Some(active);
    let mut input_request = InputRequest { start, stream: Some(Box::new(stream)) };
    let action = live.update_exchange(&mut input_request, ExchangeEvent::FinalizeResponseRequested)?;
    let ExchangeAction::Run(job @ ExchangeJob::SendResponse(..)) = action else {
        crate::error::bail!("check interruption did not prepare a final reply");
    };
    let mut signal = job.run().await?;
    signal.send_events(|_| Ok(()));
    live.update_exchange(&mut input_request, signal)?;
    let ExchangeAction::Run(acknowledge @ ExchangeJob::AcknowledgeTurn { .. }) =
        live.update_exchange(&mut input_request, ExchangeEvent::UpdatesDrained)?
    else {
        crate::error::bail!("the final reply did not request provider acknowledgment");
    };
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Running
    );
    let acknowledged = acknowledge.run().await?;
    assert!(matches!(
        &acknowledged,
        ExchangeEvent::TurnAcknowledged(Ok(()))
    ));
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Running
    );
    assert!(matches!(
        live.update_exchange(&mut input_request, acknowledged)?,
        ExchangeAction::Finish(_)
    ));
    drop(reopened);
    let reopened = HistoryStore::open(data.path())?;
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    assert_eq!(
        reopened
            .load_check_history(&id)?
            .context("no indexed checks")?[0]
            .state,
        CheckState::Interrupted
    );
    Ok(())
}

/// Build a finalizing mock-provider request without starting any native work.
async fn finalizing_fixture() -> Result<(
    Session,
    ProviderStream,
    Box<InputStart>,
    tempfile::TempDir,
    tempfile::TempDir,
)> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live =
        crate::session::test::fixture_state(workspace.path(), data.path());
    live.checkpoint = None;
    let (sink, _updates) = updates::channel();
    let start = InputStart::begin(
        &mut live,
        "finish".into(),
        Default::default(),
        sink,
    )?;
    let staged = live.stage_turn(
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    live.start_exchange(&staged.exchange, live.clock.now_ms())?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(live.info.id.as_str()))
        .await?;
    let stream =
        live.start_provider_turn(&mut Some(staged), engine)?;
    Ok((live, stream, start, workspace, data))
}

#[tokio::test]
async fn stop_keeps_the_provider_reply_while_a_question_is_stopping() -> Result<()> {
    let (mut live, mut stream, start, _workspace, _data) = finalizing_fixture().await?;
    stream.question_stop_pending = true;
    stream.state.defer_reply(Box::new(Ok(TurnReport::default())));
    let mut input_request = InputRequest { start, stream: Some(Box::new(stream)) };
    let stop = StopReason::Cancel(crate::session::command::CancelledInputPolicy::Retain);
    for signal in [
        ExchangeEvent::ProviderReady,
        ExchangeEvent::CollectionStarted(stop),
        ExchangeEvent::CollectionCompleted(stop, None),
    ] {
        assert!(matches!(live.update_exchange(&mut input_request, signal)?, ExchangeAction::Wait));
    }
    assert!(!input_request.accepts_steering());
    let mut stream = input_request.stream.take()
        .context("stop discarded the pending provider reply")?;
    let ProviderAttempt::Ready(reply) = stream.state.take_reply()? else {
        crate::error::bail!("stop retried the finished request");
    };
    (*reply)?;
    Ok(())
}

/// Keep the original request until the editor has seen the answer.
#[tokio::test]
async fn answers_during_a_discussion_reuse_the_exchange_after_the_editor_update() -> Result<()> {
    use crate::plan::{PlanElicitation, PlanQuestion, PlanQuestionResponse, PlanQuestionSet};
    use forge_provider_api::forge::TurnKind;

    let (mut session, mut stream, mut start, _workspace, _data) = finalizing_fixture().await?;
    let exchange = session.exchange.as_mut().context("open exchange")?.record_mut();
    let id = exchange.id.clone();
    let mut questions = PlanElicitation::new(PlanQuestionSet {
        id: "orchard".into(),
        questions: vec![PlanQuestion {
            id: "variety".into(),
            header: "Variety".into(),
            question: "Which fruit should we plant?".into(),
            options: Vec::new(),
            allow_freeform: true,
        }],
    });
    questions.begin_clarification("variety")?;
    questions.answer("variety", PlanQuestionResponse::Other { text: "Pear".into() })?;
    exchange.set_elicitation(Some(questions));
    session.store.save_interaction_question(exchange, 2)?;
    start.resume_when_answered = true;
    drop(stream.state.take_task());
    let mut finish = ExchangeFinish::new(
        start.take_submission()?,
        PromptMode::Chat,
        Vec::new(),
        Ok(TurnReport::default()),
        stream.settlement.clone(),
        None,
        None,
    );
    finish.phase = FinalizationPhase::SendingUpdates;
    stream.finalization = Some(finish);
    let mut input = InputRequest { start, stream: Some(Box::new(stream)) };
    let ExchangeAction::Run(send) = session.update_exchange(&mut input, ExchangeEvent::UpdatesDrained)? else {
        crate::error::bail!("discussion did not send its saved answer");
    };
    let stream = input.stream.as_ref().unwrap();
    assert!(stream.finishing());
    let event = send.run().await?;
    assert!(matches!(&event, ExchangeEvent::AnswersSent { result: Ok(_), .. }));
    session.update_exchange(&mut input, event)?;

    let stream = input.stream.as_ref().unwrap();
    assert!(matches!(stream.prompt.request.input.turn().kind(), TurnKind::WorkflowAnswers { .. }));
    assert!(!input.start.resume_when_answered);
    assert!(session.view.questions.interaction(&id).is_none());
    let exchange = session.exchange.as_ref().context("resumed exchange")?.record();
    assert_eq!(exchange.id, id);
    assert_eq!(exchange.input_nodes().filter(|node| node.intent == InputIntent::Answer).count(), 1);
    Ok(())
}

/// Keep a late question update or retry from restarting cancelled input.
#[tokio::test]
async fn cancelled_input_never_restarts_provider() -> Result<()> {
    for phase in [
        FinalizationPhase::SendingAnswers,
        FinalizationPhase::ResumeStale,
    ] {
        cancelled_input(phase).await?;
    }
    Ok(())
}

/// Drive a cancellation race through the pending reply.
async fn cancelled_input(phase: FinalizationPhase) -> Result<()> {
    let (mut live, mut stream, mut start, _workspace, _data) =
        finalizing_fixture().await?;
    drop(stream.state.take_task());
    let mut finalization = ExchangeFinish::new(
        start.take_submission()?,
        PromptMode::Chat,
        Vec::new(),
        Ok(TurnReport::default()),
        stream.settlement.clone(),
        None,
        Some(StopReason::Cancel(
            crate::session::command::CancelledInputPolicy::Retain,
        )),
    );
    finalization.phase = phase;
    let signal = match phase {
        FinalizationPhase::SendingAnswers => ExchangeEvent::AnswersSent {
            result: Ok(Vec::new()),
            prompt: Box::new(stream.prompt.clone()),
        },
        FinalizationPhase::ResumeStale => finalization.next_signal().unwrap(),
        _ => unreachable!(),
    };
    stream.collection = Some(StopReason::Cancel(
        crate::session::command::CancelledInputPolicy::Retain,
    ));
    stream.finalization = Some(finalization);
    let mut input_request = InputRequest { start, stream: Some(Box::new(stream)) };
    assert!(matches!(
        live.update_exchange(&mut input_request, signal)?,
        ExchangeAction::Wait
    ));
    let stream = input_request.stream.context("cancelled request lost its provider stream")?;
    assert!(stream.finishing(), "cancelled input restarted the provider");
    let finalization = stream.finalization.as_ref().unwrap();
    assert!(finalization.phase == FinalizationPhase::ApplyReport);
    assert!(matches!(
        finalization.outcome,
        Err(ProviderError::Cancelled)
    ));
    assert!(!stream.state.is_active());
    assert!(!stream.state.has_reply());
    Ok(())
}
