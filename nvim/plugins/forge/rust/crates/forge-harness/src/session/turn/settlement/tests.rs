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

    let (publication, _updates) = updates::channel();
    let mut start = TurnStart::begin(
        &mut live,
        "finish".into(),
        Default::default(),
        publication,
    )?;
    let staged = live.stage_turn(
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    live.begin_exchange_runtime(&staged.exchange, live.clock.now_ms())?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(id.as_str()))
        .await?;
    let mut transaction =
        live.start_provider_turn(&mut Some(staged), engine)?;

    let exchange_id = transaction.context.exchange.record().id.clone();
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

    transaction.native.start();
    loop {
        match transaction.native.next().await? {
            ForegroundSignal::ProviderEvent(event) => {
                transaction.pending_session_observations.push_back(event);
            }
            ForegroundSignal::ProviderReady => break,
            _ => crate::error::bail!("unexpected provider wake"),
        }
    }
    let attempt = transaction.native.take_reply()?;
    let ProviderAttempt::Ready(outcome) = attempt else {
        crate::error::bail!("mock attempt was stale");
    };
    let outcome = (*outcome)?;
    live.collect_foreground_observations(&mut transaction)?;
    while let Some(observation) = transaction.pending_session_observations.pop_front() {
        if matches!(&observation, QueueItem::Event(crate::session::provider::HarnessEvent::Native { event, .. })
            if matches!(event.as_ref(), forge_provider_api::ProviderEvent::Turn { .. }))
        {
            live
                .apply_foreground_observation(&mut transaction, observation)?
                .publish()
                .await?;
        }
    }
    assert!(
        transaction
            .context
            .exchange
            .record()
            .turn
            .last()
            .is_some_and(|turn| turn.completed().is_some())
    );
    transaction.settlement.seal_mutations(&[])?;
    let mut finalization = ForegroundFinalization::new(
        start.take_submission()?,
        PromptMode::Chat,
        Vec::new(),
        Ok(outcome),
        transaction.settlement.clone(),
        None,
        None,
    );
    finalization.phase = FinalizationPhase::AwaitingPublication;
    finalization.after_host_publications(
        &mut live,
        transaction.context.runtime.as_mut().context("no runtime")?,
        &mut transaction.context.exchange,
        crate::session::ExchangeOutcome::Complete,
        &[],
    )?;
    assert!(matches!(
        finalization.next_signal(),
        Some(ForegroundSignal::FinalizeResponseRequested)
    ));
    assert_eq!(
        transaction.context.exchange.record().state(),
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

    finalization.set_collection(ForegroundCollection::Cancel(
        crate::session::command::CancelledInputPolicy::Retain,
    ));
    transaction.finalization = Some(finalization);
    let action =
        response::prepare(&mut live, &mut transaction, &mut start)?;
    let mut foreground = ForegroundTurn::Active {
        phase: TurnPhase::Finalizing,
        transaction: Box::new(transaction),
        start,
    };
    let ForegroundAction::Run(job @ ForegroundJob::FinalResponsePublication(..)) = action else {
        crate::error::bail!("check interruption did not prepare final publication");
    };
    let signal = match job.run().await? {
        ForegroundSignal::Publish(kind, _) => kind.published(Ok(())),
        signal => signal,
    };
    live.step_foreground(&mut foreground, signal)?;
    let ForegroundAction::Run(acknowledge @ ForegroundJob::AcknowledgeTurn { .. }) =
        live.step_foreground(&mut foreground, ForegroundSignal::PublicationDrained)?
    else {
        crate::error::bail!("final publication did not request native settlement");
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
        ForegroundSignal::TurnAcknowledged(Ok(()))
    ));
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Running
    );
    assert!(matches!(
        live.step_foreground(&mut foreground, acknowledged)?,
        ForegroundAction::Finish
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

/// Build a finalizing mock-provider foreground without starting any native work.
async fn finalizing_fixture() -> Result<(
    Session,
    RunningTurn,
    Box<TurnStart>,
    tempfile::TempDir,
    tempfile::TempDir,
)> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live =
        crate::session::test::fixture_state(workspace.path(), data.path());
    live.checkpoint = None;
    let (publication, _updates) = updates::channel();
    let start = TurnStart::begin(
        &mut live,
        "finish".into(),
        Default::default(),
        publication,
    )?;
    let staged = live.stage_turn(
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    live.begin_exchange_runtime(&staged.exchange, live.clock.now_ms())?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(live.info.id.as_str()))
        .await?;
    let transaction =
        live.start_provider_turn(&mut Some(staged), engine)?;
    Ok((live, transaction, start, workspace, data))
}

#[tokio::test]
async fn stop_keeps_the_provider_reply_while_a_question_is_stopping() -> Result<()> {
    let (mut live, mut transaction, start, _workspace, _data) = finalizing_fixture().await?;
    transaction.question_stop_pending = true;
    transaction.native.defer_reply(Box::new(Ok(TurnReport::default())));
    let mut turn = ForegroundTurn::Active {
        phase: TurnPhase::Running,
        transaction: Box::new(transaction),
        start,
    };
    let stop = ForegroundCollection::Cancel(crate::session::command::CancelledInputPolicy::Retain);
    for signal in [
        ForegroundSignal::ProviderReady,
        ForegroundSignal::CollectionStarted(stop),
        ForegroundSignal::CollectionCompleted(stop, None),
    ] {
        assert!(matches!(live.step_foreground(&mut turn, signal)?, ForegroundAction::Wait));
    }
    assert!(!turn.accepts_steering());
    let ForegroundTurn::Active { mut transaction, .. } = turn else {
        crate::error::bail!("stop discarded the pending provider reply");
    };
    let ProviderAttempt::Ready(reply) = transaction.native.take_reply()? else {
        crate::error::bail!("stop retried the finished request");
    };
    (*reply)?;
    Ok(())
}

/// Keep late publications and stale continuations from restarting a cancelled turn.
#[tokio::test]
async fn cancelled_continuations_never_restart_native_work() -> Result<()> {
    for phase in [
        FinalizationPhase::ClarificationPublication,
        FinalizationPhase::ResumeStale,
    ] {
        cancelled_continuation(phase).await?;
    }
    Ok(())
}

/// Drive one publication race directly through its retained finalization state.
async fn cancelled_continuation(phase: FinalizationPhase) -> Result<()> {
    let (mut live, mut transaction, mut start, _workspace, _data) =
        finalizing_fixture().await?;
    drop(transaction.native.take_task());
    let mut finalization = ForegroundFinalization::new(
        start.take_submission()?,
        PromptMode::Chat,
        Vec::new(),
        Ok(TurnReport::default()),
        transaction.settlement.clone(),
        None,
        Some(ForegroundCollection::Cancel(
            crate::session::command::CancelledInputPolicy::Retain,
        )),
    );
    finalization.phase = phase;
    let signal = match phase {
        FinalizationPhase::ClarificationPublication => {
            ForegroundSignal::Published(TurnPublication::Clarification, Ok(()))
        }
        FinalizationPhase::ResumeStale => finalization.next_signal().unwrap(),
        _ => unreachable!(),
    };
    transaction.finalization = Some(finalization);
    let mut foreground = ForegroundTurn::Active {
        phase: TurnPhase::Finalizing,
        transaction: Box::new(transaction),
        start,
    };
    assert!(matches!(
        live.step_foreground(&mut foreground, signal)?,
        ForegroundAction::Wait
    ));
    let ForegroundTurn::Active { phase: TurnPhase::Finalizing, transaction, .. } = foreground else {
        crate::error::bail!("cancelled continuation restarted native execution");
    };
    let finalization = transaction.finalization.as_ref().unwrap();
    assert!(finalization.phase == FinalizationPhase::ApplyReport);
    assert!(matches!(
        finalization.outcome,
        Err(ProviderError::Cancelled)
    ));
    assert!(!transaction.native.is_active());
    assert!(!transaction.native.has_reply());
    Ok(())
}
