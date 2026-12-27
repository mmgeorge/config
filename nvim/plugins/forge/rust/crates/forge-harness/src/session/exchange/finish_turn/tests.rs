use super::*;

#[tokio::test]
async fn stop_while_finishing_closes_the_exchange_as_cancelled() -> Result<()> {
    use crate::history::HistoryStore;
    use crate::session::checks::{CheckState, ConfigSnapshot};
    use crate::session::exchange::jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake};
    use crate::session::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestInputAcceptance, TestPromptScript, TestPromptTerminal};

    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(workspace.path());
    let mut live = crate::session::test::initialize(crate::session::test::initialize_request(
        workspace.path(),
        data.path(),
        "indexed-check-owner",
    ))?;
    let id = live.info.id.clone();
    live.checkpoint = None;
    live.provider_runtime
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

    let (sink, updates) = updates::channel();
    let staged = crate::session::exchange::start::stage_turn(&mut live,
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    let exchange = crate::session::exchange::open_exchange::live_exchange(&live, staged.exchange_id.as_str())?
        .context("staged exchange")?;
    let now = live.clock.now_ms();
    crate::session::exchange::open_exchange::start_exchange(&mut live, &exchange, now)?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(id.as_str()))
        .await?;
    let mut request =
        request_for_turn(crate::session::exchange::start::provider_prompt::start_provider_turn(&mut live, &mut Some(staged), engine)?, sink);

    let exchange_id = live
        .exchange
        .as_ref()
        .context("open exchange")?
        .record()
        .id
        .clone();
    let mut check = forge_exchange::test_support::check_run("explicit-run", &id, &exchange_id, 2);
    check.workspace = workspace.path().to_string_lossy().into_owned();
    check.state = CheckState::Running;
    check.context.snapshot = ConfigSnapshot::load(workspace.path())?;
    crate::history::check::admit(&mut live.store, &check)?;

    let mut jobs = ExchangeJobs::new(updates, None);
    jobs.can_advance = true;
    // The fixture already opened the exchange.
    jobs.after_jobs = None;
    let saved_state = || -> Result<_> {
        Ok(HistoryStore::open(data.path())?
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state())
    };
    let stop = StopReason::Cancel;
    let mut stopped = false;
    loop {
        if !jobs.finished() {
            request.send_prompt();
        }
        jobs.start(true);
        let ExchangeWake::Event(mut event) = jobs.next(Some(&mut request)).await else {
            continue;
        };
        event.send_events(|_| Ok(()));
        let action = if jobs.finished() {
            ExchangeAction::Wait
        } else {
            assert_eq!(
                saved_state()?,
                ExchangeState::Running,
                "closed before acknowledgment"
            );
            crate::session::exchange::update_exchange(&mut live, &mut request, *event)?
        };
        let progress = jobs.schedule(action);
        if !stopped && request.finished().is_some() {
            stopped = true;
            check.state = CheckState::Interrupted;
            check.completed_at_ms = Some(3);
            crate::history::check::finish(&mut live.store, &check, false)?;
            for event in [
                ExchangeEvent::Stop(StopUpdate::Started(stop)),
                ExchangeEvent::Stop(StopUpdate::Confirmed(stop)),
            ] {
                let action = crate::session::exchange::update_exchange(&mut live, &mut request, event)?;
                jobs.schedule(action);
            }
        }
        match progress {
            ExchangeProgress::Waiting => {}
            ExchangeProgress::Finished(_) => break,
            ExchangeProgress::Failed(error, _) => return Err(error),
        }
    }
    assert!(stopped);
    let reopened = HistoryStore::open(data.path())?;
    assert_eq!(
        reopened
            .load_exchange(&exchange_id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    assert_eq!(
        crate::history::check::load_history(&reopened, &id)?[0].state,
        CheckState::Interrupted
    );
    Ok(())
}

/// Build a finalizing mock-provider request without starting any native work.
async fn finalizing_fixture()
-> Result<(Session, InputRequest, tempfile::TempDir, tempfile::TempDir)> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    live.checkpoint = None;
    let (sink, _updates) = updates::channel();
    let staged = crate::session::exchange::start::stage_turn(&mut live,
        "finish",
        PromptMode::Chat,
        TurnTarget::Open(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
        None,
    )?;
    let exchange = crate::session::exchange::open_exchange::live_exchange(&live, staged.exchange_id.as_str())?
        .context("staged exchange")?;
    let now = live.clock.now_ms();
    crate::session::exchange::open_exchange::start_exchange(&mut live, &exchange, now)?;
    let engine = live
        .provider_threads()
        .open_thread(&crate::session::provider::SessionId::from(
            live.info.id.as_str(),
        ))
        .await?;
    let request =
        request_for_turn(crate::session::exchange::start::provider_prompt::start_provider_turn(&mut live, &mut Some(staged), engine)?, sink);
    Ok((live, request, workspace, data))
}

#[tokio::test]
async fn stop_keeps_a_reply_that_waits_for_steering() -> Result<()> {
    let (mut live, mut request, _workspace, _data) = finalizing_fixture().await?;
    let running = request.running_mut().context("running turn")?;
    running
        .turn
        .defer_reply(Box::new(Ok(TurnReport::default())));
    let stop = StopReason::Cancel;
    for signal in [
        ExchangeEvent::Stop(StopUpdate::Started(stop)),
        ExchangeEvent::Stop(StopUpdate::Confirmed(stop)),
    ] {
        assert!(matches!(
            crate::session::exchange::update_exchange(&mut live, &mut request, signal)?,
            ExchangeAction::Wait
        ));
    }
    assert!(!request.accepts_steering());
    let running = request
        .running_mut()
        .context("stop discarded the pending provider reply")?;
    let ProviderAttempt::Ready(reply) = running.turn.take_reply()? else {
        crate::error::bail!("stop retried the finished request");
    };
    (*reply)?;
    Ok(())
}

/// Keep a late retry from restarting cancelled input.
#[tokio::test]
async fn cancelled_input_never_restarts_provider() -> Result<()> {
    let (mut live, mut request, _workspace, _data) = finalizing_fixture().await?;
    let InputStage::Turn { running, finished } = &mut request.stage else {
        crate::error::bail!("the fixture has no turn");
    };
    let prompt = crate::session::provider_request::provider_prompt(&live, ProviderInput::from_user_text("finish"), PromptMode::Chat)?;
    running
        .turn
        .hold_for_retry(Box::new(prompt), None, RetryState::default());
    running
        .turn
        .record_stop(StopReason::Cancel, StopStatus::Confirmed)?;
    *finished = Some(FinishedTurn::new(Ok(TurnReport::default())));
    let resend = super::with_finishing(&mut live, &mut request, super::resend_prompt)?;
    assert!(matches!(resend, Resend::Cancelled));
    let running = request
        .running()
        .context("cancelled request lost its turn")?;
    assert!(
        !running.turn.is_active(),
        "cancelled input restarted the provider"
    );
    assert!(matches!(
        request
            .finished()
            .context("cancelled turn lost its result")?
            .outcome,
        Err(ProviderError::Cancelled)
    ));
    Ok(())
}

fn request_for_turn(running: RunningTurn, sink: updates::SessionUpdateSink) -> InputRequest {
        InputRequest {
            stage: InputStage::Turn {
                running: Box::new(running),
                finished: None,
            },
            input: Input::new(Default::default(), sink),
            reason: None,
            deferred: None,
        }
}
