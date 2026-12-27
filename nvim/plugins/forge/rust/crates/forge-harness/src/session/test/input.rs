use super::super::{ExchangeAdmission, PromptMode, ProviderEvent, ProviderInput};
use super::test_support::{completed_message, fixture_state, repository};
use crate::error::{Context, Result, ensure};
use crate::session::command::InputId;
use crate::session::input::{
    InputAction, InputMessage, InputOperation, InputRoute, SessionInputQueue,
};
use crate::session::provider::ThreadScope;
use crate::session::provider::test_support::host_fixture_provider;
use std::sync::Arc;
use std::sync::atomic::Ordering;

struct BoundarySteeringProvider {
    capability: crate::session::provider::ProviderCapability,
    initial_started: Arc<tokio::sync::Semaphore>,
    initial_release: Arc<tokio::sync::Semaphore>,
    steering_deferred: Arc<tokio::sync::Semaphore>,
    follow_up_started: Arc<tokio::sync::Semaphore>,
    follow_up_accept: Arc<tokio::sync::Semaphore>,
    follow_up_release: Arc<tokio::sync::Semaphore>,
    input: Arc<std::sync::Mutex<Vec<String>>>,
    fail_response: Arc<std::sync::atomic::AtomicBool>,
}

impl BoundarySteeringProvider {
    fn new() -> Self {
        Self {
            capability: crate::session::provider::test_support::fixture_capability(),
            initial_started: Arc::new(tokio::sync::Semaphore::new(0)),
            initial_release: Arc::new(tokio::sync::Semaphore::new(0)),
            steering_deferred: Arc::new(tokio::sync::Semaphore::new(0)),
            follow_up_started: Arc::new(tokio::sync::Semaphore::new(0)),
            follow_up_accept: Arc::new(tokio::sync::Semaphore::new(0)),
            follow_up_release: Arc::new(tokio::sync::Semaphore::new(0)),
            input: Default::default(),
            fail_response: Default::default(),
        }
    }

    fn fixture(
        self: &Arc<Self>,
    ) -> Arc<crate::session::provider::test_support::EventFixtureProvider> {
        let capability = self.capability.clone();
        let descriptor = crate::session::provider::ProviderDescriptor {
            kind: crate::session::provider::ProviderId::new("test-boundary-steering")
                .expect("fixture ID is valid"),
            label: "Normalized boundary steering fixture".into(),
            capability: capability.clone(),
        };
        let initial_started = self.initial_started.clone();
        let initial_release = self.initial_release.clone();
        let follow_up_release = self.follow_up_release.clone();
        let input = self.input.clone();
        let fail_response = self.fail_response.clone();
        let native_steer = capability.native_steer;
        let provider = crate::session::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, sink, start, mut cancellation| {
                let initial_started = initial_started.clone();
                let initial_release = initial_release.clone();
                let follow_up_release = follow_up_release.clone();
                let input = input.clone();
                let fail_response = fail_response.clone();

                async move {
                    start.publish_started(0).await?;

                    let text = crate::session::provider::test_support::input_text(&request.input);
                    input.lock().unwrap().push(text.clone());
                    let follow_up = request.input.label() != "initial request";
                    let address = crate::session::provider::TurnAddress {
                        thread_id: request.scope.thread_id().clone(),
                        turn_id: request.scope.turn_id.clone(),
                        scope: request.scope.clone(),
                    };
                    sink.send_wait(crate::session::provider::test_support::activity(
                        ProviderEvent::Thread {
                            thread_id: request.scope.thread_id().clone(),
                            event: forge_provider_api::ThreadEvent::IdentityResolved(
                                "boundary-history"
                                    .to_owned()
                                    .try_into()
                                    .expect("fixture history is nonempty"),
                            ),
                        },
                    )?)
                    .await?;

                    let release = if follow_up {
                        &follow_up_release
                    } else {
                        initial_started.add_permits(1);
                        &initial_release
                    };
                    let interrupted = if *cancellation.borrow() {
                        true
                    } else {
                        tokio::select! {
                            released = crate::session::provider::test_support::wait_gate(release) => {
                                released?;
                                false
                            }
                            _ = cancellation.changed() => true,
                        }
                    };
                    let cancelled = interrupted
                        || (fail_response.load(Ordering::Acquire) && (follow_up || !native_steer));
                    let outcome = if cancelled {
                        forge_exchange::turn::TurnOutcome::Interrupted
                    } else {
                        for event in completed_message(
                            &address,
                            "handled-response",
                            crate::session::provider::TestMessageContent::Response,
                            format!("handled {text}"),
                        ) {
                            sink.send_wait(crate::session::provider::test_support::activity(
                                event,
                            )?)
                            .await?;
                        }
                        forge_exchange::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                        }
                    };
                    Ok(forge_provider_api::TurnResult::new(
                        outcome,
                        1,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture native coverage is valid"))
                }
            },
        );
        let follow_up_started = self.follow_up_started.clone();
        let follow_up_accept = self.follow_up_accept.clone();
        provider.with_pre_dispatch(move |request| {
            let follow_up_started = follow_up_started.clone();
            let follow_up_accept = follow_up_accept.clone();
            async move {
                if request.input.label() != "initial request" {
                    follow_up_started.add_permits(1);
                    crate::session::provider::test_support::wait_gate(&follow_up_accept).await?;
                }
                Ok(())
            }
        });
        let deferred = self.steering_deferred.clone();
        provider.with_steering(move |_request| {
            let deferred = deferred.clone();
            async move {
                deferred.add_permits(1);
                Err(crate::session::provider::ProviderError::InputNotConsumed(
                    None,
                ))
            }
        })
    }
}

async fn await_boundary_barrier(semaphore: &tokio::sync::Semaphore) -> Result<()> {
    semaphore.acquire().await?.forget();
    Ok(())
}

fn admit_steering(
    queue: &SessionInputQueue,
    id: &str,
    input: ProviderInput,
) -> Result<ProviderInput> {
    let message = InputMessage::queued(crate::session::input::InputDraft {
        id: InputId::new(id)?,
        text: input.text(),
        kind: crate::session::input::InputKind::User,
        attachments: Vec::new(),
        config: None,
        can_steer: true,
    });
    let update = queue.apply(InputOperation {
        id: format!("submit-{id}"),
        pause_revision: 0,
        after_pause: None,
        action: InputAction::Submit {
            message: Box::new(message),
        },
    })?;
    ensure!(
        update.error.is_none(),
        "steering admission failed: {:?}",
        update.error
    );
    let message = queue
        .snapshot()?
        .messages
        .into_iter()
        .find(|message| message.id.as_str() == id)
        .context("steer is missing from the queue")?;
    let claimed = queue
        .claim(id, message.revision, InputRoute::Steering)?
        .context("steer could not claim delivery")?;
    let prompt_id = claimed
        .message
        .prompt_id()
        .context("steer has no admitted prompt")?;
    Ok(input.with_prompt_id(Some(prompt_id)))
}

/// Exercise a receipt between its final relay and the session view. The provider fixture
/// cannot hold an already validated relay item until the successor owns the request.
#[tokio::test]
async fn settled_steering_receipt_preserves_the_successors_status() -> Result<()> {
    use super::super::SessionTimeline;
    use crate::session::phase::SessionPhase;
    use crate::session::provider::events::{AcceptedInput, QueueItem};
    use crate::session::{ExchangeOutcome, input::UserInputContent};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut state = fixture_state(workspace.path(), data.path());
    let mut original = crate::session::exchange::open_exchange::test_open_exchange(&mut state, "Count the bats", 1).await?;
    let turn = crate::history::test::allocate_fixture_turn(&state.store, &original, 2)?;
    original.start_turn(turn.clone(), 2)?;

    let input_id = "north-roost";
    let text = "Include the north roost";
    let input = admit_steering(
        &state.view.input,
        input_id,
        ProviderInput::from_user_text(text),
    )?;
    let receipt = state.submission_store.prepare_input(
        &state.provider_session_settings()?,
        input,
        Some(input_id.into()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id.clone(), turn.scope.clone())?;
    receipt.receipt_for_attempt()?.record_sending().await?;
    receipt.receipt_for_attempt()?.record_accepted().await?;
    let prepared = original.prepare_accepted_input(
        &turn.scope,
        input_id.into(),
        receipt.receipt_id().clone(),
        UserInputContent::user_text(text.into()),
        InputRoute::Steering,
        3,
    )?;
    crate::session::fixture::save_steer(
        &mut state.store,
        &original,
        &turn.scope,
        &receipt,
        &prepared,
        3,
    )?;
    original.apply_accepted_input(prepared);
    original.finish(ExchangeOutcome::Interrupted, 4)?;
    crate::history::test::close_exchange(&mut state.store, &original)?;
    let original_id = original.id.clone();
    crate::session::exchange::timeline_updates::update_live_exchange(&state, original)?;

    let successor = crate::session::exchange::open_exchange::test_open_exchange(&mut state, "Map the water sources", 5).await?;
    let published = crate::session::exchange::timeline_updates::update_live_exchange(&state, successor)?;
    assert!(matches!(
        published.status(),
        Some(SessionPhase::Working { .. })
    ));
    let revision = {
        let timeline = SessionTimeline::lock(&state.view.timeline)?;
        assert!(
            timeline
                .exchange(&original_id)
                .is_some_and(|exchange| exchange.is_finished())
        );
        timeline.revision()
    };

    let events = crate::session::provider_events::apply_session_event(&mut state, QueueItem::InputAccepted(AcceptedInput {
        scope: turn.scope,
        receipt: Arc::clone(&receipt),
        text: text.into(),
        route: InputRoute::Steering,
    }))?;
    assert!(*receipt.input_appended().borrow());
    assert!(events.is_empty());
    assert_eq!(
        SessionTimeline::lock(&state.view.timeline)?.revision(),
        revision
    );
    let saved = state
        .store
        .load_exchange(&original_id)?
        .context("original exchange")?;
    assert_eq!(
        saved.input_node(input_id).map(|input| input.text.as_str()),
        Some(text)
    );
    Ok(())
}

/// Keep a request to wrap up the old turn out of the transcript and the next turn.
#[tokio::test]
async fn goal_change_steering_expires_with_the_original_turn() -> Result<()> {
    use crate::session::provider::{ProviderError, events, submission::SubmissionPolicy};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut live = fixture_state(workspace.path(), data.path());
    let exchange = crate::session::exchange::open_exchange::test_open_exchange(&mut live, "Inspect the orchard", 1).await?;
    let turn = crate::history::test::allocate_fixture_turn(&live.store, &exchange, 2)?;
    let (sink, mut events) = events::channel(turn.scope.clone());
    let mut active = live.parent_input.activate(Some(sink))?;
    let target = live
        .parent_input
        .capture()
        .context("missing steering target")?;
    let text = "Finish the current row";
    let request =
        crate::session::provider_request::input_submission_request(&live, ProviderInput::from_user_text(text), PromptMode::Chat)?;
    for accepted in [false, true] {
        let submission = live
            .submission_store
            .prepare_input_request(&request, SubmissionPolicy::Transient(InputId::fresh()))?;
        let send = target.steer(submission.clone(), text.into());
        tokio::pin!(send);
        assert!(futures_util::poll!(send.as_mut()).is_pending());
        let command = active.receive().await.context("missing steer")?;
        let result = if accepted {
            submission
                .bind_steering_scope(submission.record()?.attempt_id.clone(), turn.scope.clone())?;
            submission.receipt_for_attempt()?.record_sending().await?;
            submission.receipt_for_attempt()?.record_accepted().await?;
            Ok(())
        } else {
            Err(ProviderError::InputNotConsumed(None).into())
        };
        assert!(
            command.settle_send(result)?.is_none(),
            "wrap-up was deferred"
        );
        if accepted {
            send.await?;
        } else {
            assert!(matches!(
                send.await,
                Err(ProviderError::InputNotConsumed(None))
            ));
        }
        assert!(
            events.try_next()?.is_none(),
            "wrap-up appeared as user input"
        );
    }
    Ok(())
}

/// A declined user steer stays prepared. A check can be accepted only on the next send.
#[tokio::test]
async fn deferred_check_steering_preserves_its_typed_input() -> Result<()> {
    assert_deferred_steering(ProviderInput::from_user_text("boundary correction")).await?;
    use forge_provider_api::forge::{CheckResult, CheckResultState, TurnKind};
    assert_deferred_steering(ProviderInput::kind(TurnKind::CheckResult {
        result: CheckResult {
            run_id: "boundary-check".into(),
            exchange_id: "fixture-owner".into(),
            state: CheckResultState::Failed,
            checks: Vec::new(),
        },
    }))
    .await
}

/// Retaining a cancelled request must release unsent commands and their durable attempts.
#[tokio::test]
async fn cancelled_terminal_releases_undispatched_steering_before_retention() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut live = fixture_state(repository.path(), data.path());
    let mut fixture = BoundarySteeringProvider::new();
    fixture.capability.native_steer = false;
    fixture.fail_response.store(true, Ordering::Release);
    let provider = Arc::new(fixture);
    live.set_provider_for_test(host_fixture_provider(
        &live.view.data_root,
        provider.fixture(),
    ));
    let lane = live.parent_input.clone();
    let catalog = live.provider_session_settings()?;
    live.turn_cancellation().arm();
    let input = admit_steering(
        &live.view.input,
        "cancelled-followup",
        ProviderInput::from_user_text("Retain café 東京"),
    )?;
    let submission =
        live.submission_store
            .prepare_input(&catalog, input, Some("cancelled-followup".into()))?;
    let mut running = tokio::spawn(async move {
        let result = crate::session::exchange::local::run_interaction(&mut live,
                "initial request".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into())),
            )
            .await;
        (live, result)
    });
    tokio::select! {
        started = await_boundary_barrier(&provider.initial_started) => started?,
        finished = &mut running => {
            let (_, result) = finished?;
            crate::error::bail!("request ended before initial native start: {result:?}");
        }
    }
    let target = lane
        .capture()
        .context("initial turn did not accept steering")?;
    let pending = target.steer(submission.clone(), "Retain café 東京".into());
    tokio::pin!(pending);
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    provider.initial_release.add_permits(1);
    let (_session_state, result) = running.await?;
    assert!(result.is_err());
    let rejected = pending.await.unwrap_err();
    assert!(
        matches!(rejected, crate::session::provider::ProviderError::Cancelled),
        "steering failed with {rejected}, request returned {result:?}"
    );
    assert_eq!(
        submission.record()?.send_state,
        crate::session::provider::submission::SubmissionStatus::Cancelled
    );
    assert_eq!(
        provider.input.lock().unwrap().as_slice(),
        ["initial request"]
    );
    Ok(())
}

async fn assert_deferred_steering(input: ProviderInput) -> Result<()> {
    async {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut live = fixture_state(repository.path(), data.path());
        let provider = Arc::new(BoundarySteeringProvider::new());
        live.set_provider_for_test(host_fixture_provider(
            &live.view.data_root,
            provider.fixture(),
        ));
        let lane = live.parent_input.clone();
        let catalog = live.provider_session_settings()?;
        let view = live.view();
        let history = crate::history::writer::HistoryWriter::for_root(data.path())?;
        let session_id = live.info.id.clone();
        let store = crate::history::HistoryStore::open(data.path())?;
        let submissions = crate::session::provider::submission::SubmissionStore::open(data.path())?;
        let mut running = tokio::spawn(async move {
            let result = crate::session::exchange::local::run_interaction(&mut live, "initial request".into(), PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into()))).await;
            (live, result)
        });
        tokio::select! {
            started = await_boundary_barrier(&provider.initial_started) => started?,
            finished = &mut running => {
                let (_, result) = finished?;
                crate::error::bail!("boundary request ended before initial native start: {result:?}");
            }
        }
        let mut input = input;
        {
            let check = input.turn().check_result().cloned();
            if let Some(mut result) = check {
                let exchange = store
                    .latest_exchange(&session_id)?
                    .context("check has no open exchange")?;
                result.exchange_id = exchange.id.clone();
                input = ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckResult { result });
                let pending = crate::history::pending_messages::PendingMessage::prepare(
                    "boundary-message".into(), session_id.clone(), &input,
                )?;
                history.lease()?.claim_pending(&view.input.pending, pending)?;
            } else {
                input = admit_steering(&view.input, "boundary-message", input)?;
            }
        }
        let label = input.text();
        let wire_input = crate::session::provider::test_support::input_text(input.turn());
        let ordinary = matches!(input.turn().kind(), forge_provider_api::forge::TurnKind::UserMessage { .. });
        let submission = submissions.prepare_input(&catalog, input, Some("boundary-message".into()))?;
        let target = lane.capture().context("initial turn did not accept steering")?;
        let mut steering = Box::pin(target.steer(submission.clone(), label));
        assert!(futures_util::poll!(steering.as_mut()).is_pending());
        tokio::select! {
            deferred = await_boundary_barrier(&provider.steering_deferred) => deferred?,
            settled = &mut steering => crate::error::bail!("steering settled before native deferral: {settled:?}"),
        }
        provider.initial_release.add_permits(1);
        if ordinary {
            let (_, result) = running.await?;
            result?;
            let error = steering.await.expect_err("ordinary steer was dispatched in the closing exchange");
            assert!(matches!(error, crate::session::provider::ProviderError::InputNotConsumed(None)));
            assert_eq!(submission.record()?.send_state, crate::session::provider::submission::SubmissionStatus::Prepared);
            assert_eq!(*provider.input.lock().unwrap(), ["initial request"]);
            return Ok(());
        }
        tokio::select! {
            prepared = await_boundary_barrier(&provider.follow_up_started) => prepared?,
            finished = &mut running => {
                let (_, result) = finished?;
                crate::error::bail!("request ended before the follow-up started: {result:?}");
            }
        }
        assert!(matches!(submission.record()?.send_state, crate::session::provider::submission::SubmissionStatus::Prepared));
        assert!(futures_util::poll!(steering.as_mut()).is_pending(),
            "the provider acknowledged the follow-up while the submission could still be queued again");
        provider.follow_up_accept.add_permits(1);
        steering.await?;
        assert!(matches!(submission.record()?.send_state, crate::session::provider::submission::SubmissionStatus::Accepted));
        assert!(!running.is_finished(), "steering acknowledgement waited for the full provider response");
        provider.follow_up_release.add_permits(1);
        let (live, result) = running.await?;
        result?;
        let exchanges = live.store.list_exchange(&live.info.id)?;
        let [exchange] = exchanges.as_slice() else {
            panic!("the follow-up opened a second exchange");
        };
        let [original, follow_up] = exchange.turn.as_slice() else {
            panic!("the check result did not resume the original exchange");
        };
        assert!(original.messages().iter().any(|message| message.text() == "handled initial request"));
        let answer = format!("handled {wire_input}");
        assert!(follow_up.messages().iter().any(|message| message.text() == answer));
        assert_eq!(*provider.input.lock().unwrap(), ["initial request".to_owned(), wire_input.clone()]);
        assert_eq!(exchange.response().unwrap().1.text(), answer);
        assert!(exchange.input_node("boundary-message").is_none());
        assert!(live.view.input.pending.get("boundary-message").is_none());
        Ok::<(), crate::error::HarnessError>(())
    }.await
}
