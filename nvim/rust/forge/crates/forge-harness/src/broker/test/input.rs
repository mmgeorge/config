use super::super::{
    ExchangeAdmission, ForegroundAction, ForegroundCollection, ForegroundJob, ForegroundSignal,
    NativeForegroundSignal, PromptMode, ProviderAttempt, ProviderCompletion, ProviderError,
    ProviderEvent, ProviderInput, Request, TurnTransaction, publication,
};
use super::test_support::{completed_message, planning_question_broker, repository};
use crate::input::{InputAction, InputMessage, InputOperation, InputRoute, SessionInputQueue};
use crate::provider::ScopeOwner;
use crate::provider::test_support::host_fixture_provider;
use anyhow::{Context, Result, ensure};
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Keep the next user steer queued while the first still owns native publication.
#[tokio::test]
async fn foreground_steers_wait_for_prior_publication() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.checkpoint = None;
    broker.turn_cancellation.arm();
    let mut staged = broker.stage_foreground_interaction(
        "initial",
        PromptMode::Chat,
        Some(&ExchangeAdmission::chat("initial".into())),
        ProviderInput::from_user_text("initial"),
    )?;
    broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
    let engine = broker
        .execution_registry()
        .owner(crate::provider::ThreadOwner::root(&broker.session.id))
        .await?;
    let mut transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;
    transaction.scan_enabled = false;
    transaction.question_enabled = false;
    transaction.agent_command_active = true;
    transaction.execution_open = false;
    let first = broker.parent_input.steer("first".into());
    let next = broker.parent_input.steer("next".into());
    tokio::pin!(first, next);
    assert!(futures_util::poll!(first.as_mut()).is_pending());
    assert!(futures_util::poll!(next.as_mut()).is_pending());

    let ForegroundSignal::UserInput(input) = transaction.next().await? else {
        anyhow::bail!("the owner did not admit the first steer");
    };
    assert_eq!(input.input.text(), "first");
    let ForegroundAction::Effect(ForegroundJob::UserSteering { flight, .. }) =
        broker.prepare_foreground_input(&mut transaction, input)
    else {
        anyhow::bail!("the provider did not schedule native steering");
    };
    assert!(futures_util::poll!(std::pin::pin!(transaction.next())).is_pending());
    flight.publication.as_ref().unwrap().notify_one();
    let ForegroundSignal::UserInput(input) = transaction.next().await? else {
        anyhow::bail!("the owner did not release the next steer");
    };
    assert_eq!(input.input.text(), "next");
    assert!(!transaction.steering.pending_deliveries.is_empty());
    drop(flight);
    Ok(())
}

/// Reject new steering as soon as the owner reads native completion, before checkpoint settlement.
#[tokio::test]
async fn native_ready_closes_foreground_steering_admission() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.checkpoint = None;
    broker.turn_cancellation.arm();
    let mut staged = broker.stage_foreground_interaction(
        "finish",
        PromptMode::Chat,
        Some(&ExchangeAdmission::chat("finish".into())),
        ProviderInput::from_user_text("finish"),
    )?;
    broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
    let engine = broker
        .execution_registry()
        .owner(crate::provider::ThreadOwner::root(&broker.session.id))
        .await?;
    let mut transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;
    transaction.scan_enabled = false;
    transaction.question_enabled = false;
    transaction.agent_command_active = true;
    transaction.execution_open = false;
    transaction.native.pending_submission = Some(Box::pin(async {
        Ok(ProviderAttempt::Ready(Box::new(Ok(
            ProviderCompletion::default(),
        ))))
    }));
    assert!(transaction.accepts_steering());
    transaction.native.authorize_submission();
    async {
        loop {
            if matches!(
                transaction.next().await?,
                ForegroundSignal::Native(NativeForegroundSignal::NativeReady(_))
            ) {
                break Ok::<(), anyhow::Error>(());
            }
        }
    }
    .await?;
    assert!(!transaction.accepts_steering());
    // A result owned by a steering effect must settle before terminal evidence is re-exposed.
    let flight = transaction.steering.pending_deliveries.retain();
    transaction.pending_native_ready = Some(Ok(ProviderCompletion::default()));
    assert!(futures_util::FutureExt::now_or_never(transaction.next()).is_none());
    drop(flight);
    assert!(matches!(
        transaction.next().await?,
        ForegroundSignal::Native(NativeForegroundSignal::NativeReady(_))
    ));
    transaction.acknowledge_native_result();
    transaction.collection = Some(ForegroundCollection::Restart);
    let (sink, _stream) = publication::channel();
    let TurnTransaction::Admitting(admission) = broker.begin_foreground_dispatch(
        Request {
            id: 9,
            method: "session.active.prompt.submit".into(),
            params: json!({"text":"finish"}),
        },
        sink,
    )?
    else {
        unreachable!()
    };
    let mut dispatch = TurnTransaction::Running {
        transaction: Box::new(transaction),
        admission,
    };
    assert!(matches!(
        broker.step_foreground(
            &mut dispatch,
            ForegroundSignal::EffectFailed(
                ProviderError::PreparationFailed(Box::new(ProviderError::Cancelled)).into(),
            )
        )?,
        ForegroundAction::Wait
    ));
    let TurnTransaction::Running { transaction, .. } = &dispatch else {
        unreachable!()
    };
    assert!(!transaction.failure_cleanup_active);
    assert!(matches!(
        transaction.pending_native_ready,
        Some(Err(ProviderError::Cancelled))
    ));
    let _quiescence = broker.agent_coordinator.begin_quiescence();
    broker.step_foreground(
        &mut dispatch,
        ForegroundSignal::Native(NativeForegroundSignal::NativeReady(ProviderAttempt::Ready(
            Box::new(Ok(ProviderCompletion::default())),
        ))),
    )?;
    assert!(matches!(dispatch, TurnTransaction::Finalizing { .. }));
    Ok(())
}

struct BoundarySteeringProvider {
    capability: crate::provider::ProviderCapability,
    initial_started: Arc<tokio::sync::Semaphore>,
    initial_release: Arc<tokio::sync::Semaphore>,
    steering_deferred: Arc<tokio::sync::Semaphore>,
    continuation_started: Arc<tokio::sync::Semaphore>,
    continuation_accept: Arc<tokio::sync::Semaphore>,
    continuation_release: Arc<tokio::sync::Semaphore>,
    input: Arc<std::sync::Mutex<Vec<String>>>,
    steered: Arc<std::sync::Mutex<Vec<forge_provider_api::CoveredInput>>>,
    fail_response: Arc<std::sync::atomic::AtomicBool>,
}

impl BoundarySteeringProvider {
    fn new() -> Self {
        Self {
            capability: crate::provider::test_support::fixture_capability(),
            initial_started: Arc::new(tokio::sync::Semaphore::new(0)),
            initial_release: Arc::new(tokio::sync::Semaphore::new(0)),
            steering_deferred: Arc::new(tokio::sync::Semaphore::new(0)),
            continuation_started: Arc::new(tokio::sync::Semaphore::new(0)),
            continuation_accept: Arc::new(tokio::sync::Semaphore::new(0)),
            continuation_release: Arc::new(tokio::sync::Semaphore::new(0)),
            input: Default::default(),
            steered: Default::default(),
            fail_response: Default::default(),
        }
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
    let message: InputMessage =
        serde_json::from_value(json!({"id": id, "text": input.text(), "intent": "auto"}))?;
    let update = queue.apply(InputOperation {
        id: format!("submit-{id}"),
        control_revision: 0,
        after_control: None,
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
        .find(|message| message.id == id)
        .context("steer is missing from the queue")?;
    let claimed = queue
        .claim(id, message.revision, InputRoute::Steering)?
        .context("steer could not claim delivery")?;
    let prompt_id = claimed
        .message
        .prompt_id()
        .context("steer has no admitted prompt")?;
    Ok(input.with_authored_prompt_id(Some(prompt_id)))
}

impl BoundarySteeringProvider {
    fn fixture(self: &Arc<Self>) -> Arc<crate::provider::test_support::EventFixtureProvider> {
        let mut capability = self.capability.clone();
        capability.integration.tracked_submission = true;
        capability.integration.local_acceptance = false;
        let descriptor = crate::provider::ProviderDescriptor {
            kind: crate::provider::ProviderId::new("test-boundary-steering")
                .expect("fixture ID is valid"),
            label: "Normalized boundary steering fixture".into(),
            capability: capability.clone(),
        };
        let initial_started = self.initial_started.clone();
        let initial_release = self.initial_release.clone();
        let continuation_release = self.continuation_release.clone();
        let input = self.input.clone();
        let steered = self.steered.clone();
        let fail_response = self.fail_response.clone();
        let native_steer = capability.native_steer;
        let provider = crate::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, sink, start, mut cancellation| {
                let initial_started = initial_started.clone();
                let initial_release = initial_release.clone();
                let continuation_release = continuation_release.clone();
                let input = input.clone();
                let steered = steered.clone();
                let fail_response = fail_response.clone();

                async move {
                    start.observed(0).await?;

                    let text = crate::provider::test_support::input_text(&request.input);
                    input.lock().unwrap().push(text.clone());
                    let continuation = request.input.label() != "initial request";
                    let address = crate::provider::TurnAddress {
                        thread_id: (request.scope.clone()).owner().thread_id(),
                        turn_id: (request.scope.clone()).turn_id().unwrap(),
                        scope: request.scope.clone(),
                    };
                    sink.send_wait(crate::provider::test_support::activity(
                        ProviderEvent::Thread {
                            thread_id: (request.scope.clone()).owner().thread_id(),
                            event: forge_provider_api::ThreadEvent::IdentityResolved(
                                "boundary-history"
                                    .to_owned()
                                    .try_into()
                                    .expect("fixture history is nonempty"),
                            ),
                        },
                    )?)
                    .await?;

                    let release = if continuation {
                        &continuation_release
                    } else {
                        initial_started.add_permits(1);
                        &initial_release
                    };
                    let interrupted = if *cancellation.borrow() {
                        true
                    } else {
                        tokio::select! {
                            released = crate::provider::test_support::wait_gate(release) => {
                                released?;
                                false
                            }
                            _ = cancellation.changed() => true,
                        }
                    };
                    let cancelled = interrupted
                        || (fail_response.load(Ordering::Acquire)
                            && (continuation || !native_steer));
                    let outcome = if cancelled {
                        crate::turn::TurnOutcome::Interrupted
                    } else {
                        for event in completed_message(
                            &address,
                            "handled-response",
                            crate::provider::TestMessageContent::Response,
                            format!("handled {text}"),
                        ) {
                            sink.send_wait(crate::provider::test_support::activity(event)?)
                                .await?;
                        }
                        crate::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        }
                    };
                    let native_outcome = outcome;
                    let native_completed_at_ms = 1;

                    let mut coverage = request.input_coverage();
                    coverage.extend(steered.lock().unwrap().iter().cloned());
                    Ok(forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        coverage,
                        Vec::new(),
                        None,
                    )
                    .expect("fixture native coverage is valid"))
                }
            },
        );
        let continuation_started = self.continuation_started.clone();
        let continuation_accept = self.continuation_accept.clone();
        provider.with_pre_dispatch(move |request| {
            let continuation_started = continuation_started.clone();
            let continuation_accept = continuation_accept.clone();
            async move {
                if request.input.label() != "initial request" {
                    continuation_started.add_permits(1);
                    crate::provider::test_support::wait_gate(&continuation_accept).await?;
                }
                Ok(())
            }
        });
        let deferred = self.steering_deferred.clone();
        provider.with_steering(move |_request| {
            let deferred = deferred.clone();
            async move {
                deferred.add_permits(1);
                Err(crate::provider::ProviderError::NotConsumed)
            }
        })
    }
}
#[tokio::test]
async fn deferred_user_steer_opens_its_own_exchange_on_admission() -> Result<()> {
    assert_deferred_steering_delivery(ProviderInput::from_user_text("boundary correction")).await
}

/// A deferred check remains a structured result when the next native turn receives it.
#[tokio::test]
async fn deferred_check_steering_preserves_its_typed_input() -> Result<()> {
    use forge_provider_api::forge::{CheckResult, CheckResultState, TurnKind};
    assert_deferred_steering_delivery(ProviderInput::kind(TurnKind::CheckResult {
        result: CheckResult {
            run_id: "boundary-check".into(),
            exchange_id: "fixture-owner".into(),
            state: CheckResultState::Failed,
            complete: true,
            checks: Vec::new(),
        },
    }))
    .await
}

/// Retaining a cancelled foreground must release unsent commands and their durable attempts.
#[tokio::test]
async fn cancelled_terminal_releases_undispatched_steering_before_retention() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut fixture = BoundarySteeringProvider::new();
    fixture.capability.native_steer = false;
    fixture.fail_response.store(true, Ordering::Release);
    let provider = Arc::new(fixture);
    broker.provider = host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        provider.fixture(),
    );
    let lane = broker.parent_input.clone();
    let catalog = broker.provider_catalog_request()?;
    broker.turn_cancellation().arm();
    let input = admit_steering(
        &broker.observer.input,
        "cancelled-followup",
        ProviderInput::from_user_text("Retain café 東京"),
    )?;
    let submission = broker.submission_store.prepare_input(
        &catalog,
        input,
        broker.provider.descriptor().kind.clone(),
        Some("cancelled-followup".into()),
    )?;
    let mut running = tokio::spawn(async move {
        let result = broker
            .run_interaction(
                "initial request".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into())),
            )
            .await;
        (broker, result)
    });
    tokio::select! {
        started = await_boundary_barrier(&provider.initial_started) => started?,
        finished = &mut running => {
            let (_, result) = finished?;
            anyhow::bail!("foreground ended before initial native start: {result:?}");
        }
    }
    let pending = lane.steer(crate::provider::SteeringInput::User {
        text: "Retain café 東京".into(),
        attachments: Vec::new(),
        submission: Some(submission.clone()),
    });
    tokio::pin!(pending);
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    provider.initial_release.add_permits(1);
    let (_broker, result) = running.await?;
    assert!(result.is_err());
    let rejected = pending.await.unwrap_err();
    assert!(
        matches!(
            rejected.downcast_ref::<crate::provider::ProviderError>(),
            Some(crate::provider::ProviderError::Cancelled)
        ),
        "steering failed with {rejected:#}, foreground returned {result:?}",
    );
    assert_eq!(
        submission.record()?.delivery,
        crate::provider::submission::SendAttemptState::Cancelled
    );
    assert_eq!(
        provider.input.lock().unwrap().as_slice(),
        ["initial request"]
    );
    Ok(())
}

async fn assert_deferred_steering_delivery(input: ProviderInput) -> Result<()> {
    async {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let provider = Arc::new(BoundarySteeringProvider::new());
        broker.provider = host_fixture_provider(
            &broker.data_root,
            broker.permission_coordinator.clone(),
            broker.trace.clone(),
            provider.fixture(),
        );
        let provider_id = broker.provider.descriptor().kind.clone();
        let lane = broker.parent_input.clone();
        let catalog = broker.provider_catalog_request()?;
        let observer = broker.observer();
        let history = broker.history_writer.clone();
        let session_id = broker.session.id.clone();
        let store = crate::storage::SqliteStore::open(data.path())?;
        let journal = crate::provider::submission::SubmissionStore::open(data.path(), broker.trace.clone())?;
        let mut running = tokio::spawn(async move {
            let result = broker.run_interaction("initial request".into(), PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into()))).await;
            (broker, result)
        });
        tokio::select! {
            started = await_boundary_barrier(&provider.initial_started) => started?,
            finished = &mut running => {
                let (_, result) = finished?;
                anyhow::bail!("boundary foreground ended before initial native start: {result:?}");
            }
        }
        let mut input = input;
        {
            let check = input.turn().check_results().next().cloned();
            if let Some(mut result) = check {
                let exchange = store
                    .latest_exchange(&session_id)?
                    .context("check has no open exchange")?;
                result.exchange_id = exchange.id.clone();
                input = ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckResult { result });
                let pending = crate::storage::pending_messages::PendingMessage::prepare(
                    "boundary-message".into(), session_id.clone(), &input,
                )?;
                history.commit(|transaction| transaction.enqueue_pending(pending))?;
            } else {
                input = admit_steering(&observer.input, "boundary-message", input)?;
            }
        }
        let label = input.text();
        let wire_input = crate::provider::test_support::input_text(input.turn());
        let ordinary = matches!(input.turn().kind(), forge_provider_api::forge::TurnKind::UserMessage { .. });
        let submission = journal.prepare_input(&catalog, input, provider_id, Some("boundary-message".into()))?;
        let mut steering = Box::pin(lane.steer(crate::provider::SteeringInput::User {
            text: label.clone(), attachments: Vec::new(), submission: Some(submission.clone()),
        }));
        assert!(futures_util::poll!(steering.as_mut()).is_pending());
        tokio::select! {
            deferred = await_boundary_barrier(&provider.steering_deferred) => deferred?,
            settled = &mut steering => anyhow::bail!("steering settled before native deferral: {settled:?}"),
        }
        provider.initial_release.add_permits(1);
        if ordinary {
            let (mut broker, result) = running.await?;
            result?;
            let error = steering.await.expect_err("ordinary steer was dispatched in the closing exchange");
            assert!(matches!(error.downcast_ref::<crate::provider::ProviderError>(), Some(crate::provider::ProviderError::NotConsumed)));
            assert_eq!(submission.record()?.delivery, crate::provider::submission::SendAttemptState::Prepared);
            assert_eq!(*provider.input.lock().unwrap(), ["initial request"]);
            provider.continuation_accept.add_permits(1);
            provider.continuation_release.add_permits(1);
            broker.run_interaction(ProviderInput::from_user_text(label.clone()), PromptMode::Chat, Some(ExchangeAdmission::chat(label.clone()))).await?;
            let exchanges = broker.store.list_exchange(&broker.session.id)?;
            let [original, follow_up] = exchanges.as_slice() else {
                panic!("expected separate original and follow-up exchanges");
            };
            assert_ne!(original.id, follow_up.id);
            assert_eq!(original.turn.len(), 1);
            assert_eq!(follow_up.turn.len(), 1);
            assert_eq!(original.prompt, "initial request");
            assert_eq!(follow_up.prompt, label);
            assert_eq!(follow_up.response().unwrap().1.text(), format!("handled {wire_input}"));
            return Ok(());
        }
        tokio::select! {
            prepared = await_boundary_barrier(&provider.continuation_started) => prepared?,
            finished = &mut running => {
                let (_, result) = finished?;
                anyhow::bail!("foreground ended before continuation preparation: {result:?}");
            }
        }
        assert!(matches!(submission.record()?.delivery, crate::provider::submission::SendAttemptState::Prepared));
        assert!(futures_util::poll!(steering.as_mut()).is_pending(),
            "a continuation was acknowledged while its journal still allowed requeueing");
        provider.continuation_accept.add_permits(1);
        steering.await?;
        assert!(matches!(submission.record()?.delivery, crate::provider::submission::SendAttemptState::Accepted { .. }));
        assert!(!running.is_finished(), "steering acknowledgement waited for the full provider response");
        provider.continuation_release.add_permits(1);
        let (broker, result) = running.await?;
        result?;
        let exchanges = broker.store.list_exchange(&broker.session.id)?;
        let [exchange] = exchanges.as_slice() else {
            panic!("continuation created a second execution record");
        };
        let [original, continuation] = exchange.turn.as_slice() else {
            panic!("check delivery did not continue the original exchange");
        };
        assert!(original.messages().iter().any(|message| message.text() == "handled initial request"));
        let answer = format!("handled {wire_input}");
        assert!(continuation.messages().iter().any(|message| message.text() == answer));
        assert_eq!(*provider.input.lock().unwrap(), ["initial request".to_owned(), wire_input.clone()]);
        assert_eq!(exchange.response().unwrap().1.text(), answer);
        assert!(exchange.input_node("boundary-message").is_none());
        let history = crate::storage::test::raw_connection(data.path())?;
        assert!(crate::storage::pending_messages::load(&history, &broker.session.id, "boundary-message")?.is_none());
        Ok::<(), anyhow::Error>(())
    }.await
}

/// Publish the exchange's stopped clock before finalization captures its checkpoint.
///
/// The owner paused the exchange when native work ended but published nothing until the
/// exchange settled, after the final checkpoint. The presentation kept counting from the last
/// running snapshot meanwhile, so a heading that read `Thinking 5s` settled as `Thought 4s`.
#[tokio::test]
async fn finalization_publishes_the_stopped_clock_before_the_settled_exchange() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);

    // Once the turn observation commits, native readiness must only fence that saved prefix.
    {
        let history = broker.history_writer.connection()?;
        history.execute_batch(
            "CREATE TEMP TRIGGER reject_repeated_native_ready_save BEFORE UPDATE OF finished_at_ms ON main.turn
             WHEN OLD.finished_at_ms IS NOT NULL
             BEGIN SELECT RAISE(ABORT,'native readiness rewrote the committed turn finish'); END",
        )?;
    }
    let provider = Arc::new(BoundarySteeringProvider::new());
    broker.provider = host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        provider.fixture(),
    );
    let (sink, mut stream) = publication::channel();
    broker.event_sink = Some(sink);
    let snapshots = tokio::spawn(async move {
        let mut snapshots = Vec::new();
        let mut clock_pause = None;
        while let Ok(Some(update)) = stream.recv().await {
            let publication::SessionUpdate::DocumentChanged { patch } = update else {
                continue;
            };
            for operation in patch.operation {
                if matches!(
                    &operation,
                    crate::timeline::stream::TimelineOperation::ClockPaused { .. }
                ) {
                    clock_pause = Some(patch.revision);
                }
                if let crate::timeline::stream::TimelineOperation::Insert { entry, .. }
                | crate::timeline::stream::TimelineOperation::Replace { entry, .. }
                | crate::timeline::stream::TimelineOperation::ClockPaused { entry, .. } =
                    operation
                    && let crate::timeline::stream::EntryDetail::Exchange {
                        finished, activity, ..
                    } = entry.detail
                {
                    snapshots.push((finished, activity));
                }
            }
        }
        (snapshots, clock_pause)
    });
    let mut running = tokio::spawn(async move {
        let result = broker
            .run_interaction(
                "initial request".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into())),
            )
            .await;
        (broker, result)
    });
    tokio::select! {
        started = await_boundary_barrier(&provider.initial_started) => started?,
        finished = &mut running => {
            let (_, result) = finished?;
            anyhow::bail!("foreground ended before initial native start: {result:?}");
        }
    }
    provider.initial_release.add_permits(1);
    let (broker, result) = running.await?;
    let (response, events) = result?;
    let (close_revision, settled_ms) = {
        let id = response["exchange"]["id"]
            .as_str()
            .context("exchange response ID")?;
        let history = crate::storage::test::raw_connection(data.path())?;
        let mut statement = history.prepare(
            "SELECT turn.finished_at_ms, exchange.closed_at_ms
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND exchange.id = ?2",
        )?;
        let finishes: Vec<(i64, i64)> = statement
            .query_map(
                rusqlite::params![broker.session.id, id.parse::<i64>()?],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?
            .collect::<rusqlite::Result<_>>()?;
        let [(turn_finished, exchange_closed)] = finishes.as_slice() else {
            panic!("expected exactly one saved terminal turn: {finishes:?}");
        };
        assert!(turn_finished <= exchange_closed);
        let exchange = broker.store.load_exchange(id)?.context("closed exchange")?;
        let close = events
            .iter()
            .position(|event| event.event == "exchange_complete" && event.payload["id"] == id)
            .context("the settled exchange was published")?;
        assert_eq!(events[close].payload["state"], "complete");
        let revision = events[close + 1..]
            .iter()
            .find(|event| event.event == "document_changed")
            .and_then(|event| event.payload["revision"].as_u64())
            .context("the close published a document revision")?;
        (revision, exchange.duration_ms())
    };
    drop(broker);
    let (snapshots, clock_pause) = snapshots.await?;
    let clock_pause = clock_pause.context("finalization did not publish a clock update")?;
    assert!(
        clock_pause < close_revision,
        "the exchange closed before the clock pause"
    );
    let before = &snapshots;
    let (_, last) = before.last().expect("the running exchange was published");
    assert!(
        last.running_since_ms.is_none(),
        "the exchange settled before any publication showed its stopped clock: {:?}",
        before
            .iter()
            .map(|(_, activity)| activity)
            .collect::<Vec<_>>()
    );
    assert_eq!(last.elapsed_ms, settled_ms);
    assert!(
        before
            .iter()
            .all(|(_, activity)| activity.elapsed_ms <= settled_ms),
        "a publication carried more time than the settled exchange kept"
    );
    Ok(())
}

/// When the fixture reports the steered input's consumption relative to its acknowledgement.
#[derive(Clone, Copy, PartialEq)]
enum ConsumptionReport {
    /// The provider echoes the input once its response begins, after acknowledgement.
    AfterAcknowledgement,
    /// The provider finishes the original answer before reading the steer.
    AfterAnswer,
    /// The provider echoes the input before it acknowledges receipt.
    BeforeAcknowledgement,
    /// The provider covers the input in its terminal result without ever echoing it.
    Never,
}

/// Drive one steered foreground turn and return its prompt-bearing publications and record.
async fn steered_publications(
    report: ConsumptionReport,
) -> Result<(
    Vec<crate::exchange::ExchangeInput>,
    usize,
    crate::exchange::Exchange,
)> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.clock = Arc::new(super::AdvancingClock(std::sync::atomic::AtomicI64::new(
        100,
    )));
    let started = Arc::new(tokio::sync::Semaphore::new(0));
    let release = Arc::new(tokio::sync::Semaphore::new(0));
    let echo_now = Arc::new(tokio::sync::Semaphore::new(0));
    let echo_sent = Arc::new(tokio::sync::Semaphore::new(0));
    let steered = Arc::new(std::sync::Mutex::new(
        None::<forge_provider_api::CoveredInput>,
    ));
    let mut capability = crate::provider::test_support::fixture_capability();
    capability.integration.tracked_submission = true;
    capability.integration.local_acceptance = false;
    let descriptor = crate::provider::ProviderDescriptor {
        kind: crate::provider::ProviderId::new("test-consumption").expect("fixture ID is valid"),
        label: "Steering consumption fixture".into(),
        capability,
    };
    let echo = |address: &crate::provider::TurnAddress,
                item: &str,
                covered: &forge_provider_api::CoveredInput| {
        let start = forge_provider_api::UserMessageStart {
            text: "prefer the short form".into(),
            submission_id: Some(covered.submission_id().clone()),
        };
        [
            forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                start,
            )),
            forge_provider_api::ItemEvent::Completed(
                forge_provider_api::ItemCompletion::UserMessage(
                    forge_provider_api::MessageCompletion {
                        text: "prefer the short form".to_owned().into(),
                        outcome: forge_provider_api::MessageOutcome::Completed,
                    },
                ),
            ),
        ]
        .map(|event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: forge_provider_api::ItemId::new(item).expect("fixture item is nonempty"),
            event,
        })
    };
    let provider = crate::provider::test_support::EventFixtureProvider::new(descriptor, {
        let (started, release, echo_now, echo_sent, steered) = (
            started.clone(),
            release.clone(),
            echo_now.clone(),
            echo_sent.clone(),
            steered.clone(),
        );
        move |request, sink, start, _cancellation| {
            let (started, release, echo_now, echo_sent, steered) = (
                started.clone(),
                release.clone(),
                echo_now.clone(),
                echo_sent.clone(),
                steered.clone(),
            );
            async move {
                start.observed(0).await?;
                let address = crate::provider::test_support::address(&request.scope);
                started.add_permits(1);
                if report == ConsumptionReport::BeforeAcknowledgement {
                    crate::provider::test_support::wait_gate(&echo_now).await?;
                    let covered = steered.lock().unwrap().clone().expect("steered input");
                    for event in echo(&address, "early-echo", &covered) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                    echo_sent.add_permits(1);
                }
                crate::provider::test_support::wait_gate(&release).await?;
                let covered = steered.lock().unwrap().clone().expect("steered input");
                if report == ConsumptionReport::AfterAnswer {
                    for event in completed_message(
                        &address,
                        "first-response",
                        crate::provider::TestMessageContent::Response,
                        "Original answer",
                    ) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                }
                if matches!(
                    report,
                    ConsumptionReport::AfterAcknowledgement | ConsumptionReport::AfterAnswer
                ) {
                    for event in echo(&address, "echo", &covered) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                }
                for event in completed_message(
                    &address,
                    "response",
                    crate::provider::TestMessageContent::Response,
                    "Short form",
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                if matches!(
                    report,
                    ConsumptionReport::AfterAcknowledgement | ConsumptionReport::AfterAnswer
                ) {
                    for event in echo(&address, "echo-again", &covered) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                }
                let mut coverage = request.input_coverage();
                coverage.push(covered);
                Ok(forge_provider_api::TurnResult::new(
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    1,
                    None,
                    coverage,
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        }
    });
    let provider = provider.with_steering({
        let (steered, echo_now, echo_sent) = (steered.clone(), echo_now.clone(), echo_sent.clone());
        move |request| {
            let (steered, echo_now, echo_sent) =
                (steered.clone(), echo_now.clone(), echo_sent.clone());
            async move {
                let receipt = request.delivery.receipt().expect("journaled steering");
                *steered.lock().unwrap() = Some(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
                if report == ConsumptionReport::BeforeAcknowledgement {
                    echo_now.add_permits(1);
                    crate::provider::test_support::wait_gate(&echo_sent).await?;
                }
                Ok(())
            }
        }
    });
    broker.provider = host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        provider,
    );
    let provider_id = broker.provider.descriptor().kind.clone();
    let lane = broker.parent_input.clone();
    let catalog = broker.provider_catalog_request()?;
    let observer = broker.observer();

    let journal =
        crate::provider::submission::SubmissionStore::open(data.path(), broker.trace.clone())?;
    let (sink, mut stream) = publication::channel();
    broker.event_sink = Some(sink);
    let collected = tokio::spawn(async move {
        let mut prompts = Vec::new();
        let mut acknowledgements = 0;
        while let Ok(Some(update)) = stream.recv().await {
            if let publication::SessionUpdate::Timeline {
                update: publication::TimelineUpdate::Node { prompt },
            } = update
            {
                match prompt {
                    Some(prompt) => prompts.push(*prompt),
                    None => acknowledgements += 1,
                }
            }
        }
        (prompts, acknowledgements)
    });
    let mut running = tokio::spawn(async move {
        let result = broker
            .run_interaction(
                "initial request".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into())),
            )
            .await;
        broker.event_sink = None;
        (broker, result)
    });
    tokio::select! {
        started = await_boundary_barrier(&started) => started?,
        finished = &mut running => {
            let (_, result) = finished?;
            anyhow::bail!("foreground ended before initial native start: {result:?}");
        }
    }
    let input = admit_steering(
        &observer.input,
        "steer-message",
        ProviderInput::from_user_text("prefer the short form"),
    )?;
    let submission =
        journal.prepare_input(&catalog, input, provider_id, Some("steer-message".into()))?;
    let native_receipt = submission.receipt_id().as_str().to_owned();
    lane.steer(crate::provider::SteeringInput::User {
        text: "prefer the short form".into(),
        attachments: Vec::new(),
        submission: Some(submission),
    })
    .await?;
    release.add_permits(1);
    let (broker, result) = running.await?;
    result?;
    if report == ConsumptionReport::AfterAnswer {
        let connection = crate::storage::test::raw_connection(data.path())?;
        assert!(
            crate::storage::pending_messages::load(
                &connection,
                &broker.session.id,
                "steer-message"
            )?
            .is_none()
        );
        let reader = crate::storage::inspection::SessionReader::open(data.path())?;
        let mut history = Vec::new();
        reader.exchanges(&broker.session, |section| {
            history.push((section.id().into_owned(), section.prompt().to_owned()));
            Ok(())
        })?;
        assert_eq!(
            history
                .iter()
                .map(|(_, text)| text.as_str())
                .collect::<Vec<_>>(),
            ["initial request"]
        );
        let exchange = reader.exchange(&broker.session.id, &history[0].0)?;
        let (receipt, exchange_id, turn_id, displayed_at_ms): (String, i64, i64, i64) = connection
            .query_row(
                "SELECT submission_id, exchange_id, turn_id, display_at_ms FROM steer
             WHERE session_id = ?1 AND input_id = 'steer-message'",
                [&broker.session.id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )?;
        assert_eq!(receipt, native_receipt);
        assert_eq!(exchange_id.to_string(), exchange.id);
        assert_eq!(
            turn_id.to_string(),
            exchange.turn[0].provider().scope.turn_id.as_str()
        );
        assert_eq!(&exchange.prompt, &history[0].1);
        let answers = exchange
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .filter(|message| message.kind() == crate::turn::MessageKind::Assistant)
            .collect::<Vec<_>>();
        assert_eq!(
            answers
                .iter()
                .map(|message| message.text())
                .collect::<Vec<_>>(),
            ["Original answer", "Short form"]
        );
        assert!(answers[0].opened_at_ms() < displayed_at_ms);
        assert!(displayed_at_ms < answers[1].opened_at_ms());
        assert_eq!(exchange.response().unwrap().1.text(), "Short form");
    }
    let exchange = broker
        .store
        .list_exchange(&broker.session.id)?
        .pop()
        .expect("steered exchange");
    drop(broker);
    let (prompts, acknowledgements) = collected.await?;
    Ok((prompts, acknowledgements, exchange))
}

/// Report the consumption state of the steered input and whether its row precedes the response.
fn steered_row(exchange: &crate::exchange::Exchange) -> (crate::exchange::InputConsumption, bool) {
    let position = |matches: &dyn Fn(&crate::exchange::ExchangeNode) -> bool| {
        exchange.node_list.iter().position(matches)
    };
    let row = position(&|node| {
        matches!(node, crate::exchange::ExchangeNode::ExchangeInput { prompt } if prompt.id == "steer-message")
    })
    .expect("steered input row");
    let response = position(&|node| {
        matches!(node, crate::exchange::ExchangeNode::TurnContent { .. })
            && exchange.displays_node(node)
    })
    .expect("response node");
    let crate::exchange::ExchangeNode::ExchangeInput { prompt } = &exchange.node_list[row] else {
        unreachable!("position matched an input");
    };
    (prompt.consumption.clone(), row < response)
}

/// The echo publishes the consumed prompt once; acknowledgement alone publishes no prompt.
#[tokio::test]
async fn steering_consumption_publishes_its_prompt_once() -> Result<()> {
    let (prompts, acknowledgements, exchange) =
        steered_publications(ConsumptionReport::AfterAcknowledgement).await?;
    assert_eq!(acknowledgements, 1);
    assert_eq!(prompts.len(), 1, "{prompts:?}");
    assert_eq!(prompts[0].id, "steer-message");
    assert!(prompts[0].consumption.is_consumed());
    assert_eq!(
        steered_row(&exchange),
        (crate::exchange::InputConsumption::Consumed, true)
    );
    Ok(())
}

/// Keep a steer consumed after an answer in the exchange that owns its turn.
#[tokio::test]
async fn steering_consumed_after_an_answer_keeps_its_exchange() -> Result<()> {
    let (prompts, _, exchange) = steered_publications(ConsumptionReport::AfterAnswer).await?;
    assert_eq!(prompts.len(), 1);
    assert_eq!(exchange.turn.len(), 1);
    assert_eq!(exchange.response().unwrap().1.text(), "Short form");
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(&exchange),
        &forge_buffer::width::WidthProfile::default(),
        100,
        false,
        &std::collections::HashMap::new(),
        &std::collections::HashMap::new(),
        &mut crate::buffer::identity::DisplayRegistry::default(),
    )?;
    let ids = projected
        .entry
        .block
        .iter()
        .map(|block| block.id.0.as_str())
        .collect::<Vec<_>>();
    assert_eq!(
        ids.iter().filter(|id| id.ends_with(":summary")).count(),
        1,
        "{ids:?}"
    );
    let opening_id = format!("{}:prompt", exchange.id);
    assert!(ids.contains(&opening_id.as_str()));
    assert!(ids.iter().all(|id| !id.contains(":follow-up:")));
    let prompt_owners = projected
        .entry
        .block
        .iter()
        .filter(|block| block.id.0.ends_with(":prompt"))
        .map(|block| block.metadata.transcript_exchange.as_deref())
        .collect::<Vec<_>>();
    assert!(!prompt_owners.is_empty());
    assert!(
        prompt_owners
            .iter()
            .all(|owner| *owner == Some(exchange.id.as_str()))
    );
    Ok(())
}

/// A report that precedes acknowledgement publishes the prompt when acknowledgement adopts it.
#[tokio::test]
async fn early_consumption_publishes_its_prompt_at_acknowledgement() -> Result<()> {
    let (prompts, _, exchange) =
        steered_publications(ConsumptionReport::BeforeAcknowledgement).await?;
    assert_eq!(prompts.len(), 1, "{prompts:?}");
    assert!(prompts[0].consumption.is_consumed());
    assert_eq!(
        steered_row(&exchange),
        (crate::exchange::InputConsumption::Consumed, true)
    );
    Ok(())
}

/// Keep accepted steering in history when native coverage arrives without a live echo.
#[tokio::test]
async fn covered_steering_without_report_retains_accepted_input_without_live_echo() -> Result<()> {
    let (prompts, acknowledgements, exchange) =
        steered_publications(ConsumptionReport::Never).await?;
    assert_eq!(acknowledgements, 1);
    assert!(prompts.is_empty(), "{prompts:?}");
    assert_eq!(
        steered_row(&exchange).0,
        crate::exchange::InputConsumption::Consumed
    );
    Ok(())
}
