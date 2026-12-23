use super::super::{ExchangeAdmission, PromptMode, ProviderEvent, ProviderInput};
use super::test_support::{completed_message, fixture_state, repository};
use crate::error::{Context, Result, ensure};
use crate::session::input::{
    InputAction, InputMessage, InputOperation, InputRoute, SessionInputQueue,
};
use crate::session::provider::ScopeOwner;
use crate::session::provider::test_support::host_fixture_provider;
use std::sync::Arc;
use std::sync::atomic::Ordering;

struct BoundarySteeringProvider {
    capability: crate::session::provider::ProviderCapability,
    initial_started: Arc<tokio::sync::Semaphore>,
    initial_release: Arc<tokio::sync::Semaphore>,
    steering_deferred: Arc<tokio::sync::Semaphore>,
    continuation_started: Arc<tokio::sync::Semaphore>,
    continuation_accept: Arc<tokio::sync::Semaphore>,
    continuation_release: Arc<tokio::sync::Semaphore>,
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
            continuation_started: Arc::new(tokio::sync::Semaphore::new(0)),
            continuation_accept: Arc::new(tokio::sync::Semaphore::new(0)),
            continuation_release: Arc::new(tokio::sync::Semaphore::new(0)),
            input: Default::default(),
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
    let message = InputMessage::queued(crate::session::input::InputDraft {
        id: id.into(),
        text: input.text(),
        purpose: crate::session::input::InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: crate::session::input::InputIntent::Auto,
    });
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
    fn fixture(
        self: &Arc<Self>,
    ) -> Arc<crate::session::provider::test_support::EventFixtureProvider> {
        let mut capability = self.capability.clone();
        capability.integration.tracked_submission = true;
        capability.integration.local_acceptance = false;
        let descriptor = crate::session::provider::ProviderDescriptor {
            kind: crate::session::provider::ProviderId::new("test-boundary-steering")
                .expect("fixture ID is valid"),
            label: "Normalized boundary steering fixture".into(),
            capability: capability.clone(),
        };
        let initial_started = self.initial_started.clone();
        let initial_release = self.initial_release.clone();
        let continuation_release = self.continuation_release.clone();
        let input = self.input.clone();
        let fail_response = self.fail_response.clone();
        let native_steer = capability.native_steer;
        let provider = crate::session::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, sink, start, mut cancellation| {
                let initial_started = initial_started.clone();
                let initial_release = initial_release.clone();
                let continuation_release = continuation_release.clone();
                let input = input.clone();
                let fail_response = fail_response.clone();

                async move {
                    start.observed(0).await?;

                    let text = crate::session::provider::test_support::input_text(&request.input);
                    input.lock().unwrap().push(text.clone());
                    let continuation = request.input.label() != "initial request";
                    let address = crate::session::provider::TurnAddress {
                        thread_id: (request.scope.clone()).owner().thread_id(),
                        turn_id: (request.scope.clone()).turn_id().unwrap(),
                        scope: request.scope.clone(),
                    };
                    sink.send_wait(crate::session::provider::test_support::activity(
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
                            released = crate::session::provider::test_support::wait_gate(release) => {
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
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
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
        let continuation_started = self.continuation_started.clone();
        let continuation_accept = self.continuation_accept.clone();
        provider.with_pre_dispatch(move |request| {
            let continuation_started = continuation_started.clone();
            let continuation_accept = continuation_accept.clone();
            async move {
                if request.input.label() != "initial request" {
                    continuation_started.add_permits(1);
                    crate::session::provider::test_support::wait_gate(&continuation_accept).await?;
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

/// A declined user steer stays prepared. A check can be accepted only after the next dispatch.
#[tokio::test]
async fn deferred_check_steering_preserves_its_typed_input() -> Result<()> {
    assert_deferred_steering_delivery(ProviderInput::from_user_text("boundary correction")).await?;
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
    let mut session_state = fixture_state(repository.path(), data.path());
    let mut fixture = BoundarySteeringProvider::new();
    fixture.capability.native_steer = false;
    fixture.fail_response.store(true, Ordering::Release);
    let provider = Arc::new(fixture);
    session_state.set_provider_for_test(host_fixture_provider(
        &session_state.data_root,
        session_state.permission_coordinator.clone(),
        provider.fixture(),
    ));
    let lane = session_state.parent_input.clone();
    let catalog = session_state.provider_session_settings()?;
    session_state.turn_cancellation().arm();
    let input = admit_steering(
        &session_state.observer.input,
        "cancelled-followup",
        ProviderInput::from_user_text("Retain café 東京"),
    )?;
    let submission = session_state.submission_store.prepare_input(
        &catalog,
        input,
        session_state
            .provider_runtime
            .provider
            .descriptor()
            .kind
            .clone(),
        Some("cancelled-followup".into()),
    )?;
    let mut running = tokio::spawn(async move {
        let result = session_state
            .run_interaction(
                "initial request".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into())),
            )
            .await;
        (session_state, result)
    });
    tokio::select! {
        started = await_boundary_barrier(&provider.initial_started) => started?,
        finished = &mut running => {
            let (_, result) = finished?;
            crate::error::bail!("foreground ended before initial native start: {result:?}");
        }
    }
    let pending = lane.steer(crate::session::provider::SteeringInput::User {
        text: "Retain café 東京".into(),
        attachments: Vec::new(),
        submission: Some(submission.clone()),
    });
    tokio::pin!(pending);
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    provider.initial_release.add_permits(1);
    let (_session_state, result) = running.await?;
    assert!(result.is_err());
    let rejected = pending.await.unwrap_err();
    assert!(
        matches!(
            rejected.kind(),
            crate::error::HarnessError::ProviderError(provider_error)
                if matches!(provider_error.as_ref(), crate::session::provider::ProviderError::Cancelled)
        ),
        "steering failed with {}, foreground returned {result:?}",
        crate::session::state::display_error_chain(&rejected),
    );
    assert_eq!(
        submission.record()?.delivery,
        crate::session::provider::submission::SendAttemptState::Cancelled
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
        let mut session_state = fixture_state(repository.path(), data.path());
        let provider = Arc::new(BoundarySteeringProvider::new());
        session_state.set_provider_for_test(host_fixture_provider(
            &session_state.data_root,
            session_state.permission_coordinator.clone(),
            provider.fixture(),
        ));
        let provider_id = session_state.provider_runtime.provider.descriptor().kind.clone();
        let lane = session_state.parent_input.clone();
        let catalog = session_state.provider_session_settings()?;
        let observer = session_state.observer();
        let history = session_state.history_writer.clone();
        let session_id = session_state.session.id.clone();
        let store = crate::history::SqliteStore::open(data.path())?;
        let journal = crate::session::provider::submission::SubmissionStore::open(data.path())?;
        let mut running = tokio::spawn(async move {
            let result = session_state.run_interaction("initial request".into(), PromptMode::Chat,
                Some(ExchangeAdmission::chat("initial request".into()))).await;
            (session_state, result)
        });
        tokio::select! {
            started = await_boundary_barrier(&provider.initial_started) => started?,
            finished = &mut running => {
                let (_, result) = finished?;
                crate::error::bail!("boundary foreground ended before initial native start: {result:?}");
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
                let pending = crate::history::pending_messages::PendingMessage::prepare(
                    "boundary-message".into(), session_id.clone(), &input,
                )?;
                history.commit(|transaction| transaction.enqueue_pending(pending))?;
            } else {
                input = admit_steering(&observer.input, "boundary-message", input)?;
            }
        }
        let label = input.text();
        let wire_input = crate::session::provider::test_support::input_text(input.turn());
        let ordinary = matches!(input.turn().kind(), forge_provider_api::forge::TurnKind::UserMessage { .. });
        let submission = journal.prepare_input(&catalog, input, provider_id, Some("boundary-message".into()))?;
        let mut steering = Box::pin(lane.steer(crate::session::provider::SteeringInput::User {
            text: label, attachments: Vec::new(), submission: Some(submission.clone()),
        }));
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
            assert!(matches!(
                error.kind(),
                crate::error::HarnessError::ProviderError(provider_error)
                    if matches!(provider_error.as_ref(), crate::session::provider::ProviderError::InputNotConsumed(None))
            ));
            assert_eq!(submission.record()?.delivery, crate::session::provider::submission::SendAttemptState::Prepared);
            assert_eq!(*provider.input.lock().unwrap(), ["initial request"]);
            return Ok(());
        }
        tokio::select! {
            prepared = await_boundary_barrier(&provider.continuation_started) => prepared?,
            finished = &mut running => {
                let (_, result) = finished?;
                crate::error::bail!("foreground ended before continuation preparation: {result:?}");
            }
        }
        assert!(matches!(submission.record()?.delivery, crate::session::provider::submission::SendAttemptState::Prepared));
        assert!(futures_util::poll!(steering.as_mut()).is_pending(),
            "a continuation was acknowledged while its journal still allowed requeueing");
        provider.continuation_accept.add_permits(1);
        steering.await?;
        assert!(matches!(submission.record()?.delivery, crate::session::provider::submission::SendAttemptState::Accepted { .. }));
        assert!(!running.is_finished(), "steering acknowledgement waited for the full provider response");
        provider.continuation_release.add_permits(1);
        let (session_state, result) = running.await?;
        result?;
        let exchanges = session_state.store.list_exchange(&session_state.session.id)?;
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
        assert!(session_state.pending.get("boundary-message").is_none());
        Ok::<(), crate::error::HarnessError>(())
    }.await
}
