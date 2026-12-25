//! Exercise host input with independently controlled native starts, steering and results.
use super::*;
use crate::session::provider::ProviderRuntime;
use crate::error::{Context, Result};
use crate::history::{self, HistoryStore};
use crate::session::provider::submission::{Submission, SubmissionStatus, SubmissionStore};
use crate::session::provider::test_support::{EventFixtureProvider, ProviderTestSession};
use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
use forge_provider_api::{
    CoveredInput, NativeTurnStart, PromptRequest, ProviderOperationError, ProviderErrorKind,
    ProviderOperation, TurnResult,
};
use std::sync::atomic::AtomicUsize;

type Coverage = Arc<Mutex<Vec<CoveredInput>>>;

const ROOT_SESSION: &str = "garden-session";

/// Observe native work separately from its persisted acceptance receipt.
struct NativeCall {
    request: PromptRequest,
    start: NativeTurnStart,
    started: Arc<AtomicBool>,
    coverage: Coverage,
    finish: Option<oneshot::Sender<Result<TurnResult, ProviderError>>>,
}
impl NativeCall {
    /// Establish positive work on the exact host-admitted turn.
    async fn started(&self) -> Result<()> {
        self.start.publish_started(1).await?;
        self.started.store(true, Ordering::Release);
        Ok(())
    }
    /// Supply one immutable native outcome with exact accepted input attempts.
    fn finish(&mut self, outcome: TurnOutcome) -> Result<()> {
        let result = TurnResult::new(
            outcome,
            2,
            None,
            self.coverage.lock().unwrap().clone(),
            vec![],
            None,
        )?;
        self.finish
            .take()
            .context("native result was already supplied")?
            .send(Ok(result))
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "native worker no longer owns the result".to_owned(),
                )
            })
    }
}

/// Hold steering acceptance independently of the native turn's terminal result.
struct SteeringCall {
    reply: oneshot::Sender<Result<(), ProviderError>>,
}
impl SteeringCall {
    /// Resolve the actual steering operation after the test's independent native evidence.
    fn acknowledge(self, result: Result<(), ProviderError>) -> Result<()> {
        self.reply.send(result).map_err(|_| {
            crate::error::HarnessError::Rejected("steering waiter was collected".to_owned())
        })
    }
}

/// Retain real adapter and host threads while tests independently control native evidence.
struct Fixture {
    native: Arc<EventFixtureProvider>,
    registry: ProviderRuntime,
    store: Arc<SubmissionStore>,
    calls: mpsc::UnboundedReceiver<NativeCall>,
    steering: mpsc::UnboundedReceiver<SteeringCall>,
    prompt_count: Arc<AtomicUsize>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    directory: Arc<tempfile::TempDir>,
}
impl Fixture {
    /// Let the test control which native events arrive before Stop.
    fn new() -> Result<Self> {
        let directory = Arc::new(tempfile::tempdir()?);
        let trace = Arc::new(crate::trace::open(directory.path())?);
        let store = SubmissionStore::open(directory.path())?;
        let (calls_tx, calls) = mpsc::unbounded_channel();
        let (steer_tx, steering) = mpsc::unbounded_channel();
        type CoverageByScope =
            Arc<Mutex<HashMap<InvocationScope, (Coverage, tokio::sync::watch::Receiver<bool>)>>>;
        let coverage_by_scope: CoverageByScope = Arc::default();
        let coverage_for_prompt = coverage_by_scope.clone();
        let prompt_count = Arc::new(AtomicUsize::new(0));
        let sent = prompt_count.clone();
        let mut descriptor = forge_provider_fixtures::catalog().descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture identity missing")?,
        )?;
        descriptor.capability.native_steer = true;
        let native = EventFixtureProvider::new(
            descriptor,
            move |request, _, start, mut cancelled| {
                let sender = calls_tx.clone();
                let scopes = coverage_for_prompt.clone();
                let sent = sent.clone();
                async move {
                    sent.fetch_add(1, Ordering::SeqCst);
                    let coverage = Arc::new(Mutex::new(request.input_coverage()));
                    scopes
                        .lock()
                        .unwrap()
                        .insert(request.scope.clone(), (coverage.clone(), cancelled.clone()));
                    let started = Arc::new(AtomicBool::new(false));
                    let (finish, response) = oneshot::channel();
                    sender
                        .send(NativeCall {
                            request: request.clone(),
                            start,
                            started: started.clone(),
                            coverage: coverage.clone(),
                            finish: Some(finish),
                        })
                        .map_err(|_| ProviderError::Cancelled)?;
                    tokio::select! {
                        result = response => result.unwrap_or(Err(ProviderError::Cancelled)),
                        _ = cancelled.changed() => {
                            if !started.load(Ordering::Acquire) { return Err(ProviderError::Cancelled); }
                            Ok(TurnResult::new(TurnOutcome::Interrupted, 2, None, coverage.lock().unwrap().clone(), vec![], None).unwrap())
                        }
                    }
                }
            },
        );
        native.with_steering(move |request| {
            let sender = steer_tx.clone();
            let coverage = coverage_by_scope
                .lock()
                .unwrap()
                .get(&request.scope)
                .cloned();
            async move {
                let (_, mut cancelled) = coverage.ok_or(ProviderError::InputNotConsumed(None))?;
                let (reply, response) = oneshot::channel();
                sender
                    .send(SteeringCall { reply })
                    .map_err(|_| ProviderError::Cancelled)?;
                if *cancelled.borrow() {
                    return Err(ProviderError::Cancelled);
                }
                tokio::select! {
                    result = response => result.unwrap_or(Err(ProviderError::Cancelled)),
                    _ = cancelled.changed() => Err(ProviderError::Cancelled),
                }
            }
        });
        let session = ProviderTestSession::from_native_in(native.clone(), directory.clone())?;
        let registry = ProviderRuntime::new(session.provider_handle(), trace);
        Ok(Self {
            directory,
            native,
            registry,
            store,
            calls,
            steering,
            prompt_count,
        })
    }
    /// Start one turn and keep its event stream open while the provider runs.
    async fn run(
        &self,
        thread: &ThreadIdentity,
        exchange: &str,
    ) -> Result<(
        Arc<ThreadHandle>,
        InvocationScope,
        crate::session::provider::events::HarnessEventStream,
        JoinHandle<Result<NativeReady, ProviderError>>,
    )> {
        let exchange = format!("{}:{exchange}", thread.agent_id().as_str());
        let request = request(thread, self.directory.path());
        let scope = self.admit_indexed_exchange(thread, &exchange, &request)?;
        let engine = self.registry.open_thread(thread.session_id()).await?;
        let (sink, stream) = crate::session::provider::events::channel(scope.clone());
        let running = engine.clone();
        let store = self.store.clone();
        let prompt = ProviderPrompt::new(request);
        let task = tokio::spawn(async move { running.run_until_ready(prompt, sink, &store).await });
        Ok((engine, scope, stream, task))
    }

    fn admit_indexed_exchange(
        &self,
        thread: &ThreadIdentity,
        exchange: &str,
        request: &ProviderRequest,
    ) -> Result<InvocationScope> {
        let mut history = HistoryStore::open(self.directory.path())?;
        let session_id = thread.session_id().as_str();
        if history.load_session(session_id)?.is_none() {
            history.save_session(&history::test::session(session_id, &request.workspace))?;
        }
        let mut opened = history::test::running_exchange(exchange);
        opened.session_id = session_id.into();
        opened.agent_id = thread.agent_id().as_str().into();
        opened.ordinal = history.next_exchange_ordinal(session_id)?;
        history.save_allocated_exchange_opening(&mut opened, None, None)?;
        let exchange_id = opened.id;
        crate::session::fixture::allocate_turn(
            &mut history,
            request,
            forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture provider is unavailable")?
                .as_str(),
            exchange_id.into(),
            crate::clock::now_ms(),
        )
    }

    /// Collect original threads through the same shutdown sequence used by production callers.
    async fn close(self) -> Result<()> {
        self.registry.shutdown().await
    }
}

/// Match root and isolated Background ownership.
fn threads() -> [ThreadIdentity; 2] {
    [
        ThreadIdentity::root(ROOT_SESSION),
        ThreadIdentity::root(BACKGROUND_SESSION),
    ]
}
/// Use a steering input registered in the submission store.
fn steering(fixture: &Fixture, thread: &ThreadIdentity) -> Result<Arc<Submission>> {
    let catalog = crate::session::provider::ProviderSessionSettings {
        harness_session_id: thread.session_id().to_string(),
        workspace: fixture.directory.path().to_string_lossy().into_owned(),
        provider_session_id: None,
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
    };
    fixture.store.prepare_input(
        &catalog,
        ProviderInput::from_user_text("continue"),
        forge_provider_fixtures::catalog().nonselectable_id().unwrap(),
        None,
    )
}

/// Stop waiting for native dispatch when the runner has already rejected the attempt.
async fn native_request<Call, Output>(
    pending: &mut mpsc::UnboundedReceiver<Call>,
    running: &mut JoinHandle<Result<Output, ProviderError>>,
    boundary: &str,
) -> Result<Call> {
    tokio::select! {
        call = pending.recv() => call.context(format!("{boundary}: native adapter closed")),
        result = running => {
            result?.with_context(|| boundary.to_owned())?;
            crate::error::bail!("{boundary}: runner completed before native dispatch");
        }
    }
}

/// Await the start or final result after production intake has reduced it.
async fn boundary(
    stream: &mut crate::session::provider::events::HarnessEventStream,
    completed: bool,
) -> Result<()> {
    loop {
        let event = stream
            .recv()
            .await?
            .context("provider event stream ended before its final sequence")?;
        if let QueueItem::Event(HarnessEvent::Native {
            event: boxed_native_event,
            ..
        }) = event
            && let NativeEvent::Turn { event, .. } = boxed_native_event.as_ref()
        {
            match event {
                TurnEvent::Started(_) if !completed => return Ok(()),
                TurnEvent::Completed(_) if completed => return Ok(()),
                TurnEvent::Started(_)
                | TurnEvent::Completed(_)
                | TurnEvent::Error { .. }
                | TurnEvent::ModelResolved(_)
                | TurnEvent::Status(_)
                | TurnEvent::Usage(_)
                | TurnEvent::InstructionRead(_)
                | TurnEvent::TodosChanged => {}
            }
        }
    }
}
/// Supply a normal native result without claiming the host task has succeeded.
fn normal() -> TurnOutcome {
    TurnOutcome::Completed {
        stop_reason: TurnEndReason::Normal,
    }
}

#[tokio::test]
async fn forced_stop_releases_an_interrupt_waiting_for_a_late_event() -> Result<()> {
    let mut fixture = Fixture::new()?;
    let thread = ThreadIdentity::root(ROOT_SESSION);
    let (engine, scope, mut events, mut result) = fixture.run(&thread, "late-event").await?;
    let call = native_request(&mut fixture.calls, &mut result, "opening prompt").await?;
    call.started().await?;
    boundary(&mut events, false).await?;

    let interrupted = Arc::new(tokio::sync::Notify::new());
    let resume = Arc::new(tokio::sync::Notify::new());
    let entered = interrupted.clone();
    let release = resume.clone();
    fixture.native.with_interrupt_settlement(move |_| {
        let release = release.clone();
        entered.notify_one();
        async move {
            release.notified().await;
            Ok(())
        }
    });
    let writer = fixture.native.event_sink(&thread).await?;
    let running = engine.clone();
    let interrupt = tokio::spawn(async move { running.cancel_exchange(scope).await });
    interrupted.notified().await;
    engine.begin_forced_stop();
    engine.commands.closed().await;

    // The interrupt's watermark now includes an event the stopped thread cannot consume.
    writer.send_wait(forge_provider_api::AdapterActivity::Thread {
        thread_id: thread.thread_id(),
        event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(
            forge_provider_api::terminal::TerminalInventory::complete(Vec::new()),
        )),
    }).await?;
    resume.notify_one();
    let error = interrupt.await?.expect_err("the final event was never consumed");
    assert!(matches!(error, ProviderError::Execution(ref failure)
        if failure.kind() == forge_provider_api::lifecycle::ExecutionErrorKind::EventStreamClosed),
        "{error}");
    engine.close().await?;
    drop(result.await?);
    fixture.close().await
}

/// A failed close cannot prove the provider ignored an accepted prompt.
#[tokio::test]
async fn failed_thread_close_keeps_accepted_input_without_a_terminal_result() -> Result<()> {
    for thread in threads() {
        let mut fixture = Fixture::new()?;
        fixture.native.with_cleanup(|_| async {
            Err(
                ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                    .into(),
            )
        });
        let (_, _, _, mut result) = fixture.run(&thread, "accepted-without-proof").await?;
        let call = native_request(&mut fixture.calls, &mut result, "accepted prompt").await?;
        let submission = fixture
            .store
            .submission(call.request.submission_id.as_str())?;
        assert!(matches!(
            fixture.registry.fence(thread.session_id()).await,
            Err(ProviderError::Cleanup(_))
        ));
        assert!(result.await?.is_err());
        assert!(matches!(
            submission.record()?.send_state,
            SubmissionStatus::Accepted { .. }
        ));
        assert_eq!(fixture.prompt_count.load(Ordering::SeqCst), 1);
        drop(call);
        // Retrying cleanup must not resubmit the accepted prompt.
        fixture.native.with_cleanup(|_| async { Ok(()) });
        fixture.registry.fence(thread.session_id()).await?;
        fixture.close().await?;
    }
    Ok(())
}

/// A replacement wait can take the same native result after the original ownership is dropped.
#[tokio::test]
async fn dropped_waiter_and_ticket_release_the_native_result_for_another_wait() -> Result<()> {
    let mut fixture = Fixture::new()?;
    let thread = ThreadIdentity::root(ROOT_SESSION);
    let (engine, scope, mut events, mut result) = fixture.run(&thread, "garden").await?;
    let mut call = native_request(&mut fixture.calls, &mut result, "start garden plan").await?;
    call.started().await?;
    result.abort();
    assert!(matches!(result.await, Err(error) if error.is_cancelled()));

    call.finish(normal())?;
    boundary(&mut events, true).await?;
    let ready = engine.wait_ready(scope.clone()).await?;
    ready.outcome?;
    assert!(engine.wait_ready(scope.clone()).await.is_err());
    drop(ready.ticket);

    let ready = engine.wait_ready(scope).await?;
    ready.outcome?;
    ready.ticket.acknowledge().await?;
    ready.ticket.acknowledge().await?;
    fixture.close().await?;
    Ok(())
}

/// A result arriving before steering acknowledgment preserves rejection or an uncertain send.
#[tokio::test]
async fn turn_result_racing_steering_preserves_rejection_and_uncertain_send()
-> Result<()> {
    for uncertain in [false, true] {
        let mut fixture = Fixture::new()?;
        for thread in threads() {
            let (engine, scope, mut events, mut result) = fixture.run(&thread, "racing").await?;
            let mut call =
                native_request(&mut fixture.calls, &mut result, "racing prompt").await?;
            call.started().await?;
            let receipt = steering(&fixture, &thread)?;
            let submission = receipt.clone();
            let running = engine.clone();
            let selected = scope.clone();
            let mut steer = tokio::spawn(async move { running.steer(selected, submission, None).await });
            let pending =
                native_request(&mut fixture.steering, &mut steer, "steering send").await?;
            call.finish(normal())?;
            boundary(&mut events, true).await?;
            assert!(!result.is_finished());
            let failure =
                ProviderOperationError::new(ProviderOperation::TurnSteer, ProviderErrorKind::Rejected)
                    .at_phase(
                        if uncertain {
                            forge_provider_api::ProviderPhase::ReadingResult
                        } else {
                            forge_provider_api::ProviderPhase::Admission
                        },
                        if uncertain {
                            forge_provider_api::FailureDisposition::Uncertain
                        } else {
                            forge_provider_api::FailureDisposition::Unchanged
                        },
                    );
            pending.acknowledge(Err(failure.into()))?;
            assert!(steer.await?.is_err());
            if uncertain {
                assert!(result.await?.is_err());
                assert!(!engine.is_healthy().await);
            } else {
                let ready = result.await??;
                ready.outcome?;
                ready.ticket.acknowledge().await?;
                assert_eq!(receipt.record()?.send_state, SubmissionStatus::Prepared);
            }
        }
        fixture.close().await?;
    }
    Ok(())
}
