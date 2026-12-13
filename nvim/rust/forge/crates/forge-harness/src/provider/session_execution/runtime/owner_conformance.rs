//! Exercise real host intake with independently controlled native start, delivery, and completion.
use super::*;
use crate::provider::submission::{SendAttemptState, SubmissionStore};
use crate::provider::test_support::{EventFixtureProvider, ProviderTestSession};
use crate::provider::{PromptMode, ProviderInput, SteeringInput};
use crate::session::SessionStore;
use crate::storage::{self, SqliteStore};
use anyhow::{Context, Result};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, CoveredInput, NativeTurnStart, PromptRequest,
    ProviderFailure, ProviderFailureKind, ProviderOperation, TurnResult,
};
use std::sync::atomic::AtomicUsize;

type Coverage = Arc<Mutex<Vec<CoveredInput>>>;

const ROOT_SESSION: &str = "conversation";
const CHILD_SESSION: &str = "managed-child";
const BACKGROUND_SESSION: &str = "background-session";

/// Control actual native work independently of its already persisted acceptance receipt.
struct NativeCall {
    request: PromptRequest,
    writer: AdapterActivityWriter,
    start: NativeTurnStart,
    started: Arc<AtomicBool>,
    coverage: Coverage,
    finish: Option<oneshot::Sender<Result<TurnResult, ProviderError>>>,
}
impl NativeCall {
    /// Establish positive work on the exact host-admitted turn.
    async fn started(&self) -> Result<()> {
        self.start.observed(1).await?;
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
            .map_err(|_| anyhow::anyhow!("native worker no longer owns the result"))
    }
}

/// Hold steering acceptance independently of the native turn's terminal result.
struct SteeringCall {
    reply: oneshot::Sender<Result<(), ProviderError>>,
}
impl SteeringCall {
    /// Resolve the actual steering operation after the test's independent native evidence.
    fn acknowledge(self, result: Result<(), ProviderError>) -> Result<()> {
        self.reply
            .send(result)
            .map_err(|_| anyhow::anyhow!("steering waiter was collected"))
    }
}

/// Retain real adapter and host owners while tests independently control native evidence.
struct Fixture {
    native: Arc<EventFixtureProvider>,
    session: ProviderTestSession,
    registry: SessionExecutionRegistry,
    store: Arc<SubmissionStore>,
    calls: mpsc::UnboundedReceiver<NativeCall>,
    steering: mpsc::UnboundedReceiver<SteeringCall>,
    dispatch_count: Arc<AtomicUsize>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    directory: Arc<tempfile::TempDir>,
}
impl Fixture {
    /// Create the production bridge and retained runner with explicit native controls.
    fn new() -> Result<Self> {
        let directory = Arc::new(tempfile::tempdir()?);
        let trace = Arc::new(crate::trace::open(directory.path())?);
        let store = SubmissionStore::open(directory.path(), trace.clone())?;
        let (calls_tx, calls) = mpsc::unbounded_channel();
        let (steer_tx, steering) = mpsc::unbounded_channel();
        type CoverageByScope =
            Arc<Mutex<HashMap<InvocationScope, (Coverage, tokio::sync::watch::Receiver<bool>)>>>;
        let coverage_by_scope: CoverageByScope = Arc::default();
        let coverage_for_prompt = coverage_by_scope.clone();
        let dispatch_count = Arc::new(AtomicUsize::new(0));
        let dispatches = dispatch_count.clone();
        let mut descriptor = forge_provider_fixtures::catalog().descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture identity missing")?,
        )?;
        descriptor.capability.native_steer = true;
        let native = EventFixtureProvider::new(
            descriptor,
            move |request, writer, start, mut cancelled| {
                let sender = calls_tx.clone();
                let scopes = coverage_for_prompt.clone();
                let dispatches = dispatches.clone();
                async move {
                    dispatches.fetch_add(1, Ordering::SeqCst);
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
                            writer,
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
                let (_, mut cancelled) = coverage.ok_or(ProviderError::NotConsumed)?;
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
        let registry = SessionExecutionRegistry::new(session.provider_handle(), trace);
        Ok(Self {
            directory,
            native,
            session,
            registry,
            store,
            calls,
            steering,
            dispatch_count,
        })
    }
    /// Dispatch an explicit original request and keep its publication stream independently owned.
    async fn run(
        &self,
        owner: &ThreadOwner,
        exchange: &str,
    ) -> Result<(
        Arc<SessionExecution>,
        InvocationScope,
        crate::provider::events::HarnessEventStream,
        JoinHandle<Result<NativeReady, ProviderError>>,
    )> {
        let exchange = format!("{}:{exchange}", owner.agent_id().as_str());
        let request = request(owner, self.directory.path());
        let scope = self.admit_indexed_exchange(owner, &exchange, &request)?;
        let engine = self.registry.owner(owner.clone()).await?;
        let (sink, stream) = crate::provider::events::channel(scope.clone());
        let running = engine.clone();
        let store = self.store.clone();
        let task =
            tokio::spawn(async move { running.run_until_ready(request, sink, &store).await });
        Ok((engine, scope, stream, task))
    }

    fn admit_indexed_exchange(
        &self,
        owner: &ThreadOwner,
        exchange: &str,
        request: &ProviderRequest,
    ) -> Result<InvocationScope> {
        let mut history = SqliteStore::open(self.directory.path())?;
        let session_id = owner.session_id().as_str();
        let exchange_id = if session_id == CHILD_SESSION {
            Self::admit_indexed_assignment(&mut history, exchange, request)?
        } else {
            if history.load_session(session_id)?.is_none() {
                history.save_session(&storage::test::session(session_id, &request.workspace))?;
            }
            let mut opened = storage::test::running_exchange(exchange);
            opened.session_id = session_id.into();
            opened.agent_id = owner.agent_id().as_str().into();
            opened.ordinal = history.next_exchange_ordinal(session_id)?;
            history.save_allocated_exchange_opening(&mut opened, None, None)?;
            opened.id
        };
        history.admit_provider_scope(
            request,
            forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture provider is unavailable")?
                .as_str(),
            exchange_id.into(),
            None,
            crate::provider::retry::now_ms(),
        )
    }

    fn admit_indexed_assignment(
        history: &mut SqliteStore,
        exchange: &str,
        request: &ProviderRequest,
    ) -> Result<String> {
        use crate::{
            agent::{Agent, AgentSelection, AgentSource, AgentTask},
            exchange::{Exchange, ExchangeState},
        };

        if history.load_session(ROOT_SESSION)?.is_none() {
            history.save_session(&storage::test::session(ROOT_SESSION, &request.workspace))?;
        }
        let mut child = Agent::pending(ROOT_SESSION, CHILD_SESSION, "inspect", 1);
        child.id = CHILD_SESSION.into();
        child.source = AgentSource::User;
        child.selection = Some(AgentSelection {
            builtin: None,
            forked: false,
            profile: child.definition.clone(),
            instructions: "Inspect the workspace".into(),
            provider: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture provider is unavailable")?,
            model: request.model.clone(),
            reasoning_effort: request.effort.clone(),
            context_window: request.context_window.clone(),
            service_tier: request.service_tier,
            access: request.access.clone(),
            approval_mode: request.approval_mode,
        });
        let mut parent = Exchange::agent_admission(
            ROOT_SESSION,
            history.next_exchange_ordinal(ROOT_SESSION)?,
            "Assign inspection".into(),
            1,
        );
        history.save_allocated_exchange_opening(&mut parent, None, None)?;
        let assignment = AgentTask {
            id: exchange.into(),
            session_id: ROOT_SESSION.into(),
            agent_id: child.id.clone(),
            operation_id: exchange.into(),
            ordinal: history.next_exchange_ordinal(CHILD_SESSION)?,
            source: child.source,
            parent_exchange_id: parent.id.clone(),
            message: "inspect".into(),
            state: ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        let admitted = history.admit_agent_task(&child, &assignment, &parent)?;
        history.start_managed_task(&child, &admitted.id)?;
        Ok(admitted.id)
    }

    /// Collect original owners through the same shutdown sequence used by production callers.
    async fn close(self) -> Result<()> {
        self.registry.begin_orderly_shutdown().await?;
        self.session.as_provider().shutdown().await?;
        self.registry.close().await?;
        Ok(())
    }
}

/// Match root, managed-child, and isolated Background ownership.
fn owners() -> [ThreadOwner; 3] {
    let child = { ThreadOwner::root(CHILD_SESSION) };
    [
        ThreadOwner::root(ROOT_SESSION),
        child,
        ThreadOwner::root(BACKGROUND_SESSION),
    ]
}
/// Prepare input using the same durable journal and exact owner as production.
fn request(owner: &ThreadOwner, directory: &std::path::Path) -> ProviderRequest {
    ProviderRequest {
        dispatch: Default::default(),
        execution_owner: Some(owner.clone()),
        harness_session_id: owner.session_id().to_string(),
        workspace: directory.to_string_lossy().into_owned(),
        input: ProviderInput::from_user_text("inspect"),
        mode: if owner.session_id().as_str() == BACKGROUND_SESSION {
            PromptMode::Background
        } else {
            PromptMode::Chat
        },
        model: "mock".into(),
        effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
        provider_session_id: None,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Vec::new(),
        recovered_input: Default::default(),
        control_context: None,
        child_agent: None,
    }
}
/// Prepare steering with real journal authority rather than a fabricated input identity.
fn steering(fixture: &Fixture, owner: &ThreadOwner) -> Result<SteeringInput> {
    let catalog = crate::provider::ProviderCatalogRequest {
        execution_owner: Some(owner.clone()),
        harness_session_id: owner.session_id().to_string(),
        workspace: fixture.directory.path().to_string_lossy().into_owned(),
        provider_session_id: None,
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
    };
    Ok(SteeringInput::User {
        text: "continue".into(),
        attachments: vec![],
        submission: Some(
            fixture.store.prepare_steering(
                &catalog,
                ProviderInput::from_user_text("continue"),
                forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )?,
        ),
    })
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
            anyhow::bail!("{boundary}: runner completed before native dispatch");
        }
    }
}

/// Await positive start or sole completion after production intake has reduced it.
async fn boundary(
    stream: &mut crate::provider::events::HarnessEventStream,
    completed: bool,
) -> Result<()> {
    loop {
        let event = stream
            .recv()
            .await?
            .context("owner observation ended before boundary")?;
        if let OwnerObservation::Event(HarnessEvent::Native {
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
                | TurnEvent::Usage(_)
                | TurnEvent::InstructionRead(_)
                | TurnEvent::TodosChanged => {}
            }
        }
    }
}
/// Supply normal native completion without claiming the host task has succeeded.
fn normal() -> TurnOutcome {
    TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    }
}

/// Ordered native output survives traffic above queue capacity and an interrupting successor.
#[tokio::test]
async fn foreground_backpressure_preserves_burst_cancel_and_successor_order() -> Result<()> {
    let mut fixture = Fixture::new()?;
    for owner in owners() {
        let (engine, scope, mut events, mut result) = fixture.run(&owner, "burst").await?;
        let call = native_request(&mut fixture.calls, &mut result, "burst dispatch").await?;
        call.started().await?;
        let writer = call.writer.clone();
        let thread_id = call.request.thread_id.clone();
        let turn_id = call.request.turn_id.clone();
        let count = forge_protocol::MAX_PENDING_FRAMES * 3;
        let producer = tokio::spawn(async move {
            writer
                .send_wait(AdapterActivity::Item {
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                    item_id: forge_provider_api::ItemId::new("message").unwrap(),
                    event: forge_provider_api::message::ItemEvent::Started(
                        forge_provider_api::message::ItemStart::AgentMessage(
                            forge_provider_api::message::AgentMessageStart {
                                text: String::new().into(),
                                classification:
                                    forge_provider_api::MessageClassification::Unclassified,
                            },
                        ),
                    ),
                })
                .await?;
            for index in 0..count {
                writer
                    .send_wait(AdapterActivity::Item {
                        thread_id: thread_id.clone(),
                        turn_id: turn_id.clone(),
                        item_id: forge_provider_api::ItemId::new("message").unwrap(),
                        event: forge_provider_api::message::ItemEvent::Message {
                            event: forge_provider_api::message::MessageItemEvent::Delta(format!(
                                "{index}:α🦀\n"
                            )),
                        },
                    })
                    .await?;
            }
            Ok::<_, ProviderError>(())
        });
        let mut output = String::new();
        let mut received_lines = 0;
        while received_lines < count {
            if let OwnerObservation::Event(HarnessEvent::Native {
                event: boxed_native_event,
                ..
            }) = events
                .recv()
                .await?
                .context("observation ended during burst")?
                && let NativeEvent::Item {
                    event:
                        forge_provider_api::message::ItemEvent::Message {
                            event: forge_provider_api::message::MessageItemEvent::Delta(text),
                        },
                    ..
                } = boxed_native_event.as_ref()
            {
                received_lines += text.bytes().filter(|&byte| byte == b'\n').count();
                output.push_str(text);
            }
        }
        producer.await??;
        assert_eq!(
            output,
            (0..count)
                .map(|index| format!("{index}:α🦀\n"))
                .collect::<String>()
        );
        engine.cancel(scope).await?;
        let ready = result.await??;
        assert!(matches!(ready.outcome, Err(ProviderError::Interrupted)));
        ready.ticket.commit().await?;
        let (_, _, _, mut successor) = fixture.run(&owner, "after-burst").await?;
        let mut next =
            native_request(&mut fixture.calls, &mut successor, "successor dispatch").await?;
        next.started().await?;
        next.finish(normal())?;
        let ready = successor.await??;
        ready.ticket.commit().await?;
    }
    fixture.close().await
}

/// Failed native collection cannot manufacture completion or a collected no-start certificate.
#[tokio::test]
async fn intentional_retirement_rejects_accepted_input_without_terminal_proof() -> Result<()> {
    for owner in owners() {
        let mut fixture = Fixture::new()?;
        fixture.native.with_cleanup(|_| async {
            Err(
                ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                    .into(),
            )
        });
        let (engine, _, _, mut result) = fixture.run(&owner, "accepted-without-proof").await?;
        let call = native_request(&mut fixture.calls, &mut result, "accepted dispatch").await?;
        let journal = fixture
            .store
            .submission(call.request.submission_id.as_str())?;
        assert!(
            engine
                .close_with_reason(OwnerCloseReason::Shutdown)
                .await
                .is_err()
        );
        assert!(result.await?.is_err());
        assert!(matches!(
            journal.record()?.delivery,
            SendAttemptState::Accepted { .. }
        ));
        assert_eq!(fixture.dispatch_count.load(Ordering::SeqCst), 1);
        drop(call);
        // Retry actual resource collection while retaining the historical failed native disposition.
        fixture.native.with_cleanup(|_| async { Ok(()) });
        engine.close().await?;
        fixture.close().await?;
    }
    Ok(())
}

/// A terminal observed before steering acknowledgment preserves rejection or delivery uncertainty.
#[tokio::test]
async fn completion_racing_steering_preserves_proven_rejection_and_delivery_uncertainty()
-> Result<()> {
    for uncertain in [false, true] {
        let mut fixture = Fixture::new()?;
        for owner in owners() {
            let (engine, scope, mut events, mut result) = fixture.run(&owner, "racing").await?;
            let mut call =
                native_request(&mut fixture.calls, &mut result, "racing dispatch").await?;
            call.started().await?;
            let input = steering(&fixture, &owner)?;
            let receipt = input.submission().unwrap();
            let running = engine.clone();
            let selected = scope.clone();
            let mut steer = tokio::spawn(async move { running.steer(selected, input, None).await });
            let pending =
                native_request(&mut fixture.steering, &mut steer, "steering dispatch").await?;
            call.finish(normal())?;
            boundary(&mut events, true).await?;
            assert!(!result.is_finished());
            let failure =
                ProviderFailure::new(ProviderOperation::TurnSteer, ProviderFailureKind::Rejected)
                    .at_phase(
                        if uncertain {
                            forge_provider_api::ProviderPhase::Observation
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
                ready.ticket.commit().await?;
                assert_eq!(receipt.record()?.delivery, SendAttemptState::Prepared);
            }
        }
        fixture.close().await?;
    }
    Ok(())
}
