//! Run one native event stream and resolve its turn commands.

use super::*;

mod admission;
mod cancellation;
mod event_trace;
mod settlement;
mod submission;
mod turn_evidence;

use crate::session::provider::events::{EventSendError, HarnessEventStream};
use crate::session::provider::threads::EventQueue;
use admission::InputAdmission;
use cancellation::StartAttempt;
use cleanup::ThreadCleanup;
use forge_provider_bindings::invocations::{InvocationReceipt, NativeInvocation};
use submission::SubmissionOutcome;
use turn_evidence::TurnEvidence;

struct Invocation {
    native: NativeInvocation,
    start: StartAttempt,
    output: Arc<HarnessEventSink>,
    reply: Option<TurnReply>,
    updates: Arc<TurnUpdates>,
    failure: Option<ProviderError>,
    evidence: TurnEvidence,
    callbacks: CallbackCollection,
    revision: u64,
    ticket_nonce: Option<u64>,
    abandoned: Arc<AtomicBool>,
}

impl Invocation {
    fn scope(&self) -> &InvocationScope {
        self.native.scope()
    }

    fn terminal(&self) -> bool {
        self.failure.is_some() || self.native.completion().is_some()
    }

    fn settlement_ready(&self, revision: &SettlementRevision) -> bool {
        self.revision == revision.invocation_revision
            && self.ticket_nonce == Some(revision.nonce)
            && matches!(self.native.settlement_status(), SettlementStatus::Ready)
    }
}

/// Keep the original native receipt and the nonce, if the host acknowledged this turn.
struct RetiredInvocation {
    receipt: InvocationReceipt,
    nonce: Option<u64>,
}

/// Keep native settlement separate from host-owned callback and checkpoint collection.
#[derive(Clone, Copy)]
enum CallbackCollection {
    Pending,
    Collecting,
    /// Events queued before the last callback released its turn.
    Draining(usize),
    Settled,
}

#[derive(Debug, thiserror::Error)]
#[error("{0}")]
struct ThreadInvariantError(&'static str);

struct ThreadLoop {
    thread: ThreadIdentity,
    root_thread_id: forge_provider_api::ThreadId,
    provider: Arc<Provider>,
    trace: Arc<forge_trace::TraceStore>,
    invocation: Option<Invocation>,
    /// Keep the nonce for retries. Continuing a turn retires its ticket without acknowledging it.
    retired: HashMap<TurnId, RetiredInvocation>,
    submissions: JoinSet<SubmissionOutcome>,
    controls: JoinSet<Result<(), ProviderError>>,
    events: HarnessEventStream,
    cleanup: ThreadCleanup,
    commands: mpsc::Sender<Command>,
    next_ticket_nonce: u64,
    healthy: Arc<AtomicBool>,
    session_events: Arc<EventQueue>,
    activity: Arc<Mutex<Option<InvocationScope>>>,
    admission: InputAdmission,
    /// A prevented start must be joined before cancellation releases its resources.
    pending_start: Option<(tokio::task::Id, tokio::sync::watch::Sender<bool>)>,
    /// Exchanges the session thread stopped and will never settle, with the waiter each release
    /// answers once the exchange owns no invocation.
    abandoned_exchanges: HashMap<
        crate::session::provider::ExchangeId,
        Option<oneshot::Sender<Result<(), ProviderError>>>,
    >,
}

/// Open the root event stream and start its turn loop.
pub(in crate::session::provider::threads) async fn open(
    provider: Arc<Provider>,
    thread: ThreadIdentity,
    session_events: Arc<EventQueue>,
    trace: Arc<forge_trace::TraceStore>,
) -> Result<ThreadHandle, ProviderError> {
    let events = provider.session_events(thread.clone()).await?;
    let stream_stop = events.stop;
    let loss_stop = stream_stop.clone();
    let mut binding_loss = events.binding_loss;
    let binding_loss_provider = provider.clone();
    let lost_thread = thread.clone();
    let disposal = async move {
        binding_loss
            .wait_for(|lost| *lost)
            .await
            .map_err(|_| ProviderError::MutationUnconfirmed)?;
        loss_stop.announce();
        binding_loss_provider
            .join_lost_event_reader(&lost_thread)
            .await
    };
    let (commands, mut receive) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
    let admitted = Arc::new(Mutex::new(Default::default()));
    let orderly_shutdown = Arc::new(AtomicBool::new(false));
    let shutting_down = orderly_shutdown.clone();
    let forced_stop = tokio_util::sync::CancellationToken::new();
    let stop_requested = forced_stop.clone();
    let mut thread_loop = ThreadLoop::new(
        thread.clone(),
        provider.clone(),
        trace,
        session_events.clone(),
        commands.clone(),
        events.stream,
        admitted.clone(),
    );
    let healthy = thread_loop.healthy.clone();
    let activity = thread_loop.activity.clone();
    let task = tokio::spawn(async move {
        tokio::pin!(disposal);
        let mut events_closed = false;
        let mut disposed = false;
        let mut binding_lost = false;
        loop {
            if stop_requested.is_cancelled() {
                break;
            }
            if disposed {
                // Disposal ends the native producer. Apply the remaining accepted prefix
                // before releasing an invocation without a terminal result.
                if let Some(event) = thread_loop.events.try_queued() {
                    match event {
                        Ok(event) => thread_loop.handle_event(event).await,
                        Err(error) => {
                            tracing::debug!(%error, "discarded stream error during instance disposal");
                            settlement::event_drained(&mut thread_loop);
                        }
                    }
                    continue;
                }
                if !binding_lost {
                    binding_lost = true;
                    thread_loop.begin_binding_loss();
                }
                thread_loop.finish_interrupted_turn();
            }
            if binding_lost && thread_loop.invocation.is_none() && !thread_loop.cleanup.pending() {
                break;
            }
            tokio::select! {
                _ = stop_requested.cancelled() => break,
                result = &mut disposal, if !disposed => {
                    disposed = true;
                    // Host callbacks can finish after the native relay has closed.
                    events_closed = false;
                    if let Err(error) = result {
                        tracing::warn!(session_id = %thread_loop.thread.session_id(), %error, "provider instance disposal failed");
                    }
                },
                command = receive.recv() => match command {
                    Some(Command::Close) => {
                        if thread_loop.provider.session_lost() && !binding_lost {
                            continue;
                        }
                        if binding_lost {
                            break;
                        }
                        thread_loop.drain_closing_stream(&shutting_down).await;
                        if !thread_loop.cleanup.failed()
                            && thread_loop.is_processing_prompt()
                        {
                            thread_loop.fail_execution(ExecutionError::EventStreamClosed);
                        }
                        // Native close waits for its final events to be consumed.
                        // Keep this thread reading until that cleanup finishes.
                        if thread_loop.cleanup.pending() {
                            continue;
                        }
                        break;
                    },
                    Some(command) => thread_loop.command(command),
                    None => break,
                },
                event = thread_loop.events.recv(), if !events_closed => match event {
                    _ if stop_requested.is_cancelled() => break,
                    Ok(Some(event)) => thread_loop.handle_event(event).await,
                    error if thread_loop.provider.session_lost() => {
                        if error.is_err() {
                            settlement::event_drained(&mut thread_loop);
                        }
                        events_closed = true;
                    }
                    Ok(None) => {
                        if !shutting_down.load(Ordering::Acquire) {
                            thread_loop.fail_execution(ExecutionError::EventStreamClosed);
                        }
                        break;
                    }
                    Err(EventSendError::Closed) if shutting_down.load(Ordering::Acquire) => break,
                    Err(error) => {
                        thread_loop.fail_stream(error, "provider event output failed");
                        break;
                    }
                },
                finished = thread_loop.submissions.join_next_with_id(), if !thread_loop.submissions.is_empty() => {
                    if let Some(result) = finished {
                        submission::apply_submission(&mut thread_loop, result);
                    }
                },
                result = thread_loop.controls.join_next(), if !thread_loop.controls.is_empty() => {
                    match result {
                        Some(Ok(Ok(()))) | None => {},
                        Some(Ok(Err(ProviderError::Execution(failure)))) => thread_loop.fail_execution(failure),
                        Some(Ok(Err(error))) => thread_loop.fail_operation(ExecutionError::EventStreamClosed, forge_provider_api::error::ProviderOperation::TurnStart, Arc::new(error)),
                        Some(Err(error)) => thread_loop.fail_operation(ExecutionError::new(forge_provider_api::ExecutionErrorKind::ExecutionTaskLost), forge_provider_api::error::ProviderOperation::TurnStart, Arc::new(error)),
                    }
                },
                _ = thread_loop.cleanup.finish(&thread_loop.thread, &thread_loop.session_events),
                    if thread_loop.cleanup.pending() => {}
            }
            thread_loop.update_activity();
            if thread_loop.cleanup.failed() && !thread_loop.cleanup.pending() {
                break;
            }
        }
        // Workers may still be waiting to send a command or for the last event to be read.
        receive.close();
        thread_loop.events.close();
        let forced = stop_requested.is_cancelled();
        if forced
            && let Some(reply) = thread_loop
                .invocation
                .as_mut()
                .and_then(|turn| turn.reply.take())
        {
            let _ = reply.send(Err(ProviderError::Cancelled));
        }
        if !forced
            && !binding_lost
            && !thread_loop.cleanup.failed()
            && thread_loop.is_processing_prompt()
        {
            thread_loop.fail_execution(ExecutionError::EventStreamClosed);
        }
        thread_loop.submissions.abort_all();
        while let Some(result) = thread_loop.submissions.join_next_with_id().await {
            match result {
                Ok((id, _)) => submission::start_joined(&mut thread_loop, id),
                Err(error) => {
                    submission::start_joined(&mut thread_loop, error.id());
                    if !error.is_cancelled() {
                        thread_loop.retain_collection_failure(
                            forge_provider_api::error::ProviderOperation::TurnStart,
                            Arc::new(error),
                        );
                    }
                }
            }
        }
        thread_loop
            .cleanup
            .finish(&thread_loop.thread, &thread_loop.session_events)
            .await;
        while let Some(result) = thread_loop.controls.join_next().await {
            match result {
                Ok(Ok(())) => {}
                Ok(Err(ProviderError::Cancelled | ProviderError::MutationUnconfirmed))
                    if forced => {}
                Ok(Err(ProviderError::Execution(failure)))
                    if forced
                        && matches!(
                            failure.kind(),
                            forge_provider_api::lifecycle::ExecutionErrorKind::TransportDisconnected
                                | forge_provider_api::lifecycle::ExecutionErrorKind::EventStreamClosed
                                | forge_provider_api::lifecycle::ExecutionErrorKind::ResultUnconfirmed
                        ) => {}
                Ok(Err(error)) => thread_loop.retain_collection_failure(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    Arc::new(error),
                ),
                Err(error) => thread_loop.retain_collection_failure(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    Arc::new(error),
                ),
            }
        }
        // Reply to cancellations queued just before intake closed.
        while let Some(command) = receive.recv().await {
            match command {
                Command::CancellationFinished { result, reply, .. } => {
                    reply.complete(result);
                }
                Command::StartTurn { reply, .. } if binding_lost => {
                    let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
                }
                _ => {}
            }
        }
        let result = thread_loop
            .cleanup
            .close_events(&thread_loop.session_events, binding_lost);
        if let Ok(mut activity) = thread_loop.activity.lock() {
            *activity = None;
        }
        result
    });
    Ok(ThreadHandle {
        thread,
        provider,
        commands,
        healthy,
        orderly_shutdown,
        forced_stop,
        stream_stop,
        session_events,
        task: tokio::sync::Mutex::new(ThreadTask::Running(task)),
        activity,
        admitted,
    })
}

impl ThreadLoop {
    fn new(
        thread: ThreadIdentity,
        provider: Arc<Provider>,
        trace: Arc<forge_trace::TraceStore>,
        session_events: Arc<EventQueue>,
        commands: mpsc::Sender<Command>,
        events: HarnessEventStream,
        admitted: Arc<AdmittedInvocationMap>,
    ) -> Self {
        Self {
            root_thread_id: thread.thread_id(),
            thread,
            provider,
            trace,
            invocation: None,
            retired: HashMap::new(),
            submissions: JoinSet::new(),
            controls: JoinSet::new(),
            events,
            cleanup: ThreadCleanup::default(),
            commands,
            next_ticket_nonce: 0,
            healthy: Arc::new(AtomicBool::new(true)),
            session_events,
            activity: Arc::default(),
            admission: InputAdmission::new(admitted),
            pending_start: None,
            abandoned_exchanges: HashMap::new(),
        }
    }

    fn is_processing_prompt(&self) -> bool {
        self.invocation.is_some()
    }

    fn retired(&self, scope: &InvocationScope) -> Option<&RetiredInvocation> {
        self.retired.get(&scope.turn_id).filter(|turn| turn.receipt.scope() == scope)
    }

    fn retire(&mut self, turn: Invocation, nonce: Option<u64>) {
        let id = turn.scope().turn_id.clone();
        self.retired.insert(id, RetiredInvocation {
            receipt: turn.native.into_receipt(),
            nonce,
        });
    }

    /// Show the active invocation until its terminal result or a thread failure.
    fn update_activity(&self) {
        let active = if self.cleanup.failed() {
            None
        } else {
            self.invocation.as_ref().and_then(|invocation| {
                (invocation.native.completion().is_none() && invocation.native.active())
                    .then_some(invocation.scope())
            })
        };
        if let Ok(mut activity) = self.activity.lock()
            && activity.as_ref() != active
        {
            *activity = active.cloned();
        }
    }

    /// Drain the provider stream before releasing the thread.
    async fn drain_closing_stream(&mut self, shutdown: &AtomicBool) {
        loop {
            match self.events.try_recv() {
                Ok(event) => {
                    self.handle_event(event).await;
                    tokio::task::yield_now().await;
                }
                Err(EventSendError::Empty) => return,
                Err(EventSendError::Closed) => {
                    if !shutdown.load(Ordering::Acquire) {
                        self.fail_execution(ExecutionError::EventStreamClosed);
                    }
                    return;
                }
                Err(error) => {
                    let message = match &error {
                        EventSendError::Transport(_) => "provider transport failed",
                        _ => "provider event stream failed",
                    };
                    self.fail_stream(error, message);
                    return;
                }
            }
        }
    }

    fn fail_stream(&mut self, error: EventSendError, diagnostic: &'static str) {
        match error {
            EventSendError::Execution(failure) => self.fail_execution(failure),
            EventSendError::OwnershipMismatch { .. } => {
                self.fail_execution(ExecutionError::ownership_conflict());
            }
            error => self.fail_with_source(diagnostic, error),
        }
    }

    async fn handle_event(&mut self, event: QueueItem) {
        self.route_event(event).await;
        settlement::event_drained(self);
    }

    /// Apply native events before acknowledging their stream position to operation waiters.
    async fn route_event(&mut self, event: QueueItem) {
        let event = match event {
            QueueItem::Event(event) => {
                event_trace::trace(&event, self.provider.as_ref(), &self.thread);
                event
            }
            QueueItem::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                if scope != change.scope
                    || scope.thread().session_id() != self.thread.session_id()
                    || !self
                        .provider
                        .child_scope(&scope)
                        .is_ok_and(|association| association.binding_id() == &binding_id)
                {
                    self.fail_execution(ExecutionError::ownership_conflict());
                    return;
                }
                self.queue_event(
                    None,
                    QueueItem::HostFileChange {
                        binding_id,
                        scope,
                        change,
                    },
                );
                return;
            }
            // Steering reports acceptance directly to its provider call.
            QueueItem::InputAccepted(_) => {
                self.fail_execution(ExecutionError::ownership_conflict());
                return;
            }
        };
        let native = match &event {
            HarnessEvent::Native { source, .. } => Some(source.clone()),
            HarnessEvent::Host { .. } => None,
        };
        let scope = event.scope();
        // Most events carry the canonical root ID. Decode only other thread IDs.
        let child = (scope.thread_id() != &self.root_thread_id)
            .then(|| scope.thread())
            .filter(|thread| thread != &self.thread);
        if let Some(child) = &child {
            let registered_host = matches!(&event, HarnessEvent::Host { .. })
                && scope
                    .invocation()
                    .is_some_and(|scope| self.provider.child_scope(scope).is_ok());
            if child.session_id() != self.thread.session_id()
                || native.is_none() && !registered_host
            {
                self.refuse_native_event(native.as_ref(), ExecutionError::ownership_conflict())
                    .await;
                return;
            }
        }
        let replay = if child.is_none() {
            match self.record_turn_event(&event) {
                Ok(replay) => replay,
                Err(failure) => {
                    self.refuse_native_event(native.as_ref(), failure).await;
                    return;
                }
            }
        } else {
            false
        };
        let identity_first = matches!(&event, HarnessEvent::Native { event, .. }
        if matches!(event.as_ref(), NativeEvent::Thread {
            event: forge_provider_api::ThreadEvent::IdentityResolved(_),
            ..
        }));
        // Identity reducers consult consumed binding metadata; publish only after that metadata advances.
        // Native terminal and settlement events retain their reducer-before-watermark ordering.
        let apply = |thread: &mut Self, event| {
            if child.is_some() {
                thread.idle_event(event);
            } else {
                thread.apply_root_event(event);
            }
        };
        let after_consumption = if replay {
            None
        } else if identity_first {
            Some(event)
        } else {
            apply(self, event);
            None
        };
        if let Some(source) = native
            && let Err(error) = self.provider.event_consumed(&source).await
        {
            self.fail_execution_with_origin(ExecutionError::InvalidRequiredEvent, Some(error));
            return;
        }
        if let Some(event) = after_consumption
            && !self.cleanup.failed()
        {
            apply(self, event);
        }
    }

    /// Preserve a failed owned task while keeping the original event error.
    fn retain_collection_failure(
        &mut self,
        operation: forge_provider_api::error::ProviderOperation,
        source: Arc<dyn std::error::Error + Send + Sync>,
    ) {
        self.cleanup.collection_failed(
            classified_with_source(operation, source),
            &self.session_events,
        );
    }
    /// Retain a task or output failure as the cause of event stream loss.
    fn fail_operation(
        &mut self,
        failure: ExecutionError,
        operation: forge_provider_api::error::ProviderOperation,
        source: Arc<dyn std::error::Error + Send + Sync>,
    ) {
        let classified = classified_with_source(operation, source);
        self.fail_execution_with_origin(failure, Some(classified));
    }

    fn command(&mut self, command: Command) {
        match command {
            Command::Close => unreachable!("close is handled by the thread loop"),
            Command::ResumeExchange { collection, reply } => {
                cancellation::resume_exchange(self, collection, reply)
            }
            Command::CancelExchange {
                scope,
                progress,
                reply,
            } => cancellation::cancel_exchange(self, scope, progress, reply),
            Command::AbandonExchange {
                exchange,
                admitted,
                reply,
            } => cancellation::abandon_exchange(self, exchange, admitted, reply),
            Command::CallbacksCollected { scope, result } => {
                settlement::callbacks_collected(self, scope, result)
            }
            Command::CancellationFinished {
                scope,
                outcome,
                result,
                reply,
            } => cancellation::cancellation_finished(self, scope, outcome, result, reply),
            Command::Steer {
                scope,
                submission,
                send_tracker,
                reply,
            } => submission::send_steering(self, scope, submission, send_tracker, reply),
            Command::StartTurn {
                prompt,
                scope,
                sink,
                prior_revision,
                abandoned,
                reply,
            } => submission::start_turn(self, prompt, scope, sink, prior_revision, abandoned, reply),
            Command::WaitReady {
                scope,
                abandoned,
                reply,
            } => settlement::wait_ready(self, scope, abandoned, reply),
            Command::AcknowledgeSettlement { revision, reply } => {
                settlement::acknowledge_settlement(self, revision, reply)
            }
        }
    }

    /// Validate a native event and identify terminal replays already delivered to the session.
    fn record_turn_event(&mut self, event: &HarnessEvent) -> Result<bool, ExecutionError> {
        let Some(scope) = event.scope().invocation() else {
            return Ok(false);
        };
        let current = self.invocation.as_mut().filter(|turn| turn.scope() == scope);
        let retired = if current.is_none() {
            self.retired.get(&scope.turn_id).filter(|turn| turn.receipt.scope() == scope)
        } else {
            None
        };
        if current.is_none() && retired.is_none() {
            return Err(ExecutionError::ownership_conflict());
        }
        let HarnessEvent::Native { event, .. } = event else {
            return Ok(false);
        };
        let NativeEvent::Turn {
            thread_id,
            turn_id,
            event,
        } = event.as_ref()
        else {
            return Ok(false);
        };
        match (event, current) {
            (TurnEvent::Started(_), Some(turn)) => turn.native.started(thread_id, turn_id).map(|()| false),
            (TurnEvent::Completed(completed), Some(turn)) => {
                let replay = turn.native.completion().is_some();
                turn.native.completed(thread_id, turn_id, completed.clone()).map(|()| replay)
            }
            (TurnEvent::Started(_), None) => retired.expect("validated scope").receipt
                .validate_turn(thread_id, turn_id, None).map(|()| false),
            (TurnEvent::Completed(completed), None) => retired.expect("validated scope").receipt
                .validate_turn(thread_id, turn_id, Some(completed)).map(|()| true),
            _ if !scope.matches_turn(thread_id, turn_id) => return Err(ExecutionError::ownership_conflict()),
            _ => Ok(false),
        }
        .map_err(|error| {
            ExecutionError::InvalidRequiredEvent
                .with_cause("native turn event validation failed", error)
        })
    }

    /// Apply a root event after validating its thread and source.
    fn apply_root_event(&mut self, event: HarnessEvent) {
        if let HarnessEvent::Native {
            event: boxed_native_event,
            ..
        } = &event
            && let NativeEvent::Provider {
                event: ProviderConnectionEvent::Unavailable(unavailable),
            } = boxed_native_event.as_ref()
        {
            if self.provider.session_lost() {
                self.idle_event(event);
                return;
            }
            let failure = unavailable.cause.as_deref().cloned().unwrap_or_else(|| {
                ProviderError::from_failure(
                    unavailable.failure,
                    Some(unavailable.message.as_str().to_owned()),
                )
            });
            let execution_error = match failure.primary_cause().outcome() {
                ProviderError::Execution(error) => error.clone(),
                _ => ExecutionError::ResultUnconfirmed,
            };
            self.idle_event(event);
            self.fail_execution_with_origin(execution_error, Some(failure));
            return;
        }
        let Some(scope) = event.scope().invocation() else {
            self.idle_event(event);
            return;
        };
        // A native agent's start and finish come from the delegating turn, but its own content
        // carries the child's scope and reaches the session event queue. Both travel the event queue in
        // native order, so the child's content always finds the record its start created.
        if let HarnessEvent::Native {
            event: boxed_native_event,
            ..
        } = &event
            && matches!(boxed_native_event.as_ref(), NativeEvent::Agent { .. })
        {
            self.idle_event(event);
            return;
        }
        let native_turn = match &event {
            HarnessEvent::Native { event, .. } => match event.as_ref() {
                NativeEvent::Turn { event, .. } => Some(event),
                _ => None,
            },
            HarnessEvent::Host { .. } => None,
        };
        if self
            .invocation
            .as_ref()
            .is_none_or(|turn| turn.scope() != scope)
        {
            match native_turn {
                Some(TurnEvent::Started(_)) => {
                    self.fail_execution(ExecutionError::ownership_conflict())
                }
                // A validated replay already reached the original turn.
                Some(TurnEvent::Completed(_)) => {}
                _ => self.idle_event(event),
            }
            return;
        }
        let invocation = self.invocation.as_mut().expect("checked current turn");
        if let Some(turn) = native_turn {
            match turn {
                TurnEvent::Started(_) => {
                    invocation.callbacks = CallbackCollection::Pending;
                }
                TurnEvent::Completed(_) => {
                    let Some(revision) = invocation.revision.checked_add(1) else {
                        self.fail_invariant("settlement revision exhausted");
                        return;
                    };
                    invocation.revision = revision;
                    invocation.failure = None;
                }
                TurnEvent::ModelResolved(_)
                | TurnEvent::InstructionRead(_)
                | TurnEvent::Error { .. }
                | TurnEvent::Status(_)
                | TurnEvent::Usage(_)
                | TurnEvent::TodosChanged => {}
            }
        }
        if let HarnessEvent::Native { event, .. } = &event {
            invocation.evidence.record(event);
        }
        let output = invocation.output.clone();
        // Collect host callbacks before allowing the settlement ticket to escape.
        if matches!(native_turn, Some(TurnEvent::Completed(_))) {
            settlement::begin_host_collection(self, scope);
        }
        let turn_id = scope.turn_id.clone();
        if self.queue_event(Some(output), QueueItem::Event(event)) {
            settlement::settle(self, &turn_id);
        }
    }

    /// Queue initialization and late output for the session.
    fn idle_event(&mut self, event: HarnessEvent) {
        self.queue_event(None, QueueItem::Event(event));
    }

    fn queue_event(&mut self, sink: Option<Arc<HarnessEventSink>>, event: QueueItem) -> bool {
        let result = match sink {
            Some(sink) => self.session_events.send_to_turn(&sink, event),
            None => self.session_events.push_item(event),
        };
        if let Err(error) = result {
            let failure = match &error {
                ProviderError::Execution(failure) => failure.clone(),
                _ => ExecutionError::EventStreamClosed,
            };
            self.fail_execution_with_origin(failure, Some(error));
            return false;
        }
        true
    }

    fn fail_invariant(&mut self, diagnostic: &'static str) {
        self.fail_execution(
            ExecutionError::InvalidRequiredEvent
                .with_cause(diagnostic, ThreadInvariantError(diagnostic)),
        );
    }

    /// Fence the lost binding and collect host updates before releasing interrupted work.
    fn begin_binding_loss(&mut self) {
        self.healthy.store(false, Ordering::Release);
        self.session_events.mark_binding_lost();
        while let Some(result) = self.submissions.try_join_next_with_id() {
            submission::apply_submission(self, result);
        }
        if let Some(turn) = &self.invocation {
            let scope = turn.scope().clone();
            settlement::begin_host_collection(self, &scope);
        }
    }

    /// Let the session acknowledge complete turn results before closing the thread.
    fn finish_interrupted_turn(&mut self) {
        let Some(turn) = &self.invocation else {
            return;
        };
        if !matches!(turn.callbacks, CallbackCollection::Settled) {
            return;
        }
        if turn.terminal() && matches!(turn.native.settlement_status(), SettlementStatus::Ready)
        {
            return;
        }
        let exchange = turn.scope().exchange_id.clone();
        let turn = self.invocation.take().expect("checked current turn");
        if let Some(reply) = turn.reply {
            let _ = reply.send(Err(ProviderError::Interrupted));
        }
        settlement::answer_abandoned(self, &exchange);
    }

    fn fail_with_source<E>(&mut self, diagnostic: &'static str, source: E)
    where
        E: std::error::Error + Send + Sync + 'static,
    {
        self.fail_execution(ExecutionError::InvalidRequiredEvent.with_cause(diagnostic, source));
    }

    /// Fence this thread for an event it cannot accept, and release that event's native stream
    /// position as refused.
    ///
    /// A refused native position is never consumed, so without the refusal a later close would
    /// wait for it forever while holding provider admission. The refusal applies none of the
    /// event's binding metadata. A refusal the bridge cannot record leaves the fence in place.
    async fn refuse_native_event(
        &mut self,
        native: Option<&NativeEventSource>,
        failure: ExecutionError,
    ) {
        self.fail_execution(failure);
        if let Some(source) = native
            && let Err(error) = self.provider.event_rejected(source).await
        {
            self.retain_collection_failure(
                forge_provider_api::error::ProviderOperation::ThreadClose,
                Arc::new(error),
            );
        }
    }

    #[track_caller]
    fn fail_execution(&mut self, failure: ExecutionError) {
        self.fail_execution_with_origin(failure, None);
    }

    #[track_caller]
    fn fail_execution_with_origin(
        &mut self,
        failure: ExecutionError,
        origin: Option<ProviderError>,
    ) {
        if self.cleanup.failed() {
            self.cleanup
                .append_error(origin.unwrap_or(ProviderError::Execution(failure)));
            return;
        }
        self.healthy.store(false, Ordering::Release);
        if let Some(turn) = &self.invocation
            && let Some(reply) = self.abandoned_exchanges.get_mut(&turn.scope().exchange_id).and_then(Option::take)
        {
            let _ = reply.send(Err(ProviderError::Execution(failure.clone())));
        }
        tracing::warn!(
            target: "forge::record",
            event_name = "adapter.observation_failure",
            provider = self.provider.descriptor().kind.as_str(),
            session_id = self.thread.session_id().as_str(),
            kind = ?failure.kind(),
            stage = ?failure.diagnostics().collect::<Vec<_>>(),
            error = %failure,
        );
        self.cleanup.start(
            self.provider.clone(),
            self.thread.clone(),
            &self.session_events,
            failure.clone(),
            origin,
            self.invocation.as_mut().and_then(|invocation| {
                invocation
                    .output
                    .fail(EventSendError::Execution(failure.clone()));
                invocation.reply.take()
            }),
        );
    }
}

fn classified_with_source(
    operation: forge_provider_api::error::ProviderOperation,
    source: Arc<dyn std::error::Error + Send + Sync>,
) -> ProviderError {
    let classified =
        crate::session::provider::lifecycle_error::classify_source(operation, source.as_ref());
    match classified {
        error @ ProviderError::Failure { .. } => error.with_source(source),
        primary => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![
                ProviderError::failure(operation, forge_provider_api::ProviderErrorKind::Unknown)
                    .with_source(source),
            ],
        },
    }
}

#[cfg(test)]
mod tests;
