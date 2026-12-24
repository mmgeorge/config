//! Run the provider's event stream and commands for a single thread.
use crate::session::provider::ThreadScope;

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use tokio::sync::{mpsc, oneshot};
use tokio::task::{JoinHandle, JoinSet};

use forge_provider_api::error::{ObservationCleanupError, ProviderCleanupError};
use forge_provider_api::lifecycle::{ExecutionError, SubmissionId};
use forge_provider_api::{ProviderConnectionEvent, ProviderEvent as NativeEvent, TurnEvent};

use super::{SettlementStatus, InvocationLedger, SendState, protocol};
use crate::session::provider::events::{NativeEventSource, QueueItem};
use crate::session::provider::{
    HarnessEvent, HarnessEventSink, TurnUpdates, InvocationScope, Provider, ProviderError,
    ProviderRequest, ThreadIdentity, TurnReport, TurnId,
};

type AdmittedInvocationMap = Arc<Mutex<HashMap<InvocationScope, Arc<[String]>>>>;

/// Keep the provider's event stream and turn commands under one thread handle.
pub(crate) struct ThreadHandle {
    thread: ThreadIdentity,
    provider: Arc<Provider>,
    commands: mpsc::Sender<Command>,
    healthy: Arc<AtomicBool>,
    orderly_shutdown: Arc<AtomicBool>,
    forced_stop: tokio_util::sync::CancellationToken,
    /// Tells the provider bridge that the driver releases its event stream on purpose.
    stream_stop: crate::session::provider::bindings::StopReading,
    observer: Arc<super::EventQueue>,
    task: tokio::sync::Mutex<ThreadTask>,
    activity: Arc<Mutex<Option<InvocationScope>>>,
    admitted: AdmittedInvocationMap,
}

/// Native turn result and the exclusive ticket required for host settlement.
pub(crate) struct NativeReady {
    /// A normally completed invocation whose last tool was denied without a reply.
    pub(crate) unanswered_denial: Option<forge_provider_api::diagnostic::SanitizedMessage>,
    /// Native outcome merged with a snapshot of retained host updates.
    pub(crate) outcome: Result<TurnReport, ProviderError>,
    /// Acknowledge only after the session has recorded the native result.
    pub(crate) ticket: SettlementTicket,
    /// Individually identified tool update batches retained by this invocation.
    pub(crate) batches: Vec<crate::session::provider::TurnUpdate>,
}

/// Result of checking a continuation against the retained host revision.
pub(crate) enum ContinuationAttempt {
    Ready(Box<NativeReady>),
    /// No reducer admission or native send occurred; retain this prepared input.
    Stale(Box<ProviderRequest>),
}

/// Own exclusive settlement authority for one revision, with idempotent acknowledgment.
pub(crate) struct SettlementTicket {
    /// Failure reported by a covered native turn, before any host publication override.
    pub(crate) terminal_failure: Option<forge_provider_api::ProviderOperationError>,
    scope: InvocationScope,
    revision: u64,
    updates_revision: u64,
    nonce: u64,
    commands: mpsc::Sender<Command>,
    abandoned: Arc<AtomicBool>,
}

impl Drop for SettlementTicket {
    fn drop(&mut self) {
        self.abandoned.store(true, Ordering::Release);
    }
}

/// Preserve waiter cancellation across queued readiness output without sending another command.
struct ReadinessWaiter {
    abandoned: Option<Arc<AtomicBool>>,
}

impl ReadinessWaiter {
    /// Register an exclusive readiness observer before its command is queued.
    fn new() -> Self {
        Self {
            abandoned: Some(Arc::new(AtomicBool::new(false))),
        }
    }

    /// Get the ownership fence retained by the invocation and its readiness token.
    fn abandonment(&self) -> Arc<AtomicBool> {
        self.abandoned
            .as_ref()
            .expect("readiness waiter is armed until output")
            .clone()
    }

    /// Transfer cancellation responsibility to the settlement ticket.
    fn release(mut self) {
        self.abandoned.take();
    }
}

impl Drop for ReadinessWaiter {
    fn drop(&mut self) {
        if let Some(abandoned) = &self.abandoned {
            abandoned.store(true, Ordering::Release);
        }
    }
}

/// Explain why a host settlement token could not be acknowledged.
#[derive(Debug)]
pub enum SettlementError {
    /// A continuation, pending control, or new tool update invalidated this token.
    Stale,
    /// The provider thread closed before settlement.
    Unavailable,
    /// The provider thread rejected the acknowledgment.
    Provider(ProviderError),
}

impl std::fmt::Display for SettlementError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Stale => formatter.write_str("host settlement revision is stale"),
            Self::Unavailable => formatter.write_str("provider thread closed before settlement"),
            Self::Provider(error) => std::fmt::Display::fmt(error, formatter),
        }
    }
}

impl std::error::Error for SettlementError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Provider(error) => Some(error),
            Self::Stale | Self::Unavailable => None,
        }
    }
}

impl SettlementTicket {
    /// Retire this preview while retaining the token until a newer readiness result is owned.
    pub(crate) fn retire_for_refresh(&self) {
        self.abandoned.store(true, Ordering::Release);
    }

    /// Acknowledge the reviewed turn and tool update revisions exactly once.
    pub(crate) async fn acknowledge(&self) -> Result<(), SettlementError> {
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::AcknowledgeSettlement {
                scope: self.scope.clone(),
                revision: self.revision,
                updates_revision: self.updates_revision,
                nonce: self.nonce,
                reply,
            })
            .await
            .map_err(|_| SettlementError::Unavailable)?;
        response.await.map_err(|_| SettlementError::Unavailable)?
    }
}

/// Resolve when a stopped exchange owns no invocation, or with why it cannot be released.
pub(crate) struct ExchangeRelease(oneshot::Receiver<Result<(), ProviderError>>);

impl ExchangeRelease {
    /// Wait for terminal evidence or a report that the invocation could not settle.
    pub(crate) async fn released(self) -> Result<(), ProviderError> {
        self.0
            .await
            .map_err(|_| protocol("provider thread lost exchange release result"))?
    }
}

enum ThreadTask {
    Running(JoinHandle<Result<(), Arc<ObservationCleanupError>>>),
    Closed,
    Failed(Arc<ObservationCleanupError>),
}

enum Command {
    Close,
    ReserveInvocation {
        scope: InvocationScope,
        reservation: InputReservation,
    },
    ResumeExchange {
        collection: ExchangeCollection,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    CancelExchange {
        scope: InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
        reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
    },
    AbandonExchange {
        exchange: crate::session::provider::ExchangeId,
        admitted: oneshot::Sender<Result<(), ProviderError>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    CallbacksCollected {
        scope: InvocationScope,
        result: Result<(), ProviderError>,
    },
    CancellationFinished {
        scope: InvocationScope,
        outcome: CancellationKind,
        result: Result<Option<forge_provider_api::CoveredInput>, ProviderError>,
        reply: CancellationReply,
    },
    Steer {
        scope: InvocationScope,
        input: crate::session::provider::SteeringInput,
        publication: Option<Arc<tokio::sync::Notify>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    StartTurn {
        request: Box<ProviderRequest>,
        scope: InvocationScope,
        sink: HarnessEventSink,
        continuation: Option<(InvocationScope, u64, u64, u64)>,
        stale: Option<oneshot::Sender<ProviderRequest>>,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    },
    WaitReady {
        scope: InvocationScope,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    },
    AcknowledgeSettlement {
        scope: InvocationScope,
        revision: u64,
        updates_revision: u64,
        nonce: u64,
        reply: oneshot::Sender<Result<(), SettlementError>>,
    },
}

/// Retain the receipt and attempt for an admitted input.
struct InputReservation {
    submission: Arc<crate::session::provider::submission::Submission>,
    attempt_id: forge_provider_api::SendAttemptId,
}

/// Preserve collected predispatch evidence without retaining live receipt or callback resources.
struct PreventedInput {
    submission_id: SubmissionId,
    attempt_id: forge_provider_api::SendAttemptId,
}

/// Distinguish reserved input from a send stopped by an exchange fence.
enum ReservationOrigin {
    PreparedForeground,
    Execution,
}

/// Prove the exact thread-issued cancellation generation collected for configuration replacement.
#[derive(Clone)]
pub(crate) struct ExchangeCollection {
    scope: InvocationScope,
    fence_id: forge_provider_api::OperationId,
    pub(crate) withdrawn: Option<forge_provider_api::CoveredInput>,
    commands: mpsc::Sender<Command>,
}

/// Return the thread-confirmed collection proof for a configuration change.
struct CancellationReply {
    collection: ExchangeCollection,
    progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
    reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
}

impl CancellationReply {
    /// Publish collection proof only after the thread establishes successful cancellation collection.
    fn complete(self, result: Result<(), ProviderError>) {
        self.complete_with_withdrawal(result.map(|()| None));
    }

    /// Attach native withdrawal to positive collection, after validation by the thread.
    fn complete_with_withdrawal(
        self,
        result: Result<Option<forge_provider_api::CoveredInput>, ProviderError>,
    ) {
        let Self {
            mut collection,
            progress: _,
            reply,
        } = self;
        let _ = reply.send(result.map(|withdrawn| {
            collection.withdrawn = withdrawn;
            collection
        }));
    }
}

/// Distinguish a proven unsent input from native work that still requires collection.
enum CancellationKind {
    Prevented(PreventedInput),
    Native,
}

impl ThreadHandle {
    /// Reserve the prepared input before the session schedules the foreground turn.
    pub(crate) fn reserve_invocation(
        &self,
        scope: InvocationScope,
        submission: Arc<crate::session::provider::submission::Submission>,
    ) -> Result<(), ProviderError> {
        if scope.thread() != self.thread || !self.healthy.load(Ordering::Acquire) {
            return Err(protocol("prepared reservation has no live thread"));
        }
        let record = submission
            .record()
            .map_err(crate::session::provider::submission::submission_error)?;
        if record.request.thread()? != self.thread
            || !matches!(
                record.send_state,
                crate::session::provider::submission::SubmissionStatus::Prepared
                    | crate::session::provider::submission::SubmissionStatus::Cancelled
            )
        {
            return Err(ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::WrongInvocation,
            ));
        }
        self.commands
            .try_send(Command::ReserveInvocation {
                scope,
                reservation: InputReservation {
                    submission,
                    attempt_id: record.attempt_id.clone(),
                },
            })
            .map_err(|_| {
                ProviderError::failure(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Rejected,
                )
            })
    }
    /// Authorize an explicit configuration replacement after the prior exchange's native and host collection.
    pub(crate) async fn resume_exchange(
        &self,
        collection: ExchangeCollection,
    ) -> Result<(), ProviderError> {
        if collection.scope.thread() != self.thread
            || !self.commands.same_channel(&collection.commands)
        {
            return Err(protocol(
                "configuration replacement belongs to another thread",
            ));
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::ResumeExchange { collection, reply })
            .await
            .map_err(|_| protocol("provider thread closed before configuration replacement"))?;
        response
            .await
            .map_err(|_| protocol("provider thread lost configuration replacement result"))?
    }
    /// Stop the host continuation scheduler and cancel the exact active attempt of this exchange.
    pub(crate) async fn cancel_exchange(
        &self,
        scope: InvocationScope,
    ) -> Result<(), ProviderError> {
        self.collect_exchange(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            None,
        )
        .await
        .map(drop)
    }

    /// Release a stopped exchange that the session thread already committed and will never settle.
    ///
    /// The exchange's invocations leave the thread once their native work reaches a terminal
    /// state, without a settlement commit, so the next exchange can start on the same provider
    /// process. Call this before cancelling the exchange, so a cancellation that cannot prove
    /// the provider idle answers the returned release instead of failing the observation.
    /// The release resolves when the exchange owns no invocation.
    pub(crate) async fn abandon_exchange(
        &self,
        exchange: crate::session::provider::ExchangeId,
    ) -> Result<ExchangeRelease, ProviderError> {
        let (reply, response) = oneshot::channel();
        let (admitted, admission) = oneshot::channel();
        self.commands
            .send(Command::AbandonExchange {
                exchange,
                admitted,
                reply,
            })
            .await
            .map_err(|_| protocol("provider thread closed before exchange release"))?;
        // The caller interrupts only after the thread confirms abandonment.
        admission
            .await
            .map_err(|_| protocol("provider thread closed before exchange release"))??;
        Ok(ExchangeRelease(response))
    }

    /// Collect the actual latest scheduled attempt and retain its exact cancellation generation proof.
    pub(crate) async fn collect_exchange(
        &self,
        scope: InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
    ) -> Result<ExchangeCollection, ProviderError> {
        if scope.thread() != self.thread {
            return Err(protocol("exchange cancellation belongs to another thread"));
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::CancelExchange {
                scope,
                input,
                progress,
                reply,
            })
            .await
            .map_err(|_| protocol("provider thread closed before exchange cancellation"))?;
        response
            .await
            .map_err(|_| protocol("provider thread lost exchange cancellation result"))?
    }
    /// Prove that this thread admitted a scope even after its native settlement was published.
    pub(crate) fn admitted_invocation(
        &self,
        scope: &InvocationScope,
    ) -> Result<bool, ProviderError> {
        if scope.thread() != self.thread {
            return Ok(false);
        }
        self.admitted
            .lock()
            .map(|scopes| scopes.contains_key(scope))
            .map_err(|_| protocol("admitted scope snapshot poisoned"))
    }

    /// Get the owed inputs offered with an exact admitted invocation.
    pub(crate) fn pending_message_ids(
        &self,
        scope: &InvocationScope,
    ) -> Result<Arc<[String]>, ProviderError> {
        if scope.thread() != self.thread {
            return Err(protocol("pending input evidence belongs to another thread"));
        }
        self.admitted
            .lock()
            .map_err(|_| protocol("admitted scope snapshot poisoned"))?
            .get(scope)
            .cloned()
            .ok_or_else(|| protocol("pending input evidence has no admitted invocation"))
    }
    /// Get the retained thread's currently admitted scope for an explicit host exchange cancellation.
    pub(crate) fn active_invocation_scope(&self) -> Result<Option<InvocationScope>, ProviderError> {
        self.activity
            .lock()
            .map(|scope| scope.clone())
            .map_err(|_| protocol("activity snapshot poisoned"))
    }
    /// Get the provider ID attached to saved submissions.
    pub(crate) fn provider_id(&self) -> crate::session::provider::ProviderId {
        self.provider.descriptor().kind.clone()
    }
    /// Check whether the retained driver can still accept work.
    pub(crate) async fn is_healthy(&self) -> bool {
        if self.provider.session_lost() || !self.healthy.load(Ordering::Acquire) {
            return false;
        }
        match &*self.task.lock().await {
            ThreadTask::Running(task) => !task.is_finished(),
            ThreadTask::Closed | ThreadTask::Failed(_) => false,
        }
    }

    /// Mark the native stream closure as intentional before shutting its provider down.
    pub(crate) fn begin_orderly_shutdown(&self) {
        self.healthy.store(false, Ordering::Release);
        self.orderly_shutdown.store(true, Ordering::Release);
    }

    /// Check whether a forced stop should skip native settlement.
    pub(crate) fn forced_stop_requested(&self) -> bool {
        self.forced_stop.is_cancelled()
    }

    /// Stop the event reader before closing its provider thread.
    ///
    /// Announce the stop before dropping the event stream so the relay leaves
    /// session closure to the caller.
    pub(crate) fn begin_forced_stop(&self) {
        self.begin_orderly_shutdown();
        self.stream_stop.announce();
        self.forced_stop.cancel();
    }

    /// Drain the thread and retry any previously failed cleanup on the same binding.
    pub(crate) async fn close(&self) -> Result<(), ProviderError> {
        let mut task = self.task.lock().await;
        let result = match &mut *task {
            ThreadTask::Closed => return Ok(()),
            ThreadTask::Running(handle) => {
                let _ = self.commands.send(Command::Close).await;
                handle.await.unwrap_or_else(|error| Err(thread_join_error(error)))
            }
            ThreadTask::Failed(previous) => {
                let report = cleanup::close_failed_binding(
                    self.provider.clone(),
                    self.thread.clone(),
                    self.observer.clone(),
                    previous.observation().clone(),
                    None,
                )
                .await;
                if report.collected() {
                    Ok(())
                } else {
                    Err(Arc::new(report))
                }
            }
        };
        match result {
            Ok(()) => {
                *task = ThreadTask::Closed;
                Ok(())
            }
            Err(report) => {
                *task = ThreadTask::Failed(report.clone());
                Err(ProviderError::Cleanup(report))
            }
        }
    }

    /// Register a control on the original invocation before sending its native request.
    pub(crate) async fn steer(
        &self,
        scope: InvocationScope,
        input: crate::session::provider::SteeringInput,
        publication: Option<Arc<tokio::sync::Notify>>,
    ) -> Result<(), ProviderError> {
        if scope.thread() != self.thread {
            return Err(protocol("steering belongs to another provider thread"));
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::Steer {
                scope,
                input,
                publication,
                reply,
            })
            .await
            .map_err(|_| protocol("provider thread is no longer available"))?;
        response
            .await
            .map_err(|_| protocol("provider thread closed before steering acknowledgment"))?
    }

    /// Admit an attempt and return its native-ready preview without releasing host ownership.
    pub(crate) async fn run_until_ready(
        &self,
        request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<NativeReady, ProviderError> {
        self.submit_until_ready(request, sink, store, None, None)
            .await
    }

    /// Preserve the prepared request when revision validation rejects before admission.
    pub(crate) async fn continue_attempt(
        &self,
        ticket: &SettlementTicket,
        mut request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<ContinuationAttempt, ProviderError> {
        let supplied = sink.invocation_scope()?;
        if !self.commands.same_channel(&ticket.commands)
            || supplied.thread_id() != ticket.scope.thread_id()
            || supplied.exchange_id != ticket.scope.exchange_id
        {
            return Err(protocol(
                "continuation ticket belongs to another invocation or generation",
            ));
        }
        // A successor has a new receipt and scope; the predecessor's handoff cannot authorize it.
        request.send_tracker = super::super::SendTracker::default();
        let (stale, mut rejected) = oneshot::channel();
        let result = self
            .submit_until_ready(
                request,
                sink,
                store,
                Some((
                    ticket.scope.clone(),
                    ticket.revision,
                    ticket.updates_revision,
                    ticket.nonce,
                )),
                Some(stale),
            )
            .await;
        if let Ok(request) = rejected.try_recv() {
            return Ok(ContinuationAttempt::Stale(Box::new(request)));
        }
        result.map(|ready| ContinuationAttempt::Ready(Box::new(ready)))
    }

    /// Prepare durable input before either initial or same-invocation admission.
    async fn submit_until_ready(
        &self,
        mut request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
        continuation: Option<(InvocationScope, u64, u64, u64)>,
        stale: Option<oneshot::Sender<ProviderRequest>>,
    ) -> Result<NativeReady, ProviderError> {
        let scope = sink.invocation_scope()?.clone();
        if request.thread()? != self.thread || scope.thread() != self.thread {
            return Err(protocol("execution request belongs to another thread"));
        }
        if request.submission.is_none() {
            request.submission = Some(
                store.prepare(&request, self.provider.descriptor().kind.clone())
                    .map_err(|_| protocol("provider input reservation failed"))?,
            );
        }
        let context = request.control_context.get_or_insert_with(|| {
            crate::session::tools::ControlTurnContext::inactive(request.mode)
        });
        if continuation.is_none() {
            context.turn_updates.begin_attempt()?;
        }
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::new();
        self.commands
            .send(Command::StartTurn {
                request: Box::new(request),
                scope,
                sink,
                continuation,
                stale,
                abandoned: waiter.abandonment(),
                reply,
            })
            .await
            .map_err(|_| protocol("provider thread is no longer available"))?;
        let result = response
            .await
            .map_err(|_| protocol("provider thread closed before reporting a result"))?;
        waiter.release();
        result
    }

    /// Await a fresh preview after a stale settlement token.
    pub(crate) async fn wait_ready(
        &self,
        scope: InvocationScope,
    ) -> Result<NativeReady, ProviderError> {
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::new();
        self.commands
            .send(Command::WaitReady {
                scope,
                abandoned: waiter.abandonment(),
                reply,
            })
            .await
            .map_err(|_| protocol("provider thread is no longer available"))?;
        let result = response
            .await
            .map_err(|_| protocol("provider thread closed before readiness"))?;
        waiter.release();
        result
    }
}

impl Drop for ThreadHandle {
    fn drop(&mut self) {
        if let ThreadTask::Running(task) = self.task.get_mut() {
            task.abort();
        }
    }
}

fn thread_join_error(error: tokio::task::JoinError) -> Arc<ObservationCleanupError> {
    let cause = crate::session::provider::lifecycle_error::classify_source(
        forge_provider_api::error::ProviderOperation::TurnStart,
        &error,
    );
    Arc::new(ObservationCleanupError::new(
        ExecutionError::EventStreamClosed,
        None,
        None,
        Some(ProviderCleanupError::Failed(Box::new(cause))),
    ))
}

mod cleanup;
mod thread_loop;
pub(super) use thread_loop::open;

