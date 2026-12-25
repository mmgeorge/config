//! Run the provider's event stream and commands for a single thread.
use crate::session::provider::lifecycle_error::turn_protocol_error;
use crate::session::provider::{
    ThreadScope,
    submission::{SendAttempt, Submission},
};
use crate::error::SettlementError;

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, Weak};

use tokio::sync::{mpsc, oneshot};
use tokio::task::{JoinHandle, JoinSet};

use forge_provider_api::error::{ExecutionCleanupError, ProviderCleanupError};
use forge_provider_api::lifecycle::{ExecutionError, SubmissionId};
use forge_provider_api::{ProviderConnectionEvent, ProviderEvent as NativeEvent, TurnEvent};

use super::{SettlementStatus, InvocationLedger, SendState};
use crate::session::provider::events::{NativeEventSource, QueueItem};
use crate::session::provider::{
    HarnessEvent, HarnessEventSink, TurnUpdates, InvocationScope, Provider, ProviderError,
    ProviderPrompt, ThreadIdentity, TurnReport, TurnId, TurnUpdate,
};

type AdmittedInvocationMap = Mutex<HashMap<InvocationScope, Arc<[String]>>>;
type TurnReply = oneshot::Sender<Result<PromptReply, ProviderError>>;

/// Return the native result and revision before the caller takes settlement authority.
enum PromptReply {
    Ready {
        report: TurnReportDetails,
        revision: SettlementRevision,
        batches: Vec<TurnUpdate>,
    },
    Stale(Box<ProviderPrompt>),
}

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
    session_events: Arc<super::EventQueue>,
    task: tokio::sync::Mutex<ThreadTask>,
    activity: Arc<Mutex<Option<InvocationScope>>>,
    admitted: Arc<AdmittedInvocationMap>,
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
    pub(crate) batches: Vec<TurnUpdate>,
}

/// A finished provider call or an unsent prompt whose prior revision changed.
pub(crate) enum PromptResult {
    Finished(NativeReady),
    /// A stale revision leaves the prepared prompt and its tools available for another attempt.
    Stale(Box<ProviderPrompt>),
}

impl PromptResult {
    fn into_ready(self) -> Result<NativeReady, ProviderError> {
        match self {
            Self::Finished(ready) => Ok(ready),
            Self::Stale(_) => Err(turn_protocol_error()),
        }
    }
}

/// Retain the merged result and terminal facts used by the session.
struct TurnReportDetails {
    outcome: Result<TurnReport, ProviderError>,
    unanswered_denial: Option<forge_provider_api::SanitizedMessage>,
    terminal_failure: Option<forge_provider_api::ProviderOperationError>,
}

/// Own exclusive settlement authority for one revision, with idempotent acknowledgment.
pub(crate) struct SettlementTicket {
    /// Failure reported by a covered native turn, before any host-side error override.
    pub(crate) terminal_failure: Option<forge_provider_api::ProviderOperationError>,
    revision: SettlementRevision,
    waiter: ReadinessWaiter,
    commands: mpsc::Sender<Command>,
}

/// Identify the invocation and its exact native and host update revisions.
#[derive(Clone)]
struct SettlementRevision {
    scope: InvocationScope,
    invocation_revision: u64,
    updates_revision: u64,
    nonce: u64,
}

/// Release settlement rights if the caller drops its wait or the ticket it receives.
#[derive(Default)]
struct ReadinessWaiter {
    abandoned: Arc<AtomicBool>,
}

impl ReadinessWaiter {
    fn abandon(&self) {
        self.abandoned.store(true, Ordering::Release);
    }
}

impl Drop for ReadinessWaiter {
    fn drop(&mut self) {
        self.abandon();
    }
}

impl SettlementTicket {
    /// Retire this preview while retaining the token until a newer readiness result is owned.
    pub(crate) fn retire_for_refresh(&self) {
        self.waiter.abandon();
    }

    /// Acknowledge the reviewed turn and tool update revisions exactly once.
    pub(crate) async fn acknowledge(&self) -> Result<(), SettlementError> {
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::AcknowledgeSettlement {
                revision: self.revision.clone(),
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
            .map_err(|_| turn_protocol_error())?
    }
}

enum ThreadTask {
    Running(JoinHandle<Result<(), Arc<ExecutionCleanupError>>>),
    Closed,
    Failed(Arc<ExecutionCleanupError>),
}

enum Command {
    Close,
    ReserveInvocation {
        scope: InvocationScope,
        reservation: SendAttempt,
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
        submission: Arc<Submission>,
        editor_ready: Option<Arc<tokio::sync::Notify>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    StartTurn {
        prompt: Box<ProviderPrompt>,
        scope: InvocationScope,
        sink: HarnessEventSink,
        prior_revision: Option<SettlementRevision>,
        abandoned: Arc<AtomicBool>,
        reply: TurnReply,
    },
    WaitReady {
        scope: InvocationScope,
        abandoned: Arc<AtomicBool>,
        reply: TurnReply,
    },
    AcknowledgeSettlement {
        revision: SettlementRevision,
        reply: oneshot::Sender<Result<(), SettlementError>>,
    },
}

/// Preserve collected predispatch evidence without retaining live receipt or callback resources.
struct PreventedInput {
    submission_id: SubmissionId,
    attempt_id: forge_provider_api::SendAttemptId,
}

/// Distinguish reserved input from a send stopped by an exchange fence.
enum ReservationOrigin {
    PreparedInput,
    Execution,
}

/// Prove that the thread collected the Stop currently blocking the exchange.
#[derive(Clone)]
pub(crate) struct ExchangeCollection {
    fence: Arc<InvocationScope>,
    pub(crate) withdrawn: Option<forge_provider_api::CoveredInput>,
    /// Identity of the thread that issued the fence, without keeping it alive.
    thread_admissions: Weak<AdmittedInvocationMap>,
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
    /// Reserve the prepared input before the session schedules the provider turn.
    pub(crate) fn reserve_invocation(
        &self,
        scope: InvocationScope,
        submission: Arc<Submission>,
    ) -> Result<(), ProviderError> {
        if scope.thread() != self.thread || !self.healthy.load(Ordering::Acquire) {
            return Err(turn_protocol_error());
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
                reservation: SendAttempt {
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
        if collection.fence.thread() != self.thread
            || !std::ptr::eq(
                Arc::as_ptr(&self.admitted),
                collection.thread_admissions.as_ptr(),
            )
        {
            return Err(turn_protocol_error());
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::ResumeExchange { collection, reply })
            .await
            .map_err(|_| turn_protocol_error())?;
        response
            .await
            .map_err(|_| turn_protocol_error())?
    }
    /// Stop pending input and cancel the exact active attempt of this exchange.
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
    /// the provider idle answers the returned release instead of failing the event drain.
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
            .map_err(|_| turn_protocol_error())?;
        // The caller interrupts only after the thread confirms abandonment.
        admission
            .await
            .map_err(|_| turn_protocol_error())??;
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
            return Err(turn_protocol_error());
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
            .map_err(|_| turn_protocol_error())?;
        response
            .await
            .map_err(|_| turn_protocol_error())?
    }
    /// Get the pending inputs for a follow-up admitted on this thread and exchange.
    pub(crate) fn admitted_inputs(
        &self,
        current: &InvocationScope,
        candidate: &InvocationScope,
    ) -> Result<Option<Arc<[String]>>, ProviderError> {
        if candidate.thread() != self.thread
            || candidate.thread_id() != current.thread_id()
            || candidate.exchange_id != current.exchange_id
        {
            return Ok(None);
        }
        let admitted = self.admitted.lock()
            .map_err(|_| turn_protocol_error())?;
        Ok(admitted.get(candidate).cloned())
    }

    /// Get the retained thread's currently admitted scope for an explicit host exchange cancellation.
    pub(crate) fn active_invocation_scope(&self) -> Result<Option<InvocationScope>, ProviderError> {
        self.activity
            .lock()
            .map(|scope| scope.clone())
            .map_err(|_| turn_protocol_error())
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
                    self.session_events.clone(),
                    previous.execution_error().clone(),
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

    /// Send input to the invocation that accepted steering.
    pub(crate) async fn steer(
        &self,
        scope: InvocationScope,
        submission: Arc<Submission>,
        editor_ready: Option<Arc<tokio::sync::Notify>>,
    ) -> Result<(), ProviderError> {
        if scope.thread() != self.thread {
            return Err(turn_protocol_error());
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::Steer {
                scope,
                submission,
                editor_ready,
                reply,
            })
            .await
            .map_err(|_| turn_protocol_error())?;
        response
            .await
            .map_err(|_| turn_protocol_error())?
    }

    /// Admit an attempt and return its native-ready preview without releasing host ownership.
    pub(crate) async fn run_until_ready(
        &self,
        prompt: ProviderPrompt,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<NativeReady, ProviderError> {
        self.submit_until_ready(prompt, sink, store, None)
            .await?
            .into_ready()
    }

    /// Preserve the prepared prompt when revision validation rejects before admission.
    pub(crate) async fn run_follow_up(
        &self,
        ticket: &SettlementTicket,
        mut prompt: ProviderPrompt,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<PromptResult, ProviderError> {
        let supplied = sink.invocation_scope()?;
        let revision = &ticket.revision;
        if !self.commands.same_channel(&ticket.commands)
            || supplied.thread_id() != revision.scope.thread_id()
            || supplied.exchange_id != revision.scope.exchange_id
        {
            return Err(turn_protocol_error());
        }
        // A successor has a new receipt and scope; the predecessor's handoff cannot authorize it.
        prompt.request.send_tracker = super::super::SendTracker::default();
        self.submit_until_ready(prompt, sink, store, Some(revision.clone()))
            .await
    }

    /// Prepare durable input before starting a prompt or its follow-up.
    async fn submit_until_ready(
        &self,
        mut prompt: ProviderPrompt,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
        prior_revision: Option<SettlementRevision>,
    ) -> Result<PromptResult, ProviderError> {
        let scope = sink.invocation_scope()?.clone();
        if prompt.request.thread()? != self.thread || scope.thread() != self.thread {
            return Err(turn_protocol_error());
        }
        if prompt.request.submission.is_none() {
            prompt.request.submission = Some(
                store.prepare(&prompt.request, self.provider.descriptor().kind.clone())
                    .map_err(|_| turn_protocol_error())?,
            );
        }
        if prior_revision.is_none() {
            prompt.tools.turn_updates.begin_attempt()?;
        }
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::default();
        self.commands
            .send(Command::StartTurn {
                prompt: Box::new(prompt),
                scope,
                sink,
                prior_revision,
                abandoned: waiter.abandoned.clone(),
                reply,
            })
            .await
            .map_err(|_| turn_protocol_error())?;
        let reply = response
            .await
            .map_err(|_| turn_protocol_error())??;
        Ok(self.take_reply(reply, waiter))
    }

    /// Await a fresh preview after a stale settlement token.
    pub(crate) async fn wait_ready(
        &self,
        scope: InvocationScope,
    ) -> Result<NativeReady, ProviderError> {
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::default();
        self.commands
            .send(Command::WaitReady {
                scope,
                abandoned: waiter.abandoned.clone(),
                reply,
            })
            .await
            .map_err(|_| turn_protocol_error())?;
        let reply = response
            .await
            .map_err(|_| turn_protocol_error())??;
        self.take_reply(reply, waiter).into_ready()
    }

    fn take_reply(&self, reply: PromptReply, waiter: ReadinessWaiter) -> PromptResult {
        match reply {
            PromptReply::Stale(prompt) => PromptResult::Stale(prompt),
            PromptReply::Ready { report, revision, batches } => {
                PromptResult::Finished(NativeReady {
                    unanswered_denial: report.unanswered_denial,
                    outcome: report.outcome,
                    ticket: SettlementTicket {
                        terminal_failure: report.terminal_failure,
                        revision,
                        waiter,
                        commands: self.commands.clone(),
                    },
                    batches,
                })
            }
        }
    }
}

impl Drop for ThreadHandle {
    fn drop(&mut self) {
        if let ThreadTask::Running(task) = self.task.get_mut() {
            task.abort();
        }
    }
}

fn thread_join_error(error: tokio::task::JoinError) -> Arc<ExecutionCleanupError> {
    let cause = crate::session::provider::lifecycle_error::classify_source(
        forge_provider_api::error::ProviderOperation::TurnStart,
        &error,
    );
    Arc::new(ExecutionCleanupError::new(
        ExecutionError::EventStreamClosed,
        None,
        None,
        Some(ProviderCleanupError::Failed(Box::new(cause))),
    ))
}

mod cleanup;
mod thread_loop;
pub(super) use thread_loop::open;

