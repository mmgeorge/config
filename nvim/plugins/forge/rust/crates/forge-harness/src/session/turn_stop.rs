//! Stop the running turn for a command, queued input or shutdown.
//!
//! [`stop_turn`] is the whole operation, in order. It runs as one job, and its owner applies each
//! change to the session from the session loop. An owner that gives up hands the job to
//! [`StoppedWork`], which finishes the provider work and refuses any further change except a
//! [`StopSteps::record`].

mod stopped_work;

use std::collections::VecDeque;
use std::sync::Arc;

use crate::session::EditorUpdate;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, mpsc, oneshot};
use tokio::task::JoinHandle;

use super::command::{CommandError, CommandId, InputRevision};
use super::exchange::{StopUpdate, pending_close::PendingClose};
use super::failure::{OperationError, StopError};

use super::provider::threads::ExchangeCollection as CollectedTurn;
use super::provider::{
    ExchangeId, InvocationScope, ProviderError, ProviderReadGuard, ThreadIdentity, ThreadScope,
};
use super::provider_slot::{ProviderPermit, ProviderSlot};
use super::services::{SessionServices, StopResources};
use super::turn_interrupt::TurnInterrupt;
use super::updates::{PendingCleanup, SessionUpdate, SessionUpdateStream};
use super::{Exchange, ExchangeActivity, ExchangeEvent, InputRequest, Session, StopReason};
pub(super) use stopped_work::StoppedWork;

/// Report whether Stop still needs to wait for a provider turn.
#[derive(Clone)]
pub(super) enum TurnStatus {
    /// A provider turn is running.
    Running(InvocationScope),
    /// Harness is working locally before starting the provider.
    Local,
    /// No turn is running.
    Idle,
    /// Earlier cleanup failed, so the turn's state is unknown.
    Blocked,
}

/// Choose whether a settings change must stop active checks.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum CheckCollectionPolicy {
    Preserve,
    Collect,
}

/// Why the turn is stopping, which decides what happens to its exchange.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum StopPurpose {
    /// Close the exchange.
    Cancel,
    /// Change settings, then resume the exchange.
    Reconfigure { checks: CheckCollectionPolicy },
    /// Restart the turn with new steering while its checks keep running.
    Steer,
    /// Restart the turn with a new write scope after its tools finished.
    WriteScope,
}

impl StopPurpose {
    fn reason(self) -> StopReason {
        if self == Self::Cancel {
            StopReason::Cancel
        } else {
            StopReason::Pause
        }
    }

    fn stops_checks(self) -> bool {
        matches!(
            self,
            Self::Cancel
                | Self::Reconfigure {
                    checks: CheckCollectionPolicy::Collect
                }
        )
    }

    /// Get the label an exchange keeps after its turn stops, or `None` to clear it.
    ///
    /// A pausing command clears the label when it resumes or closes the exchange. If that command
    /// already failed, nothing else would.
    fn label(self, owner_waiting: bool) -> Option<super::ExchangeCollection> {
        (self == Self::Cancel || owner_waiting).then_some(super::ExchangeCollection::Settling)
    }
}

/// Pause the turn, but keep its checks running.
pub(super) const PAUSE: StopPurpose = StopPurpose::Reconfigure {
    checks: CheckCollectionPolicy::Preserve,
};

const PAUSE_LIMIT: std::time::Duration = std::time::Duration::from_secs(30);
const CANCEL_SLOW_AFTER: std::time::Duration = std::time::Duration::from_secs(10);
const CANCEL_LIMIT: std::time::Duration = std::time::Duration::from_secs(30);
const CLOSE_SLOW_AFTER: std::time::Duration = std::time::Duration::from_secs(30);
const CLOSE_LIMIT: std::time::Duration = std::time::Duration::from_secs(120);

pub(super) enum StopOutcome {
    Cancelled,
    /// The exchange can resume, unless it was paused or finished before the stop.
    Paused {
        exchange: Option<ExchangeId>,
    },
}

/// Report whether the owner must wait for more work or can continue.
pub(super) enum StopProgress<T = StopOutcome> {
    Waiting { events: Vec<EditorUpdate> },
    Finished(T),
}

/// The next thing the owner must apply or report.
pub(super) enum StopEvent<T = StopOutcome> {
    /// The first change, which selects the turn to interrupt.
    Begin(StopChange),
    Change(StopChange),
    /// Start the replacement turn. Input that was already queued can join it first.
    Replace(StopChange),
    /// Save a result that must not be lost, even when nobody waits for the job any more.
    Record(Record),
    TurnEnded,
    /// Report progress once while the stop continues.
    Slow,
    Overdue,
    Finished(Result<T, OperationError>),
}

impl<T> StopEvent<T> {
    /// Get the log label, without provider or caller text.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Begin(_) => "stop_begin",
            Self::Change(_) => "stop_change",
            Self::Replace(_) => "stop_replace_turn",
            Self::Record(_) => "stop_record",
            Self::TurnEnded => "stop_turn_ended",
            Self::Slow => "stop_slow",
            Self::Overdue => "stop_overdue",
            Self::Finished(_) => "stop_finished",
        }
    }
}

/// A running stop, polled by the command, input or shutdown that needs the turn to end.
///
/// A command can continue the same job after the stop and return its own result.
pub(super) struct TurnStop<T = StopOutcome> {
    source: StopSource,
    /// `None` while the job has no limit of its own.
    timing: Option<StopTiming>,
    steps: mpsc::Receiver<StopStep>,
    /// The job waits for the session loop to finish the interrupted turn.
    turn_end: Option<oneshot::Sender<()>>,
    /// `None` once the job has returned its result.
    job: Option<JoinHandle<Result<T, OperationError>>>,
    /// The turn this job started and whose acceptance it can wait for.
    started: Option<(uuid::Uuid, oneshot::Sender<()>)>,
    /// Results that storage has not accepted yet.
    unrecorded: Vec<Save>,
    session_closing: bool,
    selected: SelectedTurn,
}

/// A turn that a job opened for the session loop to run.
pub(super) struct NewTurn {
    pub(super) id: uuid::Uuid,
    pub(super) request: InputRequest,
    pub(super) updates: SessionUpdateStream,
    pub(super) provider_permit: ProviderPermit,
}

/// The job's side of a turn it opened.
pub(super) struct StartedTurn {
    pub(super) submission: Arc<super::provider::submission::Submission>,
    acceptance: tokio::sync::watch::Receiver<bool>,
    not_started: oneshot::Receiver<()>,
}

impl StartedTurn {
    /// Wait until the provider accepts the prompt. Return false if the turn ended first.
    pub(super) async fn accepted(&mut self) -> bool {
        tokio::select! {
            biased;
            accepted = self.acceptance.wait_for(|accepted| *accepted) => return accepted.is_ok(),
            _ = &mut self.not_started => {}
        }
        // The turn can report its acceptance and its end together.
        *self.acceptance.borrow()
    }
}

/// A paused provider turn whose thread still belongs to its exchange.
pub(super) struct PausedTurn {
    interrupt: Arc<TurnInterrupt>,
    turn: CollectedTurn,
}

impl PausedTurn {
    /// Let the exchange send again.
    pub(super) async fn resume(self) -> Result<(), ProviderError> {
        self.interrupt.resume(self.turn).await
    }
}

/// What the stop has selected and saved so far. It outlives the job if the owner gives up.
struct SelectedTurn {
    purpose: StopPurpose,
    phase: StopPhase,
    /// Whether the user can stop the command itself.
    can_stop: bool,
    provider_guard: Option<ProviderReadGuard>,
    permit: Option<OwnedSemaphorePermit>,
    exchange: Option<StoppedExchange>,
    interrupt: Option<Arc<TurnInterrupt>>,
    /// Checks, approvals and the provider have stopped.
    collected: bool,
    /// Lets the same thread continue the exchange after a pause.
    collected_turn: Option<CollectedTurn>,
    /// The cancelled exchange, until its final checkpoint is saved.
    closing: Option<Arc<Exchange>>,
    /// The error that ended the job.
    failure: Option<ProviderError>,
    /// Updates for the turn that the session loop still runs.
    turn_events: VecDeque<ExchangeEvent>,
    /// Updates for the editor.
    updates: Vec<SessionUpdate>,
    new_turn: Option<NewTurn>,
}

/// How far the stop of the current turn has come.
#[derive(Clone, Copy, PartialEq, Eq)]
enum StopPhase {
    NotBegun,
    Stopping,
    /// The paused exchange can resume.
    Stopped,
}

/// Remember whether the exchange could continue before the stop paused it.
struct StoppedExchange {
    id: ExchangeId,
    can_resume: bool,
}

impl StoppedExchange {
    fn new(exchange: &Exchange) -> Self {
        Self {
            id: exchange.id.as_str().into(),
            can_resume: !matches!(
                exchange.activity(),
                ExchangeActivity::Paused | ExchangeActivity::Settled,
            ),
        }
    }
}

impl TurnStop {
    /// Stop the turn for a command. Count its deadline from `admitted_at`.
    pub(super) fn for_command(
        id: CommandId,
        purpose: StopPurpose,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        permit: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        Self::start(
            StopSource::Command(id),
            purpose,
            services,
            provider_guard,
            permit,
            admitted_at,
        )
    }

    pub(super) fn for_shutdown(services: &SessionServices) -> Self {
        Self::start(
            StopSource::Shutdown(uuid::Uuid::new_v4()),
            StopPurpose::Cancel,
            services,
            None,
            None,
            tokio::time::Instant::now(),
        )
    }

    fn start(
        source: StopSource,
        purpose: StopPurpose,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        permit: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        let permit = match permit {
            // The command that queued this steering already waited for the lock.
            _ if purpose == StopPurpose::Steer => CommandPermit::Held(permit),
            Some(permit) => CommandPermit::Held(Some(permit)),
            None => CommandPermit::Acquire(services.command_lock.clone()),
        };
        let timing = StopTiming::new(&source, purpose, admitted_at);
        Self::run(source, purpose, Some(timing), |steps| async move {
            Ok(stop_turn(&steps, purpose, permit, provider_guard).await?)
        })
    }
}

impl<T: Send + 'static> TurnStop<T> {
    /// Run a command that starts by cancelling the turn.
    pub(super) fn cancel_for<F: Future<Output = Result<T, OperationError>> + Send + 'static>(
        id: CommandId,
        job: impl FnOnce(StopSteps) -> F,
    ) -> Self {
        let source = StopSource::Command(id);
        let timing = StopTiming::new(&source, StopPurpose::Cancel, tokio::time::Instant::now());
        Self::run(source, StopPurpose::Cancel, Some(timing), job)
    }

    /// Run a command that pauses the turn only if its change needs that.
    pub(super) fn change_for<F: Future<Output = Result<T, OperationError>> + Send + 'static>(
        id: CommandId,
        deadline: Option<tokio::time::Instant>,
        job: impl FnOnce(StopSteps) -> F,
    ) -> Self {
        let timing = deadline.map(|deadline| StopTiming::for_work(deadline, job_deadline));
        Self::run(StopSource::Command(id), PAUSE, timing, job)
    }

    /// Prepare queued input, pausing the turn before it.
    pub(super) fn prepare_input<F: Future<Output = Result<T, OperationError>> + Send + 'static>(
        input: InputRevision,
        job: impl FnOnce(StopSteps) -> F,
    ) -> Self {
        Self::run(StopSource::Input(input), PAUSE, None, job)
    }

    fn run<F: Future<Output = Result<T, OperationError>> + Send + 'static>(
        source: StopSource,
        purpose: StopPurpose,
        timing: Option<StopTiming>,
        job: impl FnOnce(StopSteps) -> F,
    ) -> Self {
        // The single job waits for each reply before it asks for the next change.
        let (sender, steps) = mpsc::channel(1);
        let job = tokio::spawn(job(StopSteps(sender)));
        Self {
            timing,
            source,
            steps,
            turn_end: None,
            job: Some(job),
            started: None,
            unrecorded: Vec::new(),
            session_closing: false,
            selected: SelectedTurn::new(purpose),
        }
    }

    /// Wait for the next event while the session keeps processing input and provider output.
    pub(super) async fn next(&mut self, status: TurnStatus) -> StopEvent<T> {
        let Some(report_at) = self.timing.as_ref().map(StopTiming::next_at) else {
            return self.next_step(status).await;
        };
        tokio::select! {
            biased;
            event = self.next_step(status) => event,
            () = tokio::time::sleep_until(report_at) => {
                self.timing.as_ref().expect("checked above").event()
            }
        }
    }

    /// Wait for the job's next request or result, however long it takes.
    pub(super) async fn next_step(&mut self, status: TurnStatus) -> StopEvent<T> {
        loop {
            if let Some(reply) = &mut self.turn_end {
                if matches!(status, TurnStatus::Idle | TurnStatus::Blocked) {
                    return StopEvent::TurnEnded;
                }
                // A job that also waits for something else can stop waiting for the turn.
                reply.closed().await;
                self.turn_end = None;
            }
            match self.steps.recv().await {
                Some(StopStep::Begin(change)) => return StopEvent::Begin(change),
                Some(StopStep::Change(change)) => return StopEvent::Change(change),
                Some(StopStep::Replace(change)) => return StopEvent::Replace(change),
                Some(StopStep::Record(record)) => return StopEvent::Record(record),
                Some(StopStep::WaitForTurnEnd(reply)) => self.turn_end = Some(reply),
                None => {
                    let Some(job) = &mut self.job else {
                        return std::future::pending().await;
                    };
                    let result = job
                        .await
                        .unwrap_or_else(|error| Err(OperationError::WorkerFailed(error)));
                    self.job = None;
                    return StopEvent::Finished(result);
                }
            }
        }
    }

    /// Apply an event while the session loop holds the session.
    pub(super) fn update(
        &mut self,
        event: StopEvent<T>,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<StopProgress<T>, OperationError> {
        let mut events = Vec::new();
        match event {
            StopEvent::Begin(change) | StopEvent::Change(change) | StopEvent::Replace(change) => {
                change(&mut StopScope {
                    live,
                    services,
                    status,
                    source: &self.source,
                    session_closing: self.session_closing,
                    started: &mut self.started,
                    selected: &mut self.selected,
                    timing: &mut self.timing,
                    events: &mut events,
                })
            }
            StopEvent::Record(record) => self.record(record, live, services)?,
            StopEvent::TurnEnded => match status {
                TurnStatus::Idle => {
                    if let Some(reply) = self.turn_end.take() {
                        let _ = reply.send(());
                    }
                }
                TurnStatus::Blocked => return Err(StopError::Uncertain.into()),
                // The loop can start a request between polling and applying this event.
                TurnStatus::Running(_) | TurnStatus::Local => {}
            },
            StopEvent::Slow => events.push(self.report_slow(services)?),
            StopEvent::Overdue => {
                if let Some(StopTiming {
                    limit: Limit::Work(error),
                    ..
                }) = &self.timing
                    && self.selected.phase != StopPhase::Stopping
                {
                    return Err(error());
                }
                self.record_timeout(live)?;
                return Err(StopError::Overdue.into());
            }
            StopEvent::Finished(Ok(outcome)) => return Ok(StopProgress::Finished(outcome)),
            StopEvent::Finished(Err(error)) => {
                self.selected.failure = match &error {
                    OperationError::Stop(StopError::UncertainProvider(error)) => {
                        Some(error.clone())
                    }
                    _ => None,
                };
                return Err(error);
            }
        }
        Ok(StopProgress::Waiting { events })
    }

    /// Save a result, or keep it for the cleanup job when storage refuses it.
    fn record(
        &mut self,
        record: Record,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<(), OperationError> {
        let Record { mut save, saved } = record;
        match save(live, services) {
            Ok(result) => {
                self.selected.updates.extend(result.updates);
                if let Some(failure) = result.failure {
                    let mut failure = Some(failure);
                    // The job can still end normally, so make its cleanup block the session.
                    self.unrecorded.push(Box::new(move |_, _| {
                        Ok(SavedResult {
                            updates: Vec::new(),
                            failure: failure.take(),
                        })
                    }));
                }
                let _ = saved.send(());
                Ok(())
            }
            Err(error) => {
                self.unrecorded.push(save);
                Err(OperationError::Domain(error))
            }
        }
    }

    /// Keep a result that arrived while session storage was unavailable.
    pub(super) fn keep(&mut self, event: StopEvent<T>) {
        if let StopEvent::Record(record) = event {
            self.unrecorded.push(record.save);
        }
    }

    /// Show that the turn did not stop in time.
    fn record_timeout(&mut self, live: &mut Session) -> Result<(), StopError> {
        if let Some(interrupt) = &self.selected.interrupt {
            live.record_collection_timeout(interrupt.exchange_id())
                .map_err(stop_error)?;
            self.selected
                .turn_events
                .push_back(ExchangeEvent::Stop(StopUpdate::Overdue));
        }
        Ok(())
    }

    /// Get the next update for the interrupted turn. Apply it before polling the provider again.
    pub(super) fn take_turn_event(&mut self) -> Option<ExchangeEvent> {
        self.selected.turn_events.pop_front()
    }

    /// Take the updates that the last change produced, in order.
    pub(super) fn take_updates(&mut self) -> Vec<SessionUpdate> {
        std::mem::take(&mut self.selected.updates)
    }

    /// Take the turn that the last change opened.
    pub(super) fn take_new_turn(&mut self) -> Option<NewTurn> {
        self.selected.new_turn.take()
    }

    /// Check whether `turn` is the one this job started, which may use tools before the job ends.
    pub(super) fn started(&self, turn: uuid::Uuid) -> bool {
        matches!(&self.started, Some((id, _)) if *id == turn)
    }

    /// Tell the job that its new turn ended without sending its prompt.
    pub(super) fn turn_not_started(&mut self, turn: uuid::Uuid) {
        self.started.take_if(|(id, _)| *id == turn);
    }

    /// Refuse new turns from this job once the session starts closing.
    pub(super) fn close_session(&mut self, closing: bool) {
        self.session_closing = closing;
    }

    /// Check whether the job has begun stopping the turn.
    pub(super) fn began(&self) -> bool {
        self.selected.phase != StopPhase::NotBegun
    }

    /// Check whether the user can still stop this command.
    pub(super) fn can_stop(&self) -> bool {
        self.selected.can_stop
    }

    /// Check whether the stop also waits for running checks.
    pub(super) fn stops_checks(&self) -> bool {
        self.began() && self.source.stops_checks(self.selected.purpose)
    }

    /// Check whether the command has moved on from the stop to its own work.
    pub(super) fn working(&self) -> bool {
        self.job.is_some()
            && matches!(&self.timing, Some(timing) if matches!(timing.limit, Limit::Work(_)))
    }

    fn report_slow(&mut self, services: &SessionServices) -> Result<EditorUpdate, StopError> {
        let timing = self.timing.as_mut();
        let cleanup = timing
            .and_then(StopTiming::report_slow)
            .expect("only a cancel or shutdown reports progress");
        super::updates::SessionUpdate::CleanupProgress {
            operation_id: self.source.operation_id(),
            cleanup,
        }
        .editor_update(services.view.session_id())
        .map_err(|error| StopError::Domain(error.into()))
    }
}

/// Stop the turn, then return its exchange to the owner or close it.
pub(super) async fn stop_turn(
    steps: &StopSteps,
    purpose: StopPurpose,
    permit: CommandPermit,
    provider_guard: Option<ProviderReadGuard>,
) -> Result<StopOutcome, StopError> {
    let permit = permit.acquire().await?;
    if let Some(work) = steps
        .stop(StopStep::Begin, move |scope| {
            scope.begin(purpose, permit, provider_guard)
        })
        .await?
    {
        let turn = work.collect().await.map_err(StopError::UncertainProvider)?;
        steps
            .stop(StopStep::Change, move |scope| scope.finish_collection(turn))
            .await?;
    }
    steps.wait_for_turn_end().await?;
    if purpose != StopPurpose::Cancel {
        return steps
            .stop(StopStep::Change, |scope| scope.select_paused_exchange())
            .await;
    }
    if steps
        .stop(StopStep::Change, |scope| scope.cancel_exchange())
        .await?
    {
        close_cancelled_exchange(steps).await?;
    }
    Ok(StopOutcome::Cancelled)
}

/// Save the exchange once its opening and closing checkpoints are ready.
async fn close_cancelled_exchange(steps: &StopSteps) -> Result<(), StopError> {
    let mut next = steps
        .stop(StopStep::Change, |scope| {
            scope.close(Session::advance_pending_close)
        })
        .await?;
    loop {
        next = match next {
            PendingClose::Closed => return Ok(()),
            PendingClose::Baseline(capture) => {
                let checkpoint = capture.finish().await;
                steps
                    .stop(StopStep::Change, move |scope| {
                        scope.close(move |live, exchange, events| {
                            live.save_pending_baseline(exchange, checkpoint)?;
                            live.advance_pending_close(exchange, events)
                        })
                    })
                    .await?
            }
            PendingClose::Capture(capture) => {
                let checkpoint = capture.run().await;
                steps
                    .stop(StopStep::Change, move |scope| {
                        scope.close(move |live, exchange, events| {
                            live.save_closing_checkpoint(exchange, checkpoint, events)
                        })
                    })
                    .await?
            }
        };
    }
}

/// Send the job's changes to its owner. Each call fails once the owner has given up.
pub(super) struct StopSteps(mpsc::Sender<StopStep>);

pub(super) type StopChange = Box<dyn FnOnce(&mut StopScope<'_>) + Send>;

enum StopStep {
    Begin(StopChange),
    Change(StopChange),
    Replace(StopChange),
    Record(Record),
    WaitForTurnEnd(oneshot::Sender<()>),
}

/// Save one result. It can run again after storage refused it.
type Save =
    Box<dyn FnMut(&mut Session, &SessionServices) -> crate::error::Result<SavedResult> + Send>;

/// What the session does after saving a result.
struct SavedResult {
    updates: Vec<SessionUpdate>,
    /// A failure in the result that must block the session, whether or not a caller is left.
    failure: Option<crate::HarnessError>,
}

/// A result to save, and the job that waits for it.
pub(super) struct Record {
    save: Save,
    saved: oneshot::Sender<()>,
}

impl StopSteps {
    /// Change the session. The change is refused once the caller has its answer.
    pub(super) async fn apply<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut StopScope<'_>) -> Result<T, OperationError> + Send + 'static,
    ) -> Result<T, OperationError> {
        self.request(StopStep::Change, change).await
    }

    /// Open the replacement turn once queued input has had the chance to join it.
    pub(super) async fn replace_turn<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut StopScope<'_>) -> Result<T, OperationError> + Send + 'static,
    ) -> Result<T, OperationError> {
        self.request(StopStep::Replace, change).await
    }

    /// Save a result, even if the caller has already given up or storage is busy.
    ///
    /// `failure` gets the error in a saved value that must block the session.
    pub(super) async fn record<T: Send + 'static>(
        &self,
        mut save: impl FnMut(
            &mut Session,
            &SessionServices,
        ) -> crate::error::Result<(T, Vec<SessionUpdate>)>
        + Send
        + 'static,
        failure: fn(&T) -> Option<crate::HarnessError>,
    ) -> Result<T, StopError> {
        let (value_sender, value) = oneshot::channel();
        let mut value_sender = Some(value_sender);
        let (saved, reply) = oneshot::channel();
        let record = Record {
            save: Box::new(move |live, services| {
                let (value, updates) = save(live, services)?;
                let failure = failure(&value);
                if let Some(sender) = value_sender.take() {
                    let _ = sender.send(value);
                }
                Ok(SavedResult { updates, failure })
            }),
            saved,
        };
        self.0
            .send(StopStep::Record(record))
            .await
            .map_err(|_| StopError::Overdue)?;
        reply.await.map_err(|_| StopError::Overdue)?;
        value.await.map_err(|_| StopError::Overdue)
    }

    async fn stop<T: Send + 'static>(
        &self,
        step: fn(StopChange) -> StopStep,
        change: impl FnOnce(&mut StopScope<'_>) -> Result<T, StopError> + Send + 'static,
    ) -> Result<T, StopError> {
        self.request(step, change).await
    }

    async fn request<T: Send + 'static, E: From<StopError> + Send + 'static>(
        &self,
        step: fn(StopChange) -> StopStep,
        change: impl FnOnce(&mut StopScope<'_>) -> Result<T, E> + Send + 'static,
    ) -> Result<T, E> {
        let (reply, result) = oneshot::channel();
        let change: StopChange = Box::new(move |scope| {
            let _ = reply.send(change(scope));
        });
        self.0
            .send(step(change))
            .await
            .map_err(|_| StopError::Overdue)?;
        result.await.map_err(|_| StopError::Overdue)?
    }

    /// Wait until the session loop has finished the current turn.
    pub(super) async fn wait_for_turn_end(&self) -> Result<(), StopError> {
        let (reply, ended) = oneshot::channel();
        self.0
            .send(StopStep::WaitForTurnEnd(reply))
            .await
            .map_err(|_| StopError::Overdue)?;
        ended.await.map_err(|_| StopError::Overdue)
    }
}

/// The session state one step of the stop can read and change.
pub(super) struct StopScope<'a> {
    pub(super) live: &'a mut Session,
    pub(super) services: &'a SessionServices,
    pub(super) status: TurnStatus,
    /// The session is closing, so nothing may start another turn.
    pub(super) session_closing: bool,
    source: &'a StopSource,
    started: &'a mut Option<(uuid::Uuid, oneshot::Sender<()>)>,
    selected: &'a mut SelectedTurn,
    timing: &'a mut Option<StopTiming>,
    pub(super) events: &'a mut Vec<EditorUpdate>,
}

impl StopScope<'_> {
    /// Limit the command's own work, and choose the error for exceeding the limit.
    pub(super) fn limit_work(&mut self, limit: std::time::Duration, error: fn() -> OperationError) {
        *self.timing = Some(StopTiming::for_work(
            tokio::time::Instant::now() + limit,
            error,
        ));
    }

    pub(super) fn remove_limit(&mut self) {
        *self.timing = None;
    }

    /// Get when the command's current limit ends.
    pub(super) fn deadline(&self) -> Option<tokio::time::Instant> {
        self.timing.as_ref().map(|timing| timing.deadline)
    }

    /// Let the user stop the command while it waits for the running turn.
    pub(super) fn allow_stop(&mut self) {
        self.selected.can_stop = true;
    }

    pub(super) fn send_updates(&mut self, updates: impl IntoIterator<Item = SessionUpdate>) {
        self.selected.updates.extend(updates);
    }

    /// Get the turn that the command interrupted.
    pub(super) fn interrupted_scope(&self) -> Option<InvocationScope> {
        let interrupt = self.selected.interrupt.as_ref()?;
        Some(interrupt.scope().clone())
    }

    /// Take the paused provider turn so its exchange can send again. `None` if it had no turn.
    pub(super) fn take_paused_turn(
        &mut self,
        exchange: &ExchangeId,
    ) -> Result<Option<PausedTurn>, StopError> {
        let Some(interrupt) = self.selected.interrupt.clone() else {
            return Ok(None);
        };
        if interrupt.exchange_id() != exchange {
            return Err(StopError::Rejected(CommandError::ExchangeChanged));
        }
        let turn = self
            .selected
            .collected_turn
            .take()
            .ok_or(StopError::Uncertain)?;
        Ok(Some(PausedTurn { interrupt, turn }))
    }

    /// Hand a prepared turn to the session loop.
    pub(super) fn start_turn(
        &mut self,
        request: InputRequest,
        updates: SessionUpdateStream,
        provider_permit: ProviderPermit,
    ) -> StartedTurn {
        let submission = request
            .prepared_submission()
            .expect("a prepared turn has a submission")
            .clone();
        let id = uuid::Uuid::new_v4();
        let (sender, not_started) = oneshot::channel();
        *self.started = Some((id, sender));
        self.selected.new_turn = Some(NewTurn {
            id,
            request,
            updates,
            provider_permit,
        });
        StartedTurn {
            acceptance: submission.acceptance(),
            submission,
            not_started,
        }
    }

    /// Select the turn and its checks. Return `None` when nothing is running.
    fn begin(
        &mut self,
        purpose: StopPurpose,
        permit: Option<OwnedSemaphorePermit>,
        provider_guard: Option<ProviderReadGuard>,
    ) -> Result<Option<RunningWork>, StopError> {
        self.selected.purpose = purpose;
        self.selected.phase = StopPhase::Stopping;
        self.selected.can_stop = true;
        self.selected.provider_guard = provider_guard;
        self.timing
            .get_or_insert_with(|| StopTiming::for_pause(tokio::time::Instant::now()));
        self.events
            .extend(self.live.drain_session_events().map_err(stop_error)?);
        let exchange = self.live.current_exchange().map_err(stop_error)?;
        let waiting_for_checks = self
            .live
            .waiting_for_checks(exchange.as_deref())
            .map_err(stop_error)?;
        let running = matches!(self.status, TurnStatus::Running(_) | TurnStatus::Local);
        let scope = match &self.status {
            TurnStatus::Running(scope) => Some(scope.clone()),
            TurnStatus::Local | TurnStatus::Idle | TurnStatus::Blocked => exchange
                .as_ref()
                .filter(|_| !waiting_for_checks)
                .and_then(|exchange| exchange.turn.last())
                .map(|turn| turn.provider().scope.clone()),
        };
        // Shutdown leaves an exchange that waits for checks to its own close.
        if !(waiting_for_checks && matches!(self.source, StopSource::Shutdown(_))) {
            self.selected.exchange = exchange.as_deref().map(StoppedExchange::new);
        }
        drop(exchange);
        self.suspend_input()?;
        let checks = if self.source.stops_checks(purpose) {
            self.services
                .view
                .check_runner
                .cancel_active_for_collection()
                .map_err(stop_error)?
        } else {
            Vec::new()
        };
        // Keep the permit out of `selected` until the thread is found. A failed lookup must
        // release it before recovery can reopen the thread.
        self.selected.interrupt = scope.map(|scope| self.interrupt(scope)).transpose()?;
        self.selected.permit = permit;
        if !running && self.selected.interrupt.is_none() && checks.is_empty() {
            return Ok(None);
        }
        self.selected
            .turn_events
            .push_back(ExchangeEvent::Stop(StopUpdate::Started(purpose.reason())));
        self.services.cancellation.block_submissions();
        Ok(Some(RunningWork {
            resources: self.services.stop_resources(),
            checks,
            cancel_approvals: purpose != StopPurpose::WriteScope,
            provider_guard: self.selected.provider_guard.clone(),
            interrupt: self.selected.interrupt.clone(),
        }))
    }

    fn interrupt(&self, scope: InvocationScope) -> Result<Arc<TurnInterrupt>, StopError> {
        let engine = self
            .live
            .provider_threads()
            .existing_thread(scope.thread().session_id())
            .map_err(|error| StopError::Domain(error.into()))?
            .ok_or(StopError::Uncertain)?;
        let provider = match &self.selected.provider_guard {
            Some(guard) => guard.provider.clone(),
            None => self.services.provider.snapshot(),
        };
        Ok(Arc::new(TurnInterrupt::new(
            engine,
            scope,
            None,
            provider,
            Some(self.services.stop_resources()),
        )))
    }

    /// Withdraw open questions and hold queued input when the user cancels.
    fn suspend_input(&mut self) -> Result<(), StopError> {
        if self.selected.purpose != StopPurpose::Cancel {
            return Ok(());
        }
        let command = match self.source {
            StopSource::Command(id) => Some(id.as_str()),
            StopSource::Shutdown(_) => None,
            StopSource::Input(_) => unreachable!("queued input only pauses a turn"),
        };
        let lost = self.live.cancel_open_questions().map_err(stop_error)?;
        let notices = self.live.report_lost_questions(&lost).map_err(stop_error)?;
        self.services.refresh_task_notices(notices);
        let update = self
            .services
            .view
            .input
            .suspend(true, command)
            .map_err(stop_error)?;
        let event = self.services.editor.input_event(&update);
        self.events.push(
            event
                .map_err(|error| StopError::Domain(error.into()))?
                .into(),
        );
        Ok(())
    }

    fn finish_collection(&mut self, turn: Option<CollectedTurn>) -> Result<(), StopError> {
        self.selected.collected = true;
        self.selected.collected_turn = turn;
        let label = self.selected.purpose.label(true);
        self.events.extend(
            self.live
                .finish_turn_collection(self.selected.exchange_id(), label)
                .map_err(stop_error)?,
        );
        self.selected
            .turn_events
            .push_back(ExchangeEvent::Stop(StopUpdate::Confirmed(
                self.selected.purpose.reason(),
            )));
        Ok(())
    }

    /// Return the paused exchange if it can continue and is still the current one.
    fn select_paused_exchange(&mut self) -> Result<StopOutcome, StopError> {
        self.selected.phase = StopPhase::Stopped;
        self.selected.can_stop = matches!(
            self.selected.purpose,
            StopPurpose::WriteScope | StopPurpose::Steer
        );
        self.timing
            .take_if(|timing| matches!(timing.limit, Limit::Stop { .. }));
        self.services.cancellation.arm();
        self.events
            .extend(self.live.drain_session_events().map_err(stop_error)?);
        let current = self.live.current_exchange().map_err(stop_error)?;
        let stopped = self.selected.exchange.take();
        if let (Some(stopped), Some(current)) = (&stopped, &current)
            && stopped.id.as_str() != current.id.as_str()
        {
            return Err(StopError::Rejected(CommandError::ExchangeChanged));
        }
        let exchange = current
            .and(stopped)
            .filter(|exchange| exchange.can_resume)
            .map(|exchange| exchange.id);
        Ok(StopOutcome::Paused { exchange })
    }

    /// Cancel the exchange. Return whether it still needs its checkpoints before it can close.
    fn cancel_exchange(&mut self) -> Result<bool, StopError> {
        self.services.cancellation.arm();
        let target = self.selected.exchange_id();
        let (closing, events) = self.live.cancel_pending_work(target).map_err(stop_error)?;
        self.events.extend(events);
        if closing.is_none() {
            self.live.cancellation_outcome(target).map_err(stop_error)?;
        }
        self.selected.closing = closing;
        Ok(self.selected.closing.is_some())
    }

    /// Advance the close, and record its error so a later request can retry it.
    fn close(
        &mut self,
        advance: impl FnOnce(
            &mut Session,
            &mut Arc<Exchange>,
            &mut Vec<EditorUpdate>,
        ) -> crate::error::Result<PendingClose>,
    ) -> Result<PendingClose, StopError> {
        let exchange = self.selected.closing.as_mut().ok_or(StopError::Uncertain)?;
        match advance(self.live, exchange, self.events) {
            Ok(PendingClose::Closed) => {
                self.selected.closing = None;
                self.live
                    .cancellation_outcome(self.selected.exchange_id())
                    .map_err(stop_error)?;
                Ok(PendingClose::Closed)
            }
            Ok(next) => Ok(next),
            Err(error) => Err(match self.selected.record_close_error(self.live, &error) {
                Ok(()) => stop_error(error),
                Err(unsaved) => StopError::Domain(error.context(unsaved)),
            }),
        }
    }
}

impl SelectedTurn {
    fn new(purpose: StopPurpose) -> Self {
        Self {
            purpose,
            phase: StopPhase::NotBegun,
            can_stop: false,
            provider_guard: None,
            permit: None,
            exchange: None,
            interrupt: None,
            collected: false,
            collected_turn: None,
            closing: None,
            failure: None,
            turn_events: VecDeque::new(),
            updates: Vec::new(),
            new_turn: None,
        }
    }

    fn exchange_id(&self) -> Option<&ExchangeId> {
        self.exchange.as_ref().map(|exchange| &exchange.id)
    }

    fn record_close_error(
        &mut self,
        live: &mut Session,
        error: &crate::HarnessError,
    ) -> crate::error::Result<()> {
        match self.closing.take() {
            Some(mut exchange) => live.record_close_error(&mut exchange, error),
            None => Ok(()),
        }
    }
}

/// The checks, approvals and provider turn that one stop must end.
struct RunningWork {
    resources: StopResources,
    checks: Vec<String>,
    cancel_approvals: bool,
    provider_guard: Option<ProviderReadGuard>,
    interrupt: Option<Arc<TurnInterrupt>>,
}

impl RunningWork {
    /// Wait for every part, even when one fails.
    async fn collect(self) -> Result<Option<CollectedTurn>, ProviderError> {
        // Keep the provider from being replaced until its work has stopped.
        let guard = match self.provider_guard {
            Some(guard) => guard,
            None => self.resources.provider.read().await,
        };
        let approvals = if self.cancel_approvals {
            self.resources
                .permissions
                .cancel_thread(&ThreadIdentity::root(&self.resources.session_id), None)
                .map_err(collection_failure)
        } else {
            Ok(())
        };
        let turn = async {
            match &self.interrupt {
                Some(interrupt) => interrupt
                    .run(Some(&guard))
                    .await
                    .map_err(|failure| failure.into_error()),
                None => Ok(None),
            }
        };
        let (turn, checks) = tokio::join!(turn, wait_for_checks(&self.resources, self.checks));
        let (turn, failed_turn) = match turn {
            Ok(turn) => (turn, None),
            Err(error) => (None, Some(error)),
        };
        forge_provider_api::error::combine_errors(
            checks
                .map_err(collection_failure)
                .err()
                .into_iter()
                .chain(failed_turn)
                .chain(approvals.err()),
        )?;
        Ok(turn)
    }
}

async fn wait_for_checks(
    resources: &StopResources,
    checks: Vec<String>,
) -> crate::error::Result<()> {
    for check in checks {
        while resources.checks.status(&check, 60_000).await?.state
            == super::checks::CheckState::Running
        {}
    }
    Ok(())
}

pub(super) enum CommandPermit {
    Held(Option<OwnedSemaphorePermit>),
    Acquire(Arc<Semaphore>),
}

impl CommandPermit {
    pub(super) async fn acquire(self) -> Result<Option<OwnedSemaphorePermit>, StopError> {
        match self {
            Self::Held(permit) => Ok(permit),
            Self::Acquire(lock) => lock
                .acquire_owned()
                .await
                .map(Some)
                .map_err(|_| StopError::Rejected(CommandError::ProviderBusy)),
        }
    }
}

/// The locks a command takes before it changes the session.
#[derive(Clone)]
pub(super) struct SessionLocks {
    command: Arc<Semaphore>,
    provider: Arc<super::provider::SessionProvider>,
    slot: Arc<ProviderSlot>,
}

impl SessionLocks {
    pub(super) fn new(services: &SessionServices) -> Self {
        Self {
            command: services.command_lock.clone(),
            provider: services.provider.clone(),
            slot: services.provider_slot.clone(),
        }
    }

    /// Lock the session for one command, then the provider. Writers use the same order.
    pub(super) async fn lock(
        &self,
    ) -> Result<(Option<OwnedSemaphorePermit>, ProviderReadGuard), StopError> {
        let permit = CommandPermit::Acquire(self.command.clone())
            .acquire()
            .await?;
        Ok((permit, self.read_provider().await))
    }

    pub(super) async fn read_provider(&self) -> ProviderReadGuard {
        self.provider.read().await
    }

    /// Wait until no turn holds the provider.
    pub(super) async fn take_slot(&self) -> Result<ProviderPermit, OperationError> {
        self.slot
            .acquire()
            .await
            .map_err(|_| OperationError::ProviderUnavailable)
    }
}

fn job_deadline() -> OperationError {
    OperationError::JobDeadline
}

/// What asked for the stop.
#[derive(Clone)]
enum StopSource {
    Shutdown(uuid::Uuid),
    Command(CommandId),
    Input(InputRevision),
}

impl StopSource {
    fn operation_id(&self) -> String {
        match self {
            Self::Command(id) => id.as_str().into(),
            Self::Shutdown(id) => format!("owner-shutdown:{id}"),
            Self::Input(input) => {
                format!("input-preparation:{}:{}", input.id.as_str(), input.revision)
            }
        }
    }

    /// New prompts leave checks running, whatever settings they change.
    fn stops_checks(&self, purpose: StopPurpose) -> bool {
        !matches!(self, Self::Input(_)) && purpose.stops_checks()
    }
}

/// When the owner stops waiting, and what it reports then.
struct StopTiming {
    deadline: tokio::time::Instant,
    limit: Limit,
}

enum Limit {
    /// Only a cancel or shutdown reports progress before its deadline.
    Stop {
        slow: Option<(tokio::time::Instant, PendingCleanup)>,
    },
    /// The command's own work, with the error for exceeding its limit.
    Work(fn() -> OperationError),
}

impl StopTiming {
    fn new(source: &StopSource, purpose: StopPurpose, admitted_at: tokio::time::Instant) -> Self {
        let (cleanup, slow_after, limit) = match (source, purpose) {
            (StopSource::Shutdown(_), _) => (PendingCleanup::Close, CLOSE_SLOW_AFTER, CLOSE_LIMIT),
            (_, StopPurpose::Cancel) => (
                PendingCleanup::Cancellation,
                CANCEL_SLOW_AFTER,
                CANCEL_LIMIT,
            ),
            _ => return Self::for_pause(admitted_at),
        };
        Self {
            deadline: admitted_at + limit,
            limit: Limit::Stop {
                slow: Some((admitted_at + slow_after, cleanup)),
            },
        }
    }

    fn for_pause(started_at: tokio::time::Instant) -> Self {
        Self {
            deadline: started_at + PAUSE_LIMIT,
            limit: Limit::Stop { slow: None },
        }
    }

    fn for_work(deadline: tokio::time::Instant, error: fn() -> OperationError) -> Self {
        Self {
            deadline,
            limit: Limit::Work(error),
        }
    }

    fn report_slow(&mut self) -> Option<PendingCleanup> {
        match &mut self.limit {
            Limit::Stop { slow } => slow.take().map(|(_, cleanup)| cleanup),
            Limit::Work(_) => None,
        }
    }

    fn next_at(&self) -> tokio::time::Instant {
        match self.limit {
            Limit::Stop {
                slow: Some((report_at, _)),
            } => report_at,
            Limit::Stop { slow: None } | Limit::Work(_) => self.deadline,
        }
    }

    fn event<T>(&self) -> StopEvent<T> {
        if tokio::time::Instant::now() >= self.deadline {
            StopEvent::Overdue
        } else {
            StopEvent::Slow
        }
    }
}

/// Keep provider uncertainty separate from a session change that could not be saved.
fn stop_error(error: crate::HarnessError) -> StopError {
    match error.into_kind() {
        crate::HarnessError::ProviderError(error) => StopError::UncertainProvider(*error),
        error => StopError::Domain(error),
    }
}

/// Report a session error from work that stops alongside the provider.
fn collection_failure(error: crate::HarnessError) -> ProviderError {
    let error = super::provider::lifecycle_error::classify(
        forge_provider_api::ProviderOperation::TurnInterrupt,
        error,
    );
    if let ProviderError::Failure {
        failure, message, ..
    } = error
    {
        return ProviderError::from_failure(
            failure.at_phase(
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
            message,
        );
    }
    error
}

fn worker_failure(error: tokio::task::JoinError) -> ProviderError {
    ProviderError::from_failure(
        forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnInterrupt,
            forge_provider_api::ProviderErrorKind::Runtime,
        ),
        None,
    )
    .with_source(error)
}
