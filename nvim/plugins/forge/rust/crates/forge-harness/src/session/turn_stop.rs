//! Pause or cancel the current turn for a command, queued input or shutdown.
//!
//! The session selects the work, collects it outside the session lock, then resumes or closes
//! the exchange. If the caller leaves early, [`StoppedWork`] keeps its unfinished work.

mod stopped_work;

use std::collections::VecDeque;
use std::sync::Arc;

use crate::session::EditorUpdate;
use std::pin::Pin;
use futures_util::future::{BoxFuture, MaybeDone, maybe_done};
use tokio::sync::{OwnedSemaphorePermit, Semaphore};
use tokio::task::JoinHandle;

use super::command::{CommandError, CommandId, InputRevision};
use super::exchange::{StopUpdate, pending_close::PendingClose};
use super::error::{OperationError, StopError};

use super::provider::threads::ExchangeCollection as CollectedTurn;
use super::provider::{
    ExchangeId, InvocationScope, ProviderError, ProviderReadGuard, ThreadIdentity, ThreadScope,
};
use super::services::{SessionServices, StopResources};
use super::turn_interrupt::TurnInterrupt;
use super::updates::{PendingCleanup, SessionUpdate};
use super::{Exchange, ExchangeActivity, ExchangeEvent, Session, StopReason};
pub(super) use stopped_work::{StoppedWork, Unrecorded};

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

/// Report changes before a caller continues with the stopped exchange.
pub(super) enum StopProgress {
    Waiting { events: Vec<EditorUpdate> },
    Finished(StopOutcome),
}

/// The ready action. Completed I/O stays with its owner until the session can apply it.
#[derive(Clone, Copy)]
pub(super) enum StopEvent {
    Begin,
    Ready,
    Slow,
    Overdue,
}

impl StopEvent {
    pub(super) fn name(self) -> &'static str {
        match self {
            Self::Begin => "stop_begin",
            Self::Ready => "stop_ready",
            Self::Slow => "stop_slow",
            Self::Overdue => "stop_overdue",
        }
    }
}

/// Select and settle one turn. Only the session loop can advance it.
pub(super) struct TurnStop {
    source: StopSource,
    timing: Option<StopTiming>,
    stage: StopStage,
    selected: SelectedTurn,
}

enum StopStage {
    Inactive,
    Acquiring(BoxFuture<'static, Result<OwnedSemaphorePermit, StopError>>),
    Begin(Result<Option<OwnedSemaphorePermit>, StopError>),
    Collecting(MaybeDone<JoinHandle<Result<Option<CollectedTurn>, ProviderError>>>),
    WaitingForTurn,
    Capturing(MaybeDone<JoinHandle<Checkpoint>>),
    Finished(StopOutcome),
    Released,
}

enum Checkpoint {
    Baseline(crate::error::Result<super::checkpoints::CheckpointRecord>),
    Closing(crate::error::Result<super::checkpoint_settlement::FinalCheckpointResult>),
}

impl StopStage {
    async fn next(&mut self, status: TurnStatus) -> StopEvent {
        match self {
            Self::Acquiring(permit) => {
                *self = Self::Begin(permit.await.map(Some));
                return StopEvent::Begin;
            }
            Self::Begin(_) => return StopEvent::Begin,
            Self::Collecting(work) => work.await,
            Self::WaitingForTurn if matches!(status, TurnStatus::Idle | TurnStatus::Blocked) => {}
            Self::Capturing(work) => work.await,
            Self::Finished(_) => {}
            Self::Inactive | Self::WaitingForTurn | Self::Released => std::future::pending().await,
        }
        StopEvent::Ready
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
    /// Stop the turn before changing the task, reusing its command permit if held.
    pub(super) fn for_command(
        id: CommandId,
        purpose: StopPurpose,
        services: &SessionServices,
        permit: Option<OwnedSemaphorePermit>,
    ) -> Self {
        Self::start(StopSource::Command(id), purpose, services, permit)
    }

    pub(super) fn for_shutdown(services: &SessionServices) -> Self {
        Self::start(StopSource::Shutdown(uuid::Uuid::new_v4()), StopPurpose::Cancel, services, None)
    }

    fn start(
        source: StopSource,
        purpose: StopPurpose,
        services: &SessionServices,
        permit: Option<OwnedSemaphorePermit>,
    ) -> Self {
        let timing = StopTiming::new(&source, purpose, tokio::time::Instant::now());
        let stage = match permit {
            Some(permit) => StopStage::Begin(Ok(Some(permit))),
            None => StopStage::Acquiring(Box::pin(acquire_command(services.command_lock.clone()))),
        };
        Self { source, timing: Some(timing), stage, selected: SelectedTurn::new(purpose) }
    }

    /// Defer selection until the change knows whether it needs an idle provider.
    pub(super) fn for_change(id: CommandId, deadline: Option<tokio::time::Instant>) -> Self {
        Self {
            source: StopSource::Command(id),
            timing: deadline.map(|end| StopTiming::for_work(end, || OperationError::JobDeadline)),
            stage: StopStage::Inactive,
            selected: SelectedTurn::new(PAUSE),
        }
    }

    pub(super) fn for_input(input: InputRevision) -> Self {
        Self {
            source: StopSource::Input(input),
            timing: None,
            stage: StopStage::Inactive,
            selected: SelectedTurn::new(PAUSE),
        }
    }

    /// Begin after the caller has taken the command and provider leases it needs.
    pub(super) fn begin(
        &mut self,
        purpose: StopPurpose,
        permit: Option<OwnedSemaphorePermit>,
        provider: Option<ProviderReadGuard>,
    ) {
        self.selected.purpose = purpose;
        self.selected.provider_guard = provider;
        self.stage = StopStage::Begin(Ok(permit));
    }

    pub(super) fn is_input(&self) -> bool {
        matches!(self.source, StopSource::Input(_))
    }

    /// Limit the command's own work, and choose the error for exceeding the limit.
    pub(super) fn limit_work(&mut self, limit: std::time::Duration, error: fn() -> OperationError) {
        self.timing = Some(StopTiming::for_work(
            tokio::time::Instant::now() + limit,
            error,
        ));
    }

    pub(super) fn remove_limit(&mut self) {
        self.timing = None;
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

    /// Wait for a single fact without holding the session.
    pub(super) async fn next(&mut self, status: TurnStatus) -> StopEvent {
        wait_until(&self.timing, self.stage.next(status)).await
    }

    pub(super) async fn wait_for(&mut self, work: impl Future<Output = ()>) -> StopEvent {
        wait_until(&self.timing, async {
            work.await;
            StopEvent::Ready
        }).await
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

    fn scope<'a>(
        &'a mut self,
        status: TurnStatus,
        live: &'a mut Session,
        services: &'a SessionServices,
        events: &'a mut Vec<EditorUpdate>,
    ) -> StopScope<'a> {
        StopScope {
            live, services, status, source: &self.source, selected: &mut self.selected,
            timing: &mut self.timing, events,
        }
    }

    /// Apply one fact. Publish Started and Confirmed before polling the turn again.
    pub(super) fn update(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<StopProgress, OperationError> {
        let mut events = Vec::new();
        match event {
            StopEvent::Slow => events.push(self.report_slow(services)?),
            StopEvent::Overdue => return Err(self.timeout(live)),
            StopEvent::Begin | StopEvent::Ready => {
                let stage = std::mem::replace(&mut self.stage, StopStage::WaitingForTurn);
                if let StopStage::Finished(outcome) = stage {
                    self.stage = StopStage::Released;
                    return Ok(StopProgress::Finished(outcome));
                }
                let mut scope = self.scope(status, live, services, &mut events);
                match scope.advance(stage) {
                    Ok(next) => self.stage = next,
                    Err(error) => {
                        if let OperationError::Stop(StopError::UncertainProvider(cause)) = &error {
                            self.selected.failure = Some(cause.clone());
                        }
                        return Err(error);
                    }
                }
            }
        }
        Ok(StopProgress::Waiting { events })
    }

    pub(super) fn timeout(&mut self, live: &mut Session) -> OperationError {
        if let Some(StopTiming { limit: Limit::Work(error), .. }) = &self.timing
            && (!self.began() || matches!(self.stage, StopStage::Released))
        {
            return error();
        }
        match self.record_timeout(live) {
            Ok(()) => StopError::Overdue.into(),
            Err(error) => error.into(),
        }
    }

    /// Show that the turn did not stop in time.
    fn record_timeout(&mut self, live: &mut Session) -> Result<(), StopError> {
        if let Some(interrupt) = &self.selected.interrupt {
            super::exchange::events::record_collection_timeout(live, interrupt.exchange_id())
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

    /// Check whether selection has begun.
    pub(super) fn began(&self) -> bool {
        !matches!(self.stage, StopStage::Inactive | StopStage::Acquiring(_) | StopStage::Begin(_))
    }

    /// Check whether the user can still stop this command.
    pub(super) fn can_stop(&self) -> bool {
        self.selected.can_stop
    }

    /// Check whether the stop also waits for running checks.
    pub(super) fn stops_checks(&self) -> bool {
        self.began() && self.source.stops_checks(self.selected.purpose)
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

async fn wait_until(
    timing: &Option<StopTiming>,
    work: impl Future<Output = StopEvent>,
) -> StopEvent {
    let Some(timing) = timing else {
        return work.await;
    };
    tokio::select! {
        biased;
        ready = work => ready,
        () = tokio::time::sleep_until(timing.next_at()) => timing.event(),
    }
}

/// The session state one step of the stop can read and change.
struct StopScope<'a> {
    live: &'a mut Session,
    services: &'a SessionServices,
    status: TurnStatus,
    source: &'a StopSource,
    selected: &'a mut SelectedTurn,
    timing: &'a mut Option<StopTiming>,
    events: &'a mut Vec<EditorUpdate>,
}

impl StopScope<'_> {
    fn advance(&mut self, stage: StopStage) -> Result<StopStage, OperationError> {
        match stage {
            StopStage::Begin(permit) => match self.begin(permit?)? {
                Some(work) => Ok(StopStage::Collecting(maybe_done(tokio::spawn(work.collect())))),
                None => Ok(StopStage::WaitingForTurn),
            },
            StopStage::Collecting(mut work) => {
                let turn = Pin::new(&mut work).take_output().expect("collection is ready")
                    .map_err(OperationError::WorkerFailed)?
                    .map_err(StopError::UncertainProvider)?;
                self.finish_collection(turn)?;
                Ok(StopStage::WaitingForTurn)
            }
            StopStage::WaitingForTurn => self.finish_turn(),
            StopStage::Capturing(mut work) => {
                let checkpoint = Pin::new(&mut work).take_output().expect("checkpoint is ready")
                    .map_err(OperationError::WorkerFailed)?;
                let close = self.close(move |live, exchange, events| match checkpoint {
                    Checkpoint::Baseline(result) => {
                        super::exchange::pending_close::save_pending_baseline(live, exchange, result)?;
                        super::exchange::pending_close::advance_pending_close(live, exchange, events)
                    }
                    Checkpoint::Closing(result) => super::exchange::pending_close::save_closing_checkpoint(live, exchange, result, events),
                })?;
                Ok(Self::capture(close))
            }
            _ => unreachable!("only ready stop work is applied"),
        }
    }

    fn finish_turn(&mut self) -> Result<StopStage, OperationError> {
        match self.status {
            TurnStatus::Idle => {}
            TurnStatus::Blocked => return Err(StopError::Uncertain.into()),
            // Another request could start between polling and applying this event.
            TurnStatus::Running(_) | TurnStatus::Local => return Ok(StopStage::WaitingForTurn),
        }
        if self.selected.purpose != StopPurpose::Cancel {
            return Ok(StopStage::Finished(self.select_paused_exchange()?));
        }
        if !self.cancel_exchange()? {
            return Ok(StopStage::Finished(StopOutcome::Cancelled));
        }
        let action = self.close(super::exchange::pending_close::advance_pending_close)?;
        Ok(Self::capture(action))
    }

    fn capture(close: PendingClose) -> StopStage {
        let job = match close {
            PendingClose::Closed => return StopStage::Finished(StopOutcome::Cancelled),
            PendingClose::Baseline(task) => tokio::spawn(async move {
                Checkpoint::Baseline(task.finish().await)
            }),
            PendingClose::Capture(task) => tokio::spawn(async move {
                Checkpoint::Closing(task.run().await)
            }),
        };
        StopStage::Capturing(maybe_done(job))
    }

    /// Select the turn and its checks. Return `None` when nothing is running.
    fn begin(&mut self, permit: Option<OwnedSemaphorePermit>) -> Result<Option<RunningWork>, StopError> {
        let purpose = self.selected.purpose;
        self.selected.can_stop = true;
        self.timing
            .get_or_insert_with(|| StopTiming::for_pause(tokio::time::Instant::now()));
        self.events
            .extend(super::provider_events::drain_session_events(self.live).map_err(stop_error)?);
        let exchange = super::exchange::open_exchange::current_exchange(self.live).map_err(stop_error)?;
        let waiting_for_checks =
            super::exchange::open_exchange::waiting_for_checks(self.live, exchange.as_deref())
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
        let lost = super::stop::cancel_open_questions(self.live).map_err(stop_error)?;
        let notices = super::stop::report_lost_questions(self.live, &lost).map_err(stop_error)?;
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
            super::stop::finish_turn_collection(self.live, self.selected.exchange_id(), label)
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
        self.selected.can_stop = matches!(
            self.selected.purpose,
            StopPurpose::WriteScope | StopPurpose::Steer
        );
        self.timing
            .take_if(|timing| matches!(timing.limit, Limit::Stop { .. }));
        self.services.cancellation.arm();
        self.events
            .extend(super::provider_events::drain_session_events(self.live).map_err(stop_error)?);
        let current = super::exchange::open_exchange::current_exchange(self.live).map_err(stop_error)?;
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
        let (closing, events) = super::stop::cancel_pending_work(self.live, target).map_err(stop_error)?;
        self.events.extend(events);
        if closing.is_none() {
            super::stop::cancellation_outcome(self.live, target).map_err(stop_error)?;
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
                super::stop::cancellation_outcome(self.live, self.selected.exchange_id())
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
            Some(mut exchange) => super::exchange::pending_close::record_close_error(live, &mut exchange, error),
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
        // Only a native interrupt needs the provider lane. A late rollback still holds
        // it exclusively while local checks and approvals finish.
        let guard = match self.provider_guard {
            None if self.interrupt.is_some() => Some(self.resources.provider.read().await),
            guard => guard,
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
                    .run(guard.as_ref())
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

pub(super) async fn acquire_command(lock: Arc<Semaphore>) -> Result<OwnedSemaphorePermit, StopError> {
    lock.acquire_owned().await.map_err(|_| StopError::Rejected(CommandError::ProviderBusy))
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

    fn event(&self) -> StopEvent {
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
