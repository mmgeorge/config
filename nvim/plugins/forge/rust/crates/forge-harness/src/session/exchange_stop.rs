//! Stop a foreground turn, collect provider work and finish pending checkpoints.
use crate::session::provider::ThreadScope;

use tokio::sync::OwnedSemaphorePermit;

use super::command::{CancelledInputPolicy, CommandError, CommandId, InputRevision};
use super::provider::ProviderReadGuard;
use super::services::{SessionServices, StopResources};
use crate::session::provider::{ExchangeId, ProviderError};
use crate::session::{ExchangeActivity, PriorFinalization, PriorFinalizationAction, Session};

/// Bound retained stop collection after its command already answered at the stop deadline.
///
/// Twenty seconds is the longest interrupt settlement grace any adapter allows (Claude's).
pub(super) const STOP_COLLECTION_BACKSTOP: std::time::Duration = std::time::Duration::from_secs(20);

/// Report whether Stop still needs to wait for a foreground turn.
#[derive(Clone)]
pub(super) enum TurnStatus {
    /// A provider turn is running.
    Running(crate::session::provider::InvocationScope),
    /// Harness is working locally before starting the provider.
    Local,
    /// No turn is running.
    Idle,
    /// Prior cleanup did not establish usable execution availability.
    Blocked,
}

/// Choose whether a configuration change must stop active checks.
#[derive(Clone, Copy)]
pub(super) enum CheckCollectionPolicy {
    /// Retain checks across an in-place change.
    Preserve,
    /// Collect checks before restarting the provider.
    Collect,
}

/// Describe why the session is stopping the current turn.
#[derive(Clone, Copy)]
pub(super) enum StopIntent {
    /// Settle explicit user cancellation, including local work and optional draft restoration.
    Cancel(CancelledInputPolicy),
    /// Stop the turn before changing settings and resuming the exchange.
    Reconfigure { checks: CheckCollectionPolicy },
    /// Interrupt the active root turn for steering while its checks keep running.
    SteeringInterrupt,
    /// Restart the root after its tool work settled, preserving independently owned resources.
    WriteScope,
}

impl StopIntent {
    /// Get the label an exchange keeps once its turn is collected, or `None` to clear it.
    ///
    /// While the stopping command still runs, both intents keep the exchange labelled as
    /// stopping until that command settles it: a reconfiguration's command resumes, closes, or
    /// releases the waiting exchange. A collection that arrives after its command already failed
    /// leaves no command to do so, so a reconfiguration clears the label then, while a
    /// cancellation stays visible until its host settlement ends.
    fn collected_status(self, command_running: bool) -> Option<super::ExchangeCollection> {
        match self {
            Self::Cancel(_) => Some(super::ExchangeCollection::Settling),
            Self::Reconfigure { .. } | Self::SteeringInterrupt | Self::WriteScope => {
                command_running.then_some(super::ExchangeCollection::Settling)
            }
        }
    }
    /// Get whether collection stops running checks.
    ///
    /// Checks run independently until Stop or a provider restart.
    fn collects_checks(self) -> bool {
        matches!(
            self,
            Self::Cancel(_)
                | Self::Reconfigure {
                    checks: CheckCollectionPolicy::Collect
                }
        )
    }

    fn foreground_action(self) -> crate::session::ForegroundCollection {
        match self {
            Self::Cancel(input) => crate::session::ForegroundCollection::Cancel(input),
            Self::Reconfigure { .. } | Self::SteeringInterrupt | Self::WriteScope => {
                crate::session::ForegroundCollection::Restart
            }
        }
    }
}

/// Tell the command whether the stopped exchange can resume.
pub(super) enum StopOutcome {
    /// Explicit cancellation settled its selected work.
    Cancelled,
    /// Resume only the exchange selected when the command started.
    Reconfigured { exchange: Option<ExchangeId> },
}

/// Track the provider call selected for interruption, even if the active thread changes.
#[derive(Clone)]
struct InvocationCollection {
    engine: std::sync::Arc<crate::session::provider::threads::ThreadHandle>,
    scope: crate::session::provider::InvocationScope,
    input: forge_provider_api::operations::InterruptInput,
    collection: std::sync::Arc<
        std::sync::Mutex<Option<crate::session::provider::threads::ExchangeCollection>>,
    >,
    interrupt_attempt: std::sync::Arc<std::sync::OnceLock<InterruptAttempt>>,
}

impl InvocationCollection {
    fn new(
        live: &Session,
        scope: crate::session::provider::InvocationScope,
    ) -> Result<Self, StopError> {
        let engine = live
            .provider_threads()
            .existing_thread(scope.thread().session_id())
            .map_err(|error| StopError::Domain(error.into()))?
            .ok_or(StopError::Uncertain)?;
        Ok(Self {
            engine,
            scope,
            input: forge_provider_api::operations::InterruptInput::Retain,
            collection: Default::default(),
            interrupt_attempt: Default::default(),
        })
    }
}

struct InterruptAttempt {
    provider: std::sync::Arc<crate::session::provider::Provider>,
    progress: tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>,
}

/// Keep the control permit through interruption, checkpoint writes and any required cleanup.
pub(super) struct ExchangeStop {
    id: StopId,
    intent: StopIntent,
    stage: StopStage,
    control: Option<OwnedSemaphorePermit>,
    provider_guard: Option<ProviderReadGuard>,
    invocation: Option<InvocationCollection>,
    uncommitted: Option<StopEvent>,
    foreground_signals: std::collections::VecDeque<crate::session::ForegroundSignal>,
    timing: StopTiming,
}

/// Report a stop whose native collection the backstop abandoned.
fn abandoned_collection(disposition: forge_provider_api::FailureDisposition) -> ProviderError {
    forge_provider_api::ProviderOperationError::new(
        forge_provider_api::ProviderOperation::TurnInterrupt,
        forge_provider_api::ProviderErrorKind::Timeout,
    )
    .at_phase(forge_provider_api::ProviderPhase::Collection, disposition)
    .into()
}

impl ExchangeStop {
    /// Authorize a configured successor only after this exact reconfiguration has drained.
    pub(super) fn authorize_replacement(
        &self,
        selected: &ExchangeId,
    ) -> Result<Option<tokio::task::JoinHandle<Result<(), ProviderError>>>, StopError> {
        if matches!(self.intent, StopIntent::Cancel(_))
            || !matches!(self.stage, StopStage::Ready)
        {
            return Err(StopError::Uncertain);
        }
        let Some(invocation) = self.invocation.clone() else {
            return Ok(None);
        };
        if &invocation.scope.exchange_id != selected {
            return Err(StopError::Rejected(CommandError::ExchangeChanged));
        }
        let collection = invocation
            .collection
            .lock()
            .map_err(|_| StopError::Uncertain)?
            .take()
            .ok_or(StopError::Uncertain)?;
        Ok(Some(tokio::spawn(async move {
            invocation.engine.resume_exchange(collection).await
        })))
    }

    /// Queue the stop decision before the session reads the next provider event.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::ForegroundSignal> {
        self.foreground_signals.pop_front()
    }

    /// Preserve cleanup uncertainty when either the command or its collection deadline expires.
    pub(super) fn report_collection_timeout(
        &mut self,
        live: &mut Session,
    ) -> Result<(), StopError> {
        if let Some(invocation) = &self.invocation {
            live
                .record_collection_timeout(&invocation.scope.exchange_id)
                .map_err(stop_error)?;
            self.foreground_signals
                .push_back(crate::session::ForegroundSignal::CollectionTimedOut);
        }
        Ok(())
    }

    /// Transfer the permit only after the interrupted turn has settled.
    pub(super) fn take_control(&mut self) -> Option<OwnedSemaphorePermit> {
        if matches!(self.stage, StopStage::Ready) {
            self.control.take()
        } else {
            None
        }
    }

    /// Start stopping the exchange after recording the command.
    pub(super) fn start(
        id: CommandId,
        intent: StopIntent,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
    ) -> Self {
        Self::start_at(
            id,
            intent,
            services,
            provider_guard,
            admitted_control,
            tokio::time::Instant::now(),
        )
    }

    /// Preserve the active command admission boundary through every asynchronous phase.
    pub(super) fn start_at(
        id: CommandId,
        intent: StopIntent,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        Self::begin(
            StopId::Command(id),
            intent,
            services,
            provider_guard,
            admitted_control,
            admitted_at,
        )
    }

    /// Stop session work during shutdown without inserting a command.
    pub(super) fn for_shutdown(services: &SessionServices) -> Self {
        Self::begin(
            StopId::Shutdown(uuid::Uuid::new_v4()),
            StopIntent::Cancel(CancelledInputPolicy::Retain),
            services,
            None,
            None,
            tokio::time::Instant::now(),
        )
    }

    /// Cancel active checks only for commands and shutdown. New prompts leave them running.
    fn collect_checks(
        checks: &crate::session::checks::CheckSupervisor,
        collect: bool,
    ) -> crate::error::Result<Vec<String>> {
        if !collect {
            return Ok(Vec::new());
        }
        checks.cancel_active_for_collection()
    }

    /// Stop the previous turn before sending new input.
    pub(super) fn for_input(
        input: InputRevision,
        checks: CheckCollectionPolicy,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
    ) -> Self {
        Self::begin(
            StopId::Input(input),
            StopIntent::Reconfigure { checks },
            services,
            provider_guard,
            admitted_control,
            tokio::time::Instant::now(),
        )
    }

    /// Retain collection resources under the caller command or internal input that authorized them.
    fn begin(
        id: StopId,
        intent: StopIntent,
        services: &SessionServices,
        provider_guard: Option<ProviderReadGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        let timing = StopTiming::new(&id, intent, admitted_at);
        let control = services.control.clone();
        let task = tokio::spawn(async move {
            let control = match admitted_control {
                Some(control) => Some(control),
                None if matches!(intent, StopIntent::SteeringInterrupt) => None,
                None => match control.acquire_owned().await {
                    Ok(control) => Some(control),
                    Err(_) => return Acquisition::Unavailable,
                },
            };
            Acquisition::Ready(control)
        });
        Self {
            id,
            intent,
            stage: StopStage::Acquiring(task),
            control: None,
            provider_guard,
            invocation: None,
            uncommitted: None,
            foreground_signals: std::collections::VecDeque::new(),
            timing,
        }
    }

    /// Keep the worker result so cleanup can use it if saving the command failed.
    pub(super) fn retain_uncommitted(&mut self, event: StopEvent) {
        self.uncommitted = Some(event);
    }

    /// Wait for the next result while the session continues processing input and provider events.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> StopEvent {
        let report_at = self.timing.next_at();
        tokio::select! {
            biased;
            event = self.next_stage(foreground) => event,
            () = tokio::time::sleep_until(report_at) => self.timing.event(),
        }
    }

    /// Process available results before reporting a timeout.
    async fn next_stage(&mut self, foreground: TurnStatus) -> StopEvent {
        match &mut self.stage {
            StopStage::Acquiring(task) => {
                StopEvent::Acquired(task.await.unwrap_or_else(Acquisition::ReplyLost))
            }
            StopStage::Collecting { task, .. } => StopEvent::Collected(
                task.await
                    .unwrap_or_else(|error| Err(collection_worker_failure(error))),
            ),
            StopStage::Draining { .. } => match foreground {
                TurnStatus::Running(_) | TurnStatus::Local => std::future::pending().await,
                TurnStatus::Idle => StopEvent::ForegroundSettled,
                TurnStatus::Blocked => StopEvent::ForegroundUnavailable,
            },
            StopStage::Settling { job, .. } => match job {
                SettlementJob::Advance => StopEvent::ResumeClose(Ok(())),
                SettlementJob::Wait(task) => StopEvent::ResumeClose(
                    task.await.unwrap_or_else(|error| Err(error.into())),
                ),
                SettlementJob::Initial(task) => StopEvent::Initial(
                    task.await
                        .unwrap_or_else(|error| Err(error.into()))
                        .map(Box::new),
                ),
                SettlementJob::Final(task) => StopEvent::Final(
                    task.await
                        .unwrap_or_else(|error| Err(error.into()))
                        .map(Box::new),
                ),
            },
            StopStage::Ready | StopStage::Uncertain => std::future::pending().await,
        }
    }

    /// Advance Stop under the session lock after a worker or the foreground reports progress.
    pub(super) fn update(
        &mut self,
        event: StopEvent,
        foreground: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<StopProgress, StopError> {
        match event {
            StopEvent::Acquired(acquired) => {
                self.start_collection(acquired, foreground, live, services)
            }
            StopEvent::Collected(result) => self.finish_collection(result, live),
            StopEvent::CollectionPending => self.report_pending(services),
            StopEvent::CollectionDeadline => {
                self.report_collection_timeout(live)?;
                Err(StopError::Overdue)
            }
            StopEvent::ForegroundUnavailable => Err(StopError::Uncertain),
            StopEvent::ForegroundSettled => self.finish_turn(live, services),
            event @ (StopEvent::ResumeClose(_)
            | StopEvent::Initial(_)
            | StopEvent::Final(_)) => self.finish_checkpoint(event, live),
        }
    }

    fn start_collection(
        &mut self,
        acquired: Acquisition,
        foreground: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<StopProgress, StopError> {
        self.stage = StopStage::Uncertain;
        self.control = match acquired {
            Acquisition::Ready(control) => control,
            Acquisition::Unavailable => {
                return Err(StopError::Rejected(CommandError::ProviderBusy));
            }
            Acquisition::ReplyLost(error) => {
                return Err(StopError::UncertainProvider(
                    ProviderError::from_failure(
                        forge_provider_api::ProviderOperationError::new(
                            forge_provider_api::ProviderOperation::TurnInterrupt,
                            forge_provider_api::ProviderErrorKind::Runtime,
                        ),
                        None,
                    )
                    .with_source(error),
                ));
            }
        };
        let (events, turn) = live.drain_events_and_read_turn().map_err(stop_error)?;
        let running = matches!(foreground, TurnStatus::Running(_) | TurnStatus::Local);
        let scope = match foreground {
            TurnStatus::Running(scope) => Some(scope),
            TurnStatus::Local | TurnStatus::Idle | TurnStatus::Blocked => {
                turn.steering_scope().cloned()
            }
        };
        let target = if turn.waiting_for_checks && matches!(self.id, StopId::Shutdown(_)) {
            None
        } else {
            turn.exchange.as_deref().map(InterruptedExchange::new)
        };
        drop(turn);
        let input = self.cancel_input(live, services)?;
        let checks = Self::collect_checks(
            &services.observer.check_runner,
            !matches!(self.id, StopId::Input(_))
                && self.intent.collects_checks(),
        )
        .map_err(stop_error)?;
        // A failed thread lookup must release the permit before recovery can reopen it.
        let control = self.control.take();
        self.invocation = scope
            .map(|scope| InvocationCollection::new(live, scope))
            .transpose()?;
        self.control = control;
        if running || self.invocation.is_some() || !checks.is_empty() {
            self.foreground_signals.push_back(
                crate::session::ForegroundSignal::CollectionStarted(self.intent.foreground_action()),
            );
            services.cancellation.block_submissions();
            let resources = services.stop_resources();
            let cancel_approvals = !matches!(self.intent, StopIntent::WriteScope);
            let provider_guard = self.provider_guard.clone();
            let invocation = self.invocation.clone();
            let task = tokio::spawn(async move {
                collect_resources(
                    &resources,
                    checks,
                    cancel_approvals,
                    provider_guard,
                    invocation,
                )
                .await
            });
            self.stage = StopStage::Collecting { target, task };
        } else {
            self.stage = StopStage::Draining { target };
        }
        Ok(StopProgress::Waiting {
            events,
            input,
        })
    }

    fn cancel_input(
        &self,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<Option<Box<crate::session::input::InputUpdate>>, StopError> {
        if !matches!(self.intent, StopIntent::Cancel(_)) {
            return Ok(None);
        }
        let command = match &self.id {
            StopId::Command(id) => Some(id.as_str()),
            StopId::Shutdown(_) => None,
            StopId::Input(_) => unreachable!("input never explicitly cancels a turn"),
        };
        let notices = live.cancel_and_report_questions().map_err(stop_error)?;
        services.publish_settled_task_notices(notices);
        let update = services.observer.input.suspend(true, command).map_err(stop_error)?;
        Ok(Some(Box::new(update)))
    }

    fn finish_collection(
        &mut self,
        result: Result<(), ProviderError>,
        live: &mut Session,
    ) -> Result<StopProgress, StopError> {
        let StopStage::Collecting { target, .. } = &mut self.stage else {
            return Err(StopError::Uncertain);
        };
        if let Err(error) = result {
            self.stage = StopStage::Uncertain;
            return Err(StopError::UncertainProvider(error));
        }
        let events = live.finish_turn_collection(
            target.as_ref().map(|exchange| &exchange.id),
            self.intent.collected_status(true),
        );
        self.stage = StopStage::Draining { target: target.take() };
        let events = events.map_err(stop_error)?;
        self.foreground_signals
            .push_back(collection_completed_signal(
                self.intent,
                self.invocation.as_ref(),
            ));
        Ok(StopProgress::Waiting {
            events,
            input: None,
        })
    }

    fn report_pending(
        &mut self,
        services: &SessionServices,
    ) -> Result<StopProgress, StopError> {
        self.timing.pending_published = true;
        let policy = self
            .timing
            .policy
            .expect("pending reports require a cleanup policy");
        let update = crate::session::updates::SessionUpdate::CleanupProgress {
            operation_id: self.id.operation_id(),
            policy,
            progress: forge_provider_api::CleanupProgress::Pending,
        };
        let event = crate::session::updates::encode_session_event(
            services.observer.session_id(),
            &update,
        )
        .map_err(|error| StopError::Domain(error.into()))?;
        Ok(StopProgress::Waiting {
            events: vec![event],
            input: None,
        })
    }

    fn finish_turn(
        &mut self,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<StopProgress, StopError> {
        let StopStage::Draining { target } = &mut self.stage else {
            return Err(StopError::Uncertain);
        };
        services.cancellation.arm();
        if !matches!(self.intent, StopIntent::Cancel(_)) {
            let events = live.drain_session_events().map_err(stop_error)?;
            let current = live.current_exchange().map_err(stop_error)?;
            if let (Some(original), Some(selected)) = (target.as_ref(), &current)
                && original.id.as_str() != selected.id.as_str()
            {
                return Err(StopError::Rejected(CommandError::ExchangeChanged));
            }
            let exchange = current
                .and(target.take())
                .and_then(InterruptedExchange::into_resume_id);
            self.stage = StopStage::Ready;
            return Ok(StopProgress::Finished {
                outcome: StopOutcome::Reconfigured { exchange },
                events,
            });
        }
        let exchange = target.as_ref().map(|exchange| &exchange.id);
        let (prior, events) = live.cancel_pending_work(exchange).map_err(stop_error)?;
        let Some(prior) = prior else {
            live.cancellation_outcome(exchange).map_err(stop_error)?;
            self.stage = StopStage::Ready;
            return Ok(StopProgress::Finished {
                outcome: StopOutcome::Cancelled,
                events,
            });
        };
        self.stage = StopStage::Settling {
            target: target.take(),
            prior: Box::new(prior),
            job: SettlementJob::Advance,
        };
        Ok(StopProgress::Waiting { events, input: None })
    }

    fn finish_checkpoint(
        &mut self,
        event: StopEvent,
        live: &mut Session,
    ) -> Result<StopProgress, StopError> {
        let StopStage::Settling {
            target, prior, job,
        } = &mut self.stage
        else {
            return Err(StopError::Uncertain);
        };
        *job = SettlementJob::Advance;
        let mut events = Vec::new();
        let action = match event {
            StopEvent::Initial(result) => live
                .apply_prior_initial(prior, result.map(|checkpoint| *checkpoint))
                .and_then(|()| {
                    live.advance_prior_finalization(prior, &mut events)
                }),
            StopEvent::Final(result) => live.apply_prior_final(
                prior,
                result.map(|result| *result),
                &mut events,
            ),
            StopEvent::ResumeClose(result) => result.and_then(|()| {
                live.advance_prior_finalization(prior, &mut events)
            }),
            StopEvent::Acquired(_)
            | StopEvent::Collected(_)
            | StopEvent::CollectionPending
            | StopEvent::CollectionDeadline
            | StopEvent::ForegroundSettled
            | StopEvent::ForegroundUnavailable => {
                unreachable!("settlement event was selected exhaustively")
            }
        };
        let action = match action {
            Ok(action) => action,
            Err(error) => return Err(self.abandon_settlement(live, error)),
        };
        *job = match action {
            PriorFinalizationAction::Ready => {
                live.cancellation_outcome(target.as_ref().map(|exchange| &exchange.id))
                    .map_err(stop_error)?;
                self.stage = StopStage::Ready;
                return Ok(StopProgress::Finished {
                    outcome: StopOutcome::Cancelled,
                    events,
                });
            }
            PriorFinalizationAction::Wait(next) => SettlementJob::Wait(tokio::spawn(next.run())),
            PriorFinalizationAction::Initial(next) => SettlementJob::Initial(tokio::spawn(next.run())),
            PriorFinalizationAction::Final(next) => SettlementJob::Final(tokio::spawn(next.run())),
        };
        Ok(StopProgress::Waiting { events, input: None })
    }

    /// End a failed cancellation settlement and classify its failure for the command.
    ///
    /// Release the checkpoint lock so the next request can retry finalization.
    fn abandon_settlement(
        &mut self,
        live: &mut Session,
        error: crate::error::HarnessError,
    ) -> StopError {
        match self.stage.abandon_settlement(live, &error) {
            Ok(()) => stop_error(error),
            Err(release) => StopError::Domain(error.context(release)),
        }
    }

    /// Transfer overdue collection without aborting native work or retaining a live resolver.
    pub(super) fn into_retained(self) -> StoppedWork {
        StoppedWork {
            stage: self.stage,
            control: self.control,
            intent: self.intent,
            collect_checks: !matches!(self.id, StopId::Input(_))
                && self.intent.collects_checks(),
            jobs: Vec::new(),
            compaction_jobs: Vec::new(),
            compactions: Vec::new(),
            lost_compactions: Vec::new(),
            provider_guard: self.provider_guard,
            invocation: self.invocation,
            uncommitted: self.uncommitted,
            collection_backstop_expired: false,
        }
    }
}

/// Identify which command, input or shutdown requested Stop.
#[derive(Clone)]
enum StopId {
    Shutdown(uuid::Uuid),
    Command(CommandId),
    Input(InputRevision),
}

impl StopId {
    fn operation_id(&self) -> String {
        match self {
            Self::Command(id) => id.as_str().into(),
            Self::Shutdown(id) => format!("owner-shutdown:{id}"),
            Self::Input(input) => {
                format!("input-preparation:{}:{}", input.id.as_str(), input.revision)
            }
        }
    }
}

/// Preserve cleanup resources after a failed or timed-out command observation.
pub(super) struct StoppedWork {
    stage: StopStage,
    control: Option<OwnedSemaphorePermit>,
    intent: StopIntent,
    collect_checks: bool,
    jobs: Vec<tokio::task::JoinHandle<Result<(), ProviderError>>>,
    provider_guard: Option<ProviderReadGuard>,
    invocation: Option<InvocationCollection>,
    compaction_jobs: Vec<(
        super::command::ContextCompactionId,
        tokio::task::JoinHandle<crate::session::CompactionResult>,
    )>,
    compactions: Vec<crate::session::CompactionResult>,
    lost_compactions: Vec<super::command::ContextCompactionId>,
    uncommitted: Option<StopEvent>,
    collection_backstop_expired: bool,
}

impl StoppedWork {
    /// Keep the permit while recovering a settings change that failed before the turn stopped.
    pub(super) fn configuration(control: Option<OwnedSemaphorePermit>) -> Self {
        Self {
            stage: StopStage::Uncertain,
            control,
            intent: StopIntent::Reconfigure {
                checks: CheckCollectionPolicy::Preserve,
            },
            collect_checks: true,
            jobs: Vec::new(),
            compaction_jobs: Vec::new(),
            compactions: Vec::new(),
            lost_compactions: Vec::new(),
            provider_guard: None,
            invocation: None,
            uncommitted: None,
            collection_backstop_expired: false,
        }
    }

    /// Retain settings I/O until its native lane has settled, even after a command timeout.
    pub(super) fn retain_job(&mut self, job: tokio::task::JoinHandle<Result<(), ProviderError>>) {
        self.jobs.push(job);
    }

    /// Join a worker whose caller no longer needs the result.
    pub(super) fn retain_worker<T: Send + 'static>(&mut self, worker: tokio::task::JoinHandle<T>) {
        self.retain_job(tokio::spawn(async move {
            worker
                .await
                .map(drop)
                .map_err(|_| ProviderError::MutationUnconfirmed)
        }));
    }

    /// Retain the actual compaction worker and the attempt whose history it must settle.
    pub(super) fn retain_compaction(
        &mut self,
        id: super::command::ContextCompactionId,
        task: tokio::task::JoinHandle<crate::session::CompactionResult>,
    ) {
        self.compaction_jobs.push((id, task));
    }

    /// Keep the compaction result until the session can record it.
    pub(super) fn retain_compaction_result(
        &mut self,
        result: crate::session::CompactionResult,
    ) {
        self.compactions.push(result);
    }

    /// Retain the durable attempt whose worker result was lost.
    pub(super) fn retain_lost_compaction(&mut self, id: super::command::ContextCompactionId) {
        self.lost_compactions.push(id);
    }

    /// Record late compaction results without changing the original command failure.
    pub(super) fn apply_compaction_facts(
        &mut self,
        live: &mut Session,
    ) -> Result<Vec<crate::session::updates::SessionUpdate>, StopError> {
        let mut updates = Vec::new();
        while let Some(result) = self.compactions.last() {
            let (pending_updates, _historical_failure) = live
                .save_manual_compaction_result(result)
                .map_err(stop_error)?;
            self.compactions.pop();
            updates.extend(pending_updates.into_updates());
        }
        while let Some(id) = self.lost_compactions.last() {
            let pending_updates = live
                .mark_compaction_unconfirmed(id.as_str())
                .map_err(stop_error)?;
            self.lost_compactions.pop();
            updates.extend(pending_updates.into_updates());
        }
        Ok(updates)
    }

    /// Exclude provider replacement until retained configuration work and cleanup settle.
    pub(super) fn retain_provider(&mut self, provider_guard: Option<ProviderReadGuard>) {
        self.provider_guard = provider_guard;
    }

    /// Retire an overdue binding only while its native interrupt remains unconfirmed.
    pub(super) async fn collect(&mut self, services: &StopResources) -> Result<(), ProviderError> {
        let invocation = self.invocation.clone();
        let collected = {
            let collect = self.collect_native(services);
            tokio::pin!(collect);
            match tokio::time::timeout(STOP_COLLECTION_BACKSTOP, &mut collect).await {
                Ok(result) => Some(result),
                Err(_) => match native_interrupt_progress(invocation.as_ref()) {
                    Some(crate::session::provider::NativeInterrupt::Pending {
                        started_at, ..
                    }) => tokio::time::timeout_at(started_at + STOP_COLLECTION_BACKSTOP, collect)
                        .await
                        .ok(),
                    _ => None,
                },
            }
        };
        if let Some(result) = collected {
            return result;
        }
        self.collection_backstop_expired = true;
        let mut secondary = Vec::new();
        let disposition = match self.retire_overdue_interrupt(services).await {
            Ok(false) => return Err(ProviderError::MutationUnconfirmed),
            Ok(true) => forge_provider_api::FailureDisposition::Invalidated,
            Err(error) => {
                secondary.push(error);
                forge_provider_api::FailureDisposition::Uncertain
            }
        };
        match tokio::time::timeout(STOP_COLLECTION_BACKSTOP, self.collect_native(services)).await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => secondary.push(error),
            Err(_) => secondary.push(abandoned_collection(disposition)),
        }
        let primary = abandoned_collection(disposition);
        if secondary.is_empty() {
            return Err(primary);
        }
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        })
    }

    /// Get whether collection lacks host evidence after a confirmed native response.
    pub(super) fn host_collection_unconfirmed(&self) -> bool {
        match native_interrupt_progress(self.invocation.as_ref()) {
            Some(crate::session::provider::NativeInterrupt::Answered {
                result: Ok(()), ..
            }) => true,
            Some(crate::session::provider::NativeInterrupt::NotStarted) => {
                self.collection_backstop_expired
            }
            _ => false,
        }
    }

    async fn retire_overdue_interrupt(
        &self,
        services: &StopResources,
    ) -> Result<bool, ProviderError> {
        let Some(invocation) = &self.invocation else {
            return Ok(false);
        };
        let Some(attempt) = invocation.interrupt_attempt.get() else {
            return Ok(false);
        };
        let progress = attempt.progress.borrow().clone();
        let (scope, cause, message) = match progress {
            crate::session::provider::NativeInterrupt::Pending { scope, started_at }
                if started_at.elapsed() >= STOP_COLLECTION_BACKSTOP =>
            {
                (
                    scope,
                    "stop_interrupt_timeout",
                    format!(
                        "The provider did not answer the native interrupt within {} seconds.",
                        STOP_COLLECTION_BACKSTOP.as_secs()
                    ),
                )
            }
            crate::session::provider::NativeInterrupt::Answered {
                scope,
                result: Err(error),
            } if !crate::session::provider::interrupt_ownership_failure(&error) => (
                scope,
                "stop_interrupt_failed",
                format!("The provider failed the native interrupt. {error:#}"),
            ),
            crate::session::provider::NativeInterrupt::Answered {
                result: Err(error), ..
            } => {
                publish_retained_interrupt_failure(services, &error);
                return Ok(false);
            }
            _ => return Ok(false),
        };
        services.publications.stop_interrupt(
            &services.session_id,
            cause,
            &message,
            Some(crate::session::notification::Severity::Error),
        );
        // Shutdown may start without the command's provider read lock.
        let _provider_guard = if self.provider_guard.is_some() {
            None
        } else if let Ok(lease) = services.provider.lane.try_read() {
            Some(lease)
        } else {
            return Ok(false);
        };
        let same_provider = {
            let current = services.provider.snapshot();
            std::sync::Arc::ptr_eq(&attempt.provider, &current)
        };
        if !same_provider
            || scope.thread_id() != invocation.scope.thread_id()
            || scope.exchange_id != invocation.scope.exchange_id
            || !invocation
                .engine
                .active_invocation_scope()?
                .is_some_and(|active| active == scope)
        {
            return Ok(false);
        }
        attempt
            .provider
            .retire_interrupted_binding(&invocation.scope.thread(), &invocation.engine)
            .await?;
        Ok(true)
    }

    /// Finish joining provider work after the original command has answered.
    async fn collect_native(&mut self, services: &StopResources) -> Result<(), ProviderError> {
        let mut retained_errors = Vec::new();
        // A yielded join result has already consumed its handle; retain its evidence without awaiting it again.
        if let Some(event) = self.uncommitted.take() {
            match event {
                StopEvent::Acquired(acquired) => {
                    self.retain_permit(acquired, &mut retained_errors);
                }
                StopEvent::Collected(result) => {
                    if let Err(error) = result {
                        retained_errors.push(error);
                    }
                    if let StopStage::Collecting { target, .. } = &mut self.stage {
                        self.stage = StopStage::Draining { target: target.take() };
                    }
                }
                event @ (StopEvent::ResumeClose(_)
                | StopEvent::Initial(_)
                | StopEvent::Final(_)) => {
                    if let StopStage::Settling { job, .. } = &mut self.stage {
                        *job = SettlementJob::Advance;
                    }
                    self.uncommitted = Some(event);
                }
                StopEvent::CollectionPending
                | StopEvent::CollectionDeadline
                | StopEvent::ForegroundSettled
                | StopEvent::ForegroundUnavailable => {}
            }
        }
        while let Some(job) = self.jobs.last_mut() {
            let result = job.await;
            self.jobs.pop();
            match result {
                Ok(Ok(())) => {}
                Ok(Err(error)) => retained_errors.push(error),
                Err(error) => retained_errors.push(collection_worker_failure(error)),
            }
        }
        while let Some((id, task)) = self.compaction_jobs.last_mut() {
            let result = task.await;
            let id = id.clone();
            self.compaction_jobs.pop();
            match result {
                Ok(result) => self.compactions.push(result),
                Err(error) => {
                    retained_errors.push(collection_worker_failure(error));
                    self.lost_compactions.push(id);
                }
            }
        }
        if let StopStage::Acquiring(task) = &mut self.stage {
            let acquired = task.await.unwrap_or_else(Acquisition::ReplyLost);
            self.retain_permit(acquired, &mut retained_errors);
        }
        let collected = match &mut self.stage {
            StopStage::Collecting { target, task } => {
                let result = task.await.unwrap_or_else(|error| Err(collection_worker_failure(error)));
                self.stage = StopStage::Draining { target: target.take() };
                result
            }
            StopStage::Uncertain
            | StopStage::Draining { .. }
            | StopStage::Ready
            | StopStage::Settling { .. } => {
                match ExchangeStop::collect_checks(&services.checks, self.collect_checks) {
                    Ok(checks) => {
                        collect_resources(
                            services,
                            checks,
                            !matches!(self.intent, StopIntent::WriteScope),
                            self.provider_guard.clone(),
                            self.invocation.clone(),
                        )
                        .await
                    }
                    Err(error) => Err(collection_failure(error)),
                }
            }
            StopStage::Acquiring(_) => unreachable!("acquisition has already been joined"),
        };
        if let Err(error) = collected {
            retained_errors.push(error);
        }
        let mut errors = retained_errors.into_iter();
        match errors.next() {
            None => Ok(()),
            Some(primary) => {
                let secondary = errors.collect::<Vec<_>>();
                if secondary.is_empty() {
                    Err(primary)
                } else {
                    Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary,
                    })
                }
            }
        }
    }

    /// Retain an acquired permit whether the stop loop or cleanup joined the worker.
    fn retain_permit(&mut self, acquired: Acquisition, errors: &mut Vec<ProviderError>) {
        self.stage = StopStage::Uncertain;
        match acquired {
            Acquisition::Ready(control) => self.control = control,
            Acquisition::Unavailable => {}
            Acquisition::ReplyLost(error) => errors.push(collection_worker_failure(error)),
        }
    }

    /// Report the result of late cleanup to the foreground turn.
    pub(super) fn collection_completed_signal(&self) -> crate::session::ForegroundSignal {
        collection_completed_signal(self.intent, self.invocation.as_ref())
    }

    /// Join already-started checkpoint/observation work after host interruption is requested.
    pub(super) async fn drain_host(&mut self) -> crate::error::Result<()> {
        // A yielded settlement result has already consumed its join handle.
        match self.uncommitted.take() {
            Some(StopEvent::ResumeClose(result)) => return result,
            Some(StopEvent::Initial(result)) => return result.map(drop),
            Some(StopEvent::Final(result)) => return result.map(drop),
            other => self.uncommitted = other,
        }
        let StopStage::Settling { job, .. } = &mut self.stage else {
            return Ok(());
        };
        let result = match job {
            SettlementJob::Advance => return Ok(()),
            SettlementJob::Wait(task) => task.await,
            SettlementJob::Initial(task) => task.await.map(|result| result.map(drop)),
            SettlementJob::Final(task) => task.await.map(|result| result.map(drop)),
        };
        *job = SettlementJob::Advance;
        result?
    }

    /// Release the prior finalization of a settlement that its failed or overdue command left.
    ///
    /// Call this after `drain_host` has joined the checkpoint job. The next request can
    /// then retry finalization with the recorded error.
    pub(super) fn abandon_settlement(
        &mut self,
        live: &mut Session,
    ) -> crate::error::Result<()> {
        self.stage.abandon_settlement(
            live,
            &crate::error::HarnessError::Rejected(
                "cancellation settlement ended before it finalized the exchange".to_owned(),
            ),
        )
    }

    /// Release the provider and control permits after the host jobs finish.
    pub(super) fn release_guards(&mut self) {
        self.provider_guard.take();
        self.control.take();
    }

    /// Apply late collection evidence without rewriting the historical failed command result.
    pub(super) fn apply_collected(
        &self,
        live: &mut Session,
    ) -> Result<Vec<forge_protocol::message::SessionEvent>, StopError> {
        let target = match &self.stage {
            StopStage::Collecting { target, .. }
            | StopStage::Draining { target }
            | StopStage::Settling { target, .. } => target.as_ref(),
            StopStage::Acquiring(_) | StopStage::Uncertain | StopStage::Ready => None,
        };
        live.finish_turn_collection(
            target.map(|exchange| &exchange.id),
            self.intent.collected_status(false),
        )
        .map_err(stop_error)
    }
}

/// Report whether the session must wait for more work or answer the stop request.
pub(super) enum StopProgress {
    Waiting {
        events: Vec<forge_protocol::message::SessionEvent>,
        input: Option<Box<crate::session::input::InputUpdate>>,
    },
    Finished {
        outcome: StopOutcome,
        events: Vec<forge_protocol::message::SessionEvent>,
    },
}

/// Preserve collection uncertainty separately from a failure that is safe to record normally.
#[derive(Debug, thiserror::Error)]
pub(super) enum StopError {
    #[error(transparent)]
    Rejected(CommandError),
    #[error("native collection exceeded its deadline and remains owned")]
    Overdue,
    #[error("execution collection remains uncertain")]
    Uncertain,
    #[error("execution collection remains uncertain: {0}")]
    UncertainProvider(#[source] ProviderError),
    #[error("cancellation state could not be committed: {0}")]
    Domain(#[source] crate::error::HarnessError),
}

/// Report the next change in the interrupted turn or its cleanup.
pub(super) enum StopEvent {
    /// Outcome of waiting for the session's control permit.
    Acquired(Acquisition),
    /// Completed native, approval, check collection attempt.
    Collected(Result<(), ProviderError>),
    /// Report progress once while cleanup continues.
    CollectionPending,
    /// The command deadline has passed and cleanup is still running.
    CollectionDeadline,
    /// The active turn and its pending work have finished.
    ForegroundSettled,
    /// Another failed collection already fenced foreground execution.
    ForegroundUnavailable,
    /// Continue closing the previous exchange, propagating any wait error.
    ResumeClose(crate::error::Result<()>),
    /// Initial checkpoint work ended without mutating session state in its worker.
    Initial(crate::error::Result<Box<crate::session::checkpoints::CheckpointRecord>>),
    /// Final checkpoint work ended without mutating session state in its worker.
    Final(crate::error::Result<Box<crate::session::FinalCheckpointResult>>),
}

/// Distinguish a closed permit from a failed acquisition task.
pub(super) enum Acquisition {
    /// Steering interrupts can proceed without a permit.
    Ready(Option<OwnedSemaphorePermit>),
    /// Control admission ended before collection began.
    Unavailable,
    /// The acquisition worker's result was lost.
    ReplyLost(tokio::task::JoinError),
}

/// Keep one command's response clock separate from the lifetime of its cleanup workers.
struct StopTiming {
    admitted_at: tokio::time::Instant,
    policy: Option<forge_provider_api::CleanupPolicy>,
    pending_published: bool,
}

impl StopTiming {
    /// Capture the operation policy once before any acquisition or collection work starts.
    fn new(id: &StopId, intent: StopIntent, admitted_at: tokio::time::Instant) -> Self {
        let policy = match (id, intent) {
            (StopId::Shutdown(_), _) => Some(forge_provider_api::CleanupPolicy::Close),
            (_, StopIntent::Cancel(_)) => Some(forge_provider_api::CleanupPolicy::Cancellation),
            (
                _,
                StopIntent::Reconfigure { .. }
                | StopIntent::SteeringInterrupt
                | StopIntent::WriteScope,
            ) => None,
        };
        Self {
            admitted_at,
            policy,
            pending_published: false,
        }
    }

    /// Get the original response boundary without resetting it at a phase transition.
    fn response_at(&self) -> tokio::time::Instant {
        self.admitted_at
            + self
                .policy
                .map_or(std::time::Duration::from_secs(30), |policy| {
                    policy.response_after()
                })
    }

    /// Get the next unpublished report while preserving the command's original deadline.
    fn next_at(&self) -> tokio::time::Instant {
        match self.policy {
            Some(policy) if !self.pending_published => self.admitted_at + policy.pending_after(),
            Some(_) | None => self.response_at(),
        }
    }

    /// Observe the elapsed reporting boundary without deciding native settlement.
    fn event(&self) -> StopEvent {
        if tokio::time::Instant::now() >= self.response_at() {
            return StopEvent::CollectionDeadline;
        }
        StopEvent::CollectionPending
    }
}

/// Keep only the ID and original pause state across a provider interruption.
struct InterruptedExchange {
    id: ExchangeId,
    can_resume: bool,
}

impl InterruptedExchange {
    fn new(exchange: &super::Exchange) -> Self {
        Self {
            id: exchange.id.as_str().into(),
            can_resume: !matches!(
                exchange.activity(),
                ExchangeActivity::Paused | ExchangeActivity::Settled,
            ),
        }
    }

    fn into_resume_id(self) -> Option<ExchangeId> {
        self.can_resume.then_some(self.id)
    }
}

enum StopStage {
    Acquiring(tokio::task::JoinHandle<Acquisition>),
    Collecting {
        target: Option<InterruptedExchange>,
        task: tokio::task::JoinHandle<Result<(), ProviderError>>,
    },
    Draining {
        target: Option<InterruptedExchange>,
    },
    Settling {
        target: Option<InterruptedExchange>,
        prior: Box<PriorFinalization>,
        job: SettlementJob,
    },
    Ready,
    Uncertain,
}

impl StopStage {
    /// Release the finalization fence if Stop failed while closing an exchange.
    fn abandon_settlement(
        &mut self,
        live: &mut Session,
        error: &crate::error::HarnessError,
    ) -> crate::error::Result<()> {
        if !matches!(self, Self::Settling { .. }) {
            return Ok(());
        }
        let Self::Settling { mut prior, .. } = std::mem::replace(self, Self::Uncertain) else {
            unreachable!("the stop was settling an exchange")
        };
        live.abort_prior_finalization(&mut prior, error)
    }
}

enum SettlementJob {
    Advance,
    Wait(tokio::task::JoinHandle<crate::error::Result<()>>),
    Initial(
        tokio::task::JoinHandle<
            crate::error::Result<crate::session::checkpoints::CheckpointRecord>,
        >,
    ),
    Final(
        tokio::task::JoinHandle<crate::error::Result<crate::session::FinalCheckpointResult>>,
    ),
}

impl StopEvent {
    /// Get the finite log label without exposing provider or caller payloads.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Acquired(_) => "ownership_acquired",
            Self::Collected(_) => "native_collected",
            Self::CollectionPending => "collection_pending",
            Self::CollectionDeadline => "collection_deadline",
            Self::ForegroundSettled => "foreground_settled",
            Self::ForegroundUnavailable => "foreground_unavailable",
            Self::ResumeClose(_) => "resume_close",
            Self::Initial(_) => "initial_checkpoint_collected",
            Self::Final(_) => "final_checkpoint_collected",
        }
    }
}

/// Carry exact native withdrawal evidence with the foreground collection outcome.
fn collection_completed_signal(
    intent: StopIntent,
    invocation: Option<&InvocationCollection>,
) -> crate::session::ForegroundSignal {
    let withdrawn = invocation.and_then(|invocation| {
        let proof = invocation.collection.lock().ok()?;
        proof.as_ref()?.withdrawn.clone()
    });
    crate::session::ForegroundSignal::CollectionCompleted(intent.foreground_action(), withdrawn)
}

fn native_interrupt_progress(
    invocation: Option<&InvocationCollection>,
) -> Option<crate::session::provider::NativeInterrupt> {
    let attempt = invocation?.interrupt_attempt.get()?;
    Some(attempt.progress.borrow().clone())
}

fn publish_retained_interrupt_failure(services: &StopResources, error: &ProviderError) {
    let (code, message) = if crate::session::provider::interrupt_ownership_failure(error) {
        (
            "stop_scope_unavailable",
            format!("Forge could not verify the native interrupt's invocation. {error:#}"),
        )
    } else {
        (
            "stop_interrupt_failed",
            format!("The provider failed the native interrupt. {error:#}"),
        )
    };
    services.publications.stop_interrupt(
        &services.session_id,
        code,
        &message,
        Some(crate::session::notification::Severity::Error),
    );
}

/// Collect native callbacks and the selected check without mutable session state access.
async fn collect_resources(
    services: &StopResources,
    check_ids: Vec<String>,
    cancel_approvals: bool,
    provider_guard: Option<ProviderReadGuard>,
    invocation: Option<InvocationCollection>,
) -> Result<(), ProviderError> {
    let provider_guard = match provider_guard {
        Some(provider_guard) => provider_guard,
        None => services.provider.read().await,
    };
    let session = &services.session_id;
    let root_thread = crate::session::provider::ThreadIdentity::root(session);
    let approvals = async {
        if cancel_approvals {
            services
                .permissions
                .cancel_thread(&root_thread, None)
                .map_err(collection_failure)
        } else {
            Ok(())
        }
    };
    let native = async {
        let Some(invocation) = &invocation else {
            return Ok(());
        };
        invocation
            .interrupt_attempt
            .get_or_init(|| InterruptAttempt {
            provider: provider_guard.provider.clone(),
                progress: tokio::sync::watch::Sender::new(
                    crate::session::provider::NativeInterrupt::default(),
                ),
            });
        let attempt = invocation
            .interrupt_attempt
            .get()
            .expect("native progress installed");
        let collected = invocation
            .engine
            .collect_exchange(
                invocation.scope.clone(),
                invocation.input,
                Some(attempt.progress.clone()),
            )
            .await;
        if collected.is_err()
            && let crate::session::provider::NativeInterrupt::Answered {
                result: Err(error), ..
            } = &*attempt.progress.borrow()
        {
            publish_retained_interrupt_failure(services, error);
        }
        let collection = collected?;
        *invocation
            .collection
            .lock()
            .map_err(|_| ProviderError::MutationUnconfirmed)? = Some(collection);
        Ok(())
    };
    let checks = async {
        for check in check_ids {
            loop {
                let run = services.checks.status(&check, 60_000, true).await?;
                if run.state != crate::session::checks::CheckState::Running {
                    break;
                }
            }
        }
        Ok::<(), crate::error::HarnessError>(())
    };
    let (approvals, native, checks) = tokio::join!(approvals, native, checks);
    let mut errors = Vec::new();
    for outcome in [approvals, native, checks.map_err(collection_failure)] {
        if let Err(error) = outcome {
            errors.push(error);
        }
    }
    let Some(primary) = errors.pop() else {
        return Ok(());
    };
    if errors.is_empty() {
        return Err(primary);
    }
    Err(ProviderError::Combined {
        primary: Box::new(primary),
        secondary: errors,
    })
}

/// Report a session error to the provider cleanup worker.
fn collection_failure(error: crate::error::HarnessError) -> ProviderError {
    let error = crate::session::provider::lifecycle_error::classify(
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

/// Keep native observation loss distinct from an uncommitted host-state write.
fn stop_error(error: crate::error::HarnessError) -> StopError {
    match error.into_kind() {
        crate::error::HarnessError::ProviderError(error) => {
            StopError::UncertainProvider(*error)
        }
        error => StopError::Domain(error),
    }
}

fn collection_worker_failure(error: tokio::task::JoinError) -> ProviderError {
    ProviderError::from_failure(
        forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnInterrupt,
            forge_provider_api::ProviderErrorKind::Runtime,
        ),
        None,
    )
    .with_source(error)
}
