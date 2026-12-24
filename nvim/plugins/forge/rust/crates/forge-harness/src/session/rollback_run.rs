//! Stop the turn, run rollback work, and hand its result back to the session.

use forge_protocol::message::SessionEvent;
use tokio::{
    sync::{OwnedRwLockWriteGuard, OwnedSemaphorePermit},
    task::JoinHandle,
};

use super::{
    command::{CancelledInputPolicy, Command, CommandError},
    failure::OperationError,
    command_queue::QueuedCommand,
    rollback::{RollbackError, RollbackOutcome},
    rollback_job::RollbackJobResult,
    services::SessionServices,
    exchange_stop::{
        ExchangeStop, StoppedWork, StopIntent, StopEvent, StopOutcome,
        StopProgress, TurnStatus,
    },
};

/// Own the admitted rollback and every resource required to finish or collect it.
pub(super) struct RollbackRun {
    /// Keep the command available until the session records its result.
    pub(super) command: QueuedCommand,
    stage: RollbackStage,
    stop: Option<ExchangeStop>,
    control: Option<OwnedSemaphorePermit>,
    provider_lock: Option<OwnedRwLockWriteGuard<()>>,
}

impl RollbackRun {
    /// Pass Stop updates to the active turn in order.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::ForegroundSignal> {
        self.stop
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }
    /// Get whether this rollback changes history and therefore closes invocation tool admission.
    pub(super) fn closes_tool_admission(&self) -> bool {
        let Command::Rollback(intent) = &self.command.request.command else {
            unreachable!("rollback stage retains its typed intent")
        };
        intent.requires_collection()
    }
    /// Stop the active turn when the rollback needs a settled checkpoint.
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let Command::Rollback(intent) = &command.request.command else {
            unreachable!("rollback stages receive rollback commands")
        };
        let (stage, stop) = if intent.requires_collection() {
            (
                RollbackStage::Collecting,
                Some(ExchangeStop::start(
                    command.request.id.clone(),
                    StopIntent::Cancel(CancelledInputPolicy::Retain),
                    services,
                    None,
                    None,
                )),
            )
        } else {
            let control = services.control.clone();
            (
                RollbackStage::LockingSession(tokio::spawn(async move {
                    tokio::time::timeout(
                        std::time::Duration::from_secs(60),
                        control.acquire_owned(),
                    )
                    .await
                    .ok()
                    .and_then(Result::ok)
                    .ok_or(CommandError::ProviderBusy)
                })),
                None,
            )
        };
        Self {
            command,
            stage,
            stop,
            control: None,
            provider_lock: None,
        }
    }

    /// Wait for the next Stop update, lock acquisition, or job result.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> RollbackEvent {
        match &mut self.stage {
            RollbackStage::LockingSession(task) => match task.await {
                Ok(result) => RollbackEvent::SessionLocked(result),
                Err(error) => RollbackEvent::JoinFailed(error),
            },
            RollbackStage::LockingProvider(task) => match task.await {
                Ok(result) => RollbackEvent::ProviderLocked(result),
                Err(error) => RollbackEvent::JoinFailed(error),
            },
            RollbackStage::Collecting => RollbackEvent::Stop(
                self.stop
                    .as_mut()
                    .expect("rollback is waiting for Stop")
                    .next(foreground.clone())
                    .await,
            ),
            RollbackStage::StartJob => RollbackEvent::StartJob,
            RollbackStage::Running { task, deadline } => tokio::select! {
                biased;
                    result = task => match result {
                        Ok(result) => RollbackEvent::JobFinished(result),
                        Err(error) => RollbackEvent::JoinFailed(error),
                    },
                _ = tokio::time::sleep_until(*deadline) => RollbackEvent::Deadline,
            },
            RollbackStage::Apply(_) => RollbackEvent::Apply,
            RollbackStage::Consumed => std::future::pending().await,
        }
    }

    /// Apply the next rollback result or hold it while session storage is unavailable.
    pub(super) fn update(
        &mut self,
        event: RollbackEvent,
        foreground: TurnStatus,
        live: &mut crate::session::Session,
        services: &SessionServices,
        can_apply: bool,
    ) -> Result<RollbackProgress, OperationError> {
        if matches!(
            &event,
            RollbackEvent::SessionLocked(_)
                | RollbackEvent::ProviderLocked(_)
                | RollbackEvent::JobFinished(_)
                | RollbackEvent::JoinFailed(_)
        ) {
            // The join handle has already yielded. Recovery must never poll it again.
            self.stage = RollbackStage::Consumed;
        }
        if !can_apply {
            match event {
                RollbackEvent::SessionLocked(result) => {
                    self.control = result.ok();
                }
                RollbackEvent::JoinFailed(error) => {
                    return Err(OperationError::WorkerFailed(error));
                }
                RollbackEvent::ProviderLocked(result) => {
                    self.provider_lock = result.ok();
                }
                RollbackEvent::JobFinished(result) => {
                    self.stage = RollbackStage::Apply(result);
                }
                RollbackEvent::Stop(event) => {
                    self.stop.as_mut()
                        .expect("rollback has an active Stop operation")
                        .retain_uncommitted(event);
                }
                RollbackEvent::StartJob | RollbackEvent::Apply | RollbackEvent::Deadline => {}
            }
            return Err(OperationError::StorageUncommitted);
        }
        match event {
            RollbackEvent::JoinFailed(error) => {
                Err(OperationError::WorkerFailed(error))
            }
            RollbackEvent::SessionLocked(result) => {
                self.control = Some(result.map_err(|failure| {
                    OperationError::Stop(super::exchange_stop::StopError::Rejected(
                        failure,
                    ))
                })?);
                self.stage = RollbackStage::StartJob;
                Ok(RollbackProgress::waiting())
            }
            RollbackEvent::Stop(event) => {
                match self
                    .stop
                    .as_mut()
                    .expect("rollback waits for Stop")
                    .update(event, foreground, live, services)
                    .map_err(OperationError::Stop)?
                {
                    StopProgress::Waiting { events, input } => {
                        Ok(RollbackProgress::Waiting { events, input })
                    }
                    StopProgress::Finished {
                        outcome: StopOutcome::Cancelled,
                        events,
                    } => {
                        self.stage = RollbackStage::StartJob;
                        Ok(RollbackProgress::Waiting {
                            events,
                            input: None,
                        })
                    }
                    StopProgress::Finished {
                        outcome: StopOutcome::Reconfigured { .. },
                        ..
                    } => {
                        unreachable!("rollback cancels execution before changing its history")
                    }
                }
            }
            RollbackEvent::StartJob => {
                let Command::Rollback(intent) = &self.command.request.command else {
                    unreachable!("rollback retains its original typed intent")
                };
                if intent.requires_collection() && self.provider_lock.is_none() {
                    let lane = services.provider.lane.clone();
                    self.stage = RollbackStage::LockingProvider(tokio::spawn(async move {
                        tokio::time::timeout(std::time::Duration::from_secs(60), lane.write_owned())
                            .await
                            .map_err(|_| CommandError::ProviderBusy)
                    }));
                    return Ok(RollbackProgress::waiting());
                }
                match live.rollback_job(intent) {
                    Ok(job) => {
                        self.stage = RollbackStage::Running {
                            task: tokio::spawn(job.run()),
                            deadline: tokio::time::Instant::now()
                                + std::time::Duration::from_secs(60),
                        };
                        Ok(RollbackProgress::waiting())
                    }
                    Err(failure) => Ok(RollbackProgress::Finished {
                        outcome: Err(failure),
                        events: Vec::new(),
                    }),
                }
            }
            RollbackEvent::ProviderLocked(result) => {
                self.provider_lock = Some(result.map_err(|failure| {
                    OperationError::Stop(super::exchange_stop::StopError::Rejected(
                        failure,
                    ))
                })?);
                self.stage = RollbackStage::StartJob;
                Ok(RollbackProgress::waiting())
            }
            RollbackEvent::JobFinished(result) => {
                self.stage = RollbackStage::Apply(result);
                Ok(RollbackProgress::waiting())
            }
            RollbackEvent::Apply => {
                let RollbackStage::Apply(result) =
                    std::mem::replace(&mut self.stage, RollbackStage::Consumed)
                else {
                    unreachable!("rollback has no job result")
                };
                match live.finish_rollback(*result) {
                    Ok((outcome, events)) => Ok(RollbackProgress::Finished {
                        outcome: Ok(outcome),
                        events,
                    }),
                    Err(failure) => Ok(RollbackProgress::Finished {
                        outcome: Err(failure),
                        events: Vec::new(),
                    }),
                }
            }
            RollbackEvent::Deadline => Err(OperationError::JobDeadline),
        }
    }

    /// Keep the job and its locks alive while late results are collected.
    pub(super) fn into_recovery(self) -> (QueuedCommand, RollbackRecovery) {
        (
            self.command,
            RollbackRecovery {
                stage: self.stage,
                stop: self.stop,
                control: self.control,
                provider_lock: self.provider_lock,
            },
        )
    }
}

/// Keep the rollback and its locks alive after the caller receives a timeout.
pub(super) struct RollbackRecovery {
    stage: RollbackStage,
    stop: Option<ExchangeStop>,
    control: Option<OwnedSemaphorePermit>,
    provider_lock: Option<OwnedRwLockWriteGuard<()>>,
}

impl RollbackRecovery {
    /// Collect the outstanding job result or lock before resuming the session.
    pub(super) async fn collect(mut self) -> Self {
        if let RollbackStage::Running { task, .. } = &mut self.stage {
            self.stage = match task.await {
                Ok(result) => RollbackStage::Apply(result),
                Err(error) => {
                    tracing::error!(%error, "rollback job failed to join during recovery");
                    RollbackStage::Consumed
                }
            };
        }
        if let RollbackStage::LockingSession(task) = &mut self.stage {
            self.control = match task.await {
                Ok(Ok(control)) => Some(control),
                Ok(Err(failure)) => {
                    tracing::error!(error = %failure, "retained rollback control acquisition failed");
                    None
                }
                Err(error) => {
                    tracing::error!(error = %error, "retained rollback control worker failed to join");
                    None
                }
            };
            self.stage = RollbackStage::Consumed;
        }
        if let RollbackStage::LockingProvider(task) = &mut self.stage {
            self.provider_lock = match task.await {
                Ok(Ok(lock)) => Some(lock),
                Ok(Err(failure)) => {
                    tracing::error!(error = %failure, "retained rollback provider lock failed");
                    None
                }
                Err(error) => {
                    tracing::error!(error = %error, "retained rollback provider lock worker failed to join");
                    None
                }
            };
            self.stage = RollbackStage::Consumed;
        }
        self
    }

    /// Apply a late rollback result while the session and provider locks are held.
    pub(super) fn apply(
        &mut self,
        live: &mut crate::session::Session,
    ) -> Result<Vec<SessionEvent>, RollbackError> {
        let stage = std::mem::replace(&mut self.stage, RollbackStage::Consumed);
        match stage {
            RollbackStage::Apply(result) => {
                let (_, events) = live.finish_rollback(*result)?;
                Ok(events)
            }
            RollbackStage::LockingSession(_)
            | RollbackStage::LockingProvider(_)
            | RollbackStage::Running { .. }
            | RollbackStage::Collecting
            | RollbackStage::StartJob
            | RollbackStage::Consumed => Ok(Vec::new()),
        }
    }

    /// Return any outstanding Stop work to the session.
    pub(super) fn into_stopped_work(self) -> StoppedWork {
        drop(self.provider_lock);
        self.stop
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| StoppedWork::configuration(self.control))
    }
}

enum RollbackStage {
    LockingSession(JoinHandle<Result<OwnedSemaphorePermit, CommandError>>),
    LockingProvider(JoinHandle<Result<OwnedRwLockWriteGuard<()>, CommandError>>),
    Collecting,
    StartJob,
    Running {
        task: JoinHandle<Box<RollbackJobResult>>,
        deadline: tokio::time::Instant,
    },
    Apply(Box<RollbackJobResult>),
    Consumed,
}

/// Report a Stop update, lock acquisition, or rollback job result.
pub(super) enum RollbackEvent {
    SessionLocked(Result<OwnedSemaphorePermit, CommandError>),
    ProviderLocked(Result<OwnedRwLockWriteGuard<()>, CommandError>),
    JoinFailed(tokio::task::JoinError),
    Stop(StopEvent),
    StartJob,
    JobFinished(Box<RollbackJobResult>),
    Apply,
    Deadline,
}

/// Return updates or a finished outcome to the session loop.
pub(super) enum RollbackProgress {
    Waiting {
        events: Vec<SessionEvent>,
        input: Option<Box<crate::session::input::InputUpdate>>,
    },
    Finished {
        outcome: Result<RollbackOutcome, RollbackError>,
        events: Vec<SessionEvent>,
    },
}

impl RollbackProgress {
    /// Wait for the next update.
    fn waiting() -> Self {
        Self::Waiting {
            events: Vec::new(),
            input: None,
        }
    }
}
