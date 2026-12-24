//! Retain owner shutdown collection through native timeouts and database failures.

use futures_util::FutureExt;

use super::{
    services::{SessionServices, StopResources},
    exchange_stop::{
        ExchangeStop, StoppedWork, StopEvent, StopError, StopProgress,
        TurnStatus,
    },
};

/// Keep the session lease alive until all shutdown effects and terminal state settle.
pub(super) struct SessionShutdown {
    pub(super) last_failure: Option<String>,
    state: ShutdownState,
    attempt_count: u8,
    signals: std::collections::VecDeque<crate::session::ForegroundSignal>,
}

impl SessionShutdown {
    /// Start internal cancellation after the admitted command has reached its finite result.
    pub(super) fn start(services: &SessionServices) -> Self {
        Self {
            state: ShutdownState::Collecting(ExchangeStop::for_shutdown(services)),
            attempt_count: 1,
            last_failure: None,
            signals: Default::default(),
        }
    }

    /// Drain the collection fact for the exact foreground being retired during shutdown.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::ForegroundSignal> {
        if let Some(signal) = self.signals.pop_front() {
            return Some(signal);
        }
        match &mut self.state {
            ShutdownState::Collecting(stop) => stop.take_collection_signal(),
            ShutdownState::Recovering(_)
            | ShutdownState::Retiring(_)
            | ShutdownState::RetirementFailed { .. }
            | ShutdownState::Settled { .. }
            | ShutdownState::Blocked { .. }
            | ShutdownState::Lost
            | ShutdownState::Complete
            | ShutdownState::Consumed => None,
        }
    }

    /// Retry a settled shutdown transaction only after a new explicit close request.
    pub(super) fn retry(&mut self, services: &SessionServices) {
        if matches!(self.state, ShutdownState::RetirementFailed { .. }) {
            let ShutdownState::RetirementFailed {
                _resources: retirement,
            } = std::mem::replace(&mut self.state, ShutdownState::Consumed)
            else {
                unreachable!("failed retirement retains its exact generation")
            };
            self.state = ShutdownState::Retiring(Self::retire(retirement));
        } else if matches!(self.state, ShutdownState::Blocked { .. }) {
            let ShutdownState::Blocked {
                _resources: retained,
            } = std::mem::replace(&mut self.state, ShutdownState::Consumed)
            else {
                unreachable!("blocked shutdown retains its original resources")
            };
            self.attempt_count = 1;
            self.state =
                ShutdownState::Recovering(Self::collect(retained, services.stop_resources()));
        } else if matches!(self.state, ShutdownState::Settled { .. }) {
            self.state = ShutdownState::Collecting(ExchangeStop::for_shutdown(services));
            self.attempt_count = 1;
        }
    }

    /// Get whether resource collection and the shutdown domain commit both completed.
    pub(super) fn complete(&self) -> bool {
        matches!(self.state, ShutdownState::Complete)
    }

    /// Determine whether the owner needs another close request before it can progress.
    pub(super) fn needs_retry(&self) -> bool {
        matches!(
            self.state,
            ShutdownState::RetirementFailed { .. }
                | ShutdownState::Settled { .. }
                | ShutdownState::Blocked { .. }
                | ShutdownState::Lost
        )
    }

    /// Await one retained shutdown fact without blocking foreground or provider event intake.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> ShutdownEvent {
        match &mut self.state {
            ShutdownState::Collecting(stop) => {
                ShutdownEvent::Stop(stop.next(foreground.clone()).await)
            }
            ShutdownState::Recovering(task) => ShutdownEvent::Recovered(Box::new(task.await)),
            ShutdownState::Retiring(task) => ShutdownEvent::Retired(task.await),
            ShutdownState::RetirementFailed { .. }
            | ShutdownState::Settled { .. }
            | ShutdownState::Blocked { .. }
            | ShutdownState::Lost
            | ShutdownState::Complete
            | ShutdownState::Consumed => std::future::pending().await,
        }
    }

    /// Apply shutdown evidence only at the owner update boundary and retain failed cleanup ownership.
    pub(super) fn update(
        &mut self,
        event: ShutdownEvent,
        foreground: TurnStatus,
        live: &mut crate::session::Session,
        services: &SessionServices,
    ) -> ShutdownProgress {
        match event {
            ShutdownEvent::Stop(event) => {
                let ShutdownState::Collecting(stop) = &mut self.state else {
                    unreachable!("shutdown is waiting for Stop")
                };
                let result = stop.update(event, foreground, live, services);
                while let Some(signal) = stop.take_collection_signal() {
                    self.signals.push_back(signal);
                }
                match result {
                    Ok(StopProgress::Waiting { events, input }) => ShutdownProgress {
                        events,
                        input: input.map(|input| *input),
                        failure: None,
                    },
                    Ok(StopProgress::Finished { events, .. }) => {
                        // Runtime shutdown may only know the initial generation. Rollback
                        // installs a replacement, whose observer must also be retired here.
                        let retirement = ShutdownRetirement {
                            registry: live.provider_threads(),
                            session_id: crate::session::provider::SessionId::from(
                                services.observer.session_id(),
                            ),
                            event_queue: services.observer.session_events(),
                        };
                        self.state = ShutdownState::Retiring(Self::retire(retirement));
                        ShutdownProgress {
                            events,
                            input: None,
                            failure: None,
                        }
                    }
                    Err(failure) => {
                        let ShutdownState::Collecting(stop) =
                            std::mem::replace(&mut self.state, ShutdownState::Consumed)
                        else {
                            unreachable!("shutdown still has Stop work")
                        };
                        self.state = ShutdownState::Recovering(Self::collect(
                            stop.into_retained(),
                            services.stop_resources(),
                        ));
                        ShutdownProgress {
                            events: Vec::new(),
                            input: None,
                            failure: Some(failure),
                        }
                    }
                }
            }
            ShutdownEvent::Recovered(result) => {
                let failure = match *result {
                    Ok((retained, Ok(()))) if self.attempt_count < 2 => {
                        drop(retained);
                        self.attempt_count += 1;
                        self.state =
                            ShutdownState::Collecting(ExchangeStop::for_shutdown(services));
                        None
                    }
                    Ok((retained, Ok(()))) => {
                        self.state = ShutdownState::Settled {
                            _resources: retained,
                        };
                        None
                    }
                    Ok((retained, Err(error))) => {
                        tracing::warn!(error = %error, "shutdown recovery could not collect retained work");
                        self.state = ShutdownState::Blocked {
                            _resources: retained,
                        };
                        Some(StopError::Domain(
                            crate::error::HarnessError::from(error)
                                .context("shutdown recovery could not collect retained work"),
                        ))
                    }
                    Err(error) => {
                        tracing::warn!(
                            worker = %error.id(),
                            cancelled = error.is_cancelled(),
                            "shutdown recovery worker could not be joined"
                        );
                        self.state = ShutdownState::Lost;
                        Some(StopError::Domain(shutdown_worker_failure(
                            "recovery", &error,
                        )))
                    }
                };
                ShutdownProgress {
                    events: Vec::new(),
                    input: None,
                    failure,
                }
            }
            ShutdownEvent::Retired(result) => {
                let failure = match result {
                    Ok((_, Ok(()))) => {
                        self.state = ShutdownState::Complete;
                        None
                    }
                    Ok((retirement, Err(error))) => {
                        self.state = ShutdownState::RetirementFailed {
                            _resources: retirement,
                        };
                        Some(StopError::Domain(error))
                    }
                    Err(error) => {
                        self.state = ShutdownState::Lost;
                        tracing::warn!(
                            worker = %error.id(),
                            cancelled = error.is_cancelled(),
                            "shutdown retirement worker could not be joined"
                        );
                        Some(StopError::Domain(shutdown_worker_failure(
                            "retirement",
                            &error,
                        )))
                    }
                };
                ShutdownProgress {
                    events: Vec::new(),
                    input: None,
                    failure,
                }
            }
        }
    }
    /// Preserve collection ownership even if a cleanup future panics.
    fn collect(
        mut retained: StoppedWork,
        resources: StopResources,
    ) -> tokio::task::JoinHandle<ShutdownCollection> {
        tokio::spawn(async move {
            let result = std::panic::AssertUnwindSafe(retained.collect(&resources))
                .catch_unwind()
                .await
                .unwrap_or(Err(
                    crate::session::provider::ProviderError::MutationUnconfirmed,
                ));
            (retained, result)
        })
    }

    /// Preserve the retired generation after a panic so explicit close can retry collection.
    fn retire(
        retirement: ShutdownRetirement,
    ) -> tokio::task::JoinHandle<(ShutdownRetirement, crate::error::Result<()>)> {
        tokio::spawn(async move {
            let result = std::panic::AssertUnwindSafe(retirement.collect())
                .catch_unwind()
                .await
                .unwrap_or_else(|_| {
                    Err(crate::session::provider::ProviderError::MutationUnconfirmed.into())
                });
            (retirement, result)
        })
    }
}

/// Identify a failed shutdown worker without exposing its panic payload.
fn shutdown_worker_failure(
    phase: &str,
    error: &tokio::task::JoinError,
) -> crate::error::HarnessError {
    let outcome = if error.is_cancelled() {
        "was cancelled"
    } else {
        "panicked"
    };
    crate::error::HarnessError::Rejected(format!(
        "shutdown {phase} worker {} {outcome}",
        error.id()
    ))
}

/// Preserve retained resources alongside the result of collecting their native work.
type ShutdownCollection = (
    StoppedWork,
    Result<(), crate::session::provider::ProviderError>,
);

/// Distinguish collection failure from losing observation of the retained worker.
type ShutdownCollectionObservation = Result<ShutdownCollection, tokio::task::JoinError>;

/// Carry one shutdown fact while the runtime continues draining all other owned resources.
pub(super) enum ShutdownEvent {
    /// Carry one result from stopping the session.
    Stop(StopEvent),
    /// Carry actual retained collection after its observation deadline expired.
    Recovered(Box<ShutdownCollectionObservation>),
    Retired(Result<(ShutdownRetirement, crate::error::Result<()>), tokio::task::JoinError>),
}

/// Publish committed shutdown observations while keeping failures out of success responses.
pub(super) struct ShutdownProgress {
    pub(super) events: Vec<forge_protocol::message::SessionEvent>,
    pub(super) input: Option<crate::session::input::InputUpdate>,
    pub(super) failure: Option<StopError>,
}

enum ShutdownState {
    Collecting(ExchangeStop),
    Recovering(tokio::task::JoinHandle<ShutdownCollection>),
    Retiring(tokio::task::JoinHandle<(ShutdownRetirement, crate::error::Result<()>)>),
    RetirementFailed { _resources: ShutdownRetirement },
    // Retain collected ownership while a later explicit close may retry its domain commit.
    Settled { _resources: StoppedWork },
    // Keep uncertain native ownership alive; the session lease must not be released.
    Blocked { _resources: StoppedWork },
    Lost,
    Complete,
    Consumed,
}

/// Keep the exact final generation alive until native and observation collection succeeds.
pub(super) struct ShutdownRetirement {
    registry: std::sync::Arc<crate::session::provider::threads::ProviderRuntime>,
    session_id: crate::session::provider::SessionId,
    event_queue: std::sync::Arc<crate::session::provider::threads::EventQueue>,
}

impl ShutdownRetirement {
    async fn collect(&self) -> crate::error::Result<()> {
        // A registry and provider can serve sibling sessions. Retire only this
        // session's binding; service runtime shutdown owns process-wide teardown.
        self.registry.retire_for_shutdown(&self.session_id).await?;
        self.event_queue.close_collected();
        self.event_queue.retire()?;
        Ok(())
    }
}
