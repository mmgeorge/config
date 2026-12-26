//! Finish work whose command, input or shutdown stopped waiting for it.

use tokio::sync::OwnedSemaphorePermit;
use tokio::task::JoinHandle;

use super::*;
use crate::session::exchange::StopUpdate;

/// How long a stop can keep the session waiting after its owner already reported a timeout.
///
/// Twenty seconds is the longest any provider adapter takes to settle an interrupt (Claude's).
const COLLECTION_LIMIT: std::time::Duration = std::time::Duration::from_secs(20);

/// Hold the locks and jobs of an operation that failed or timed out until they finish.
pub(in crate::session) struct StoppedWork {
    stop_checks: bool,
    stop: Option<JoinHandle<Result<(), OperationError>>>,
    steps: Option<mpsc::Receiver<StopStep>>,
    /// The provider must confirm the interrupt within [`COLLECTION_LIMIT`].
    stopping: bool,
    selected: SelectedTurn,
    /// Other work whose result only shows whether the provider is still in a known state.
    jobs: Vec<JoinHandle<Result<(), ProviderError>>>,
    /// Results to save once the session loop applies this cleanup.
    unrecorded: Vec<Save>,
    /// Forge stopped waiting for its own cleanup.
    timed_out: bool,
}

impl<T: Send + 'static> TurnStop<T> {
    /// Stop changing the session, and let the job finish the provider work it started.
    pub(in crate::session) fn into_stopped_work(self) -> StoppedWork {
        let stopping = match self.selected.phase {
            StopPhase::NotBegun => {
                matches!(&self.timing, Some(timing) if matches!(timing.limit, Limit::Stop { .. }))
            }
            // Work after the stop is never abandoned, even if there was no turn to collect.
            StopPhase::Stopping => !self.selected.collected && !self.working(),
            StopPhase::Stopped => false,
        };
        StoppedWork {
            stop_checks: self.source.stops_checks(self.selected.purpose),
            stop: self.job.map(|job| {
                tokio::spawn(async move {
                    job.await
                        .unwrap_or_else(|error| Err(OperationError::WorkerFailed(error)))
                        .map(drop)
                })
            }),
            steps: Some(self.steps),
            stopping,
            selected: self.selected,
            jobs: Vec::new(),
            unrecorded: self.unrecorded,
            timed_out: false,
        }
    }
}

impl StoppedWork {
    /// Hold the permit of a settings change that failed before it stopped the turn.
    pub(in crate::session) fn configuration(permit: Option<OwnedSemaphorePermit>) -> Self {
        let mut selected = SelectedTurn::new(PAUSE);
        selected.permit = permit;
        Self {
            stop_checks: true,
            stop: None,
            steps: None,
            stopping: false,
            selected,
            jobs: Vec::new(),
            unrecorded: Vec::new(),
            timed_out: false,
        }
    }

    /// Wait for a job whose result no longer matters.
    pub(in crate::session) fn retain_worker<T: Send + 'static>(&mut self, worker: JoinHandle<T>) {
        self.retain_job(tokio::spawn(async move {
            let finished = worker.await.map(drop);
            finished.map_err(|_| ProviderError::MutationUnconfirmed)
        }));
    }

    pub(in crate::session) fn retain_job(&mut self, job: JoinHandle<Result<(), ProviderError>>) {
        self.jobs.push(job);
    }

    /// Wait for every job, and stop anything that the operation never reached.
    pub(in crate::session) async fn collect(
        &mut self,
        resources: StopResources,
    ) -> Result<(), ProviderError> {
        let mut errors = Vec::new();
        errors.extend(self.selected.failure.take());
        errors.extend(self.join_stop().await.err());
        for job in self.jobs.drain(..) {
            let finished = job.await.unwrap_or_else(|error| Err(worker_failure(error)));
            errors.extend(finished.err());
        }
        if !self.selected.collected {
            errors.extend(match self.remaining_work(resources) {
                Ok(work) => work.collect().await.err(),
                Err(error) => Some(error),
            });
        }
        forge_provider_api::error::combine_errors(errors)
    }

    /// Limit the wait for provider work, but always wait for a checkpoint already being written.
    async fn join_stop(&mut self) -> Result<(), ProviderError> {
        let Some(mut stop) = self.stop.take() else {
            return Ok(());
        };
        let joined = if !self.stopping {
            finish_job(&mut stop, self.steps.take(), &mut self.unrecorded).await
        } else {
            let finished = finish_job(&mut stop, self.steps.take(), &mut self.unrecorded);
            match tokio::time::timeout(COLLECTION_LIMIT, finished).await {
                Ok(joined) => joined,
                Err(_) => {
                    self.timed_out = true;
                    return Err(forge_provider_api::ProviderOperationError::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderErrorKind::Timeout,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                    .into());
                }
            }
        };
        match joined.map_err(worker_failure)? {
            // The job reached its next session change, so the work before it is finished.
            Ok(()) | Err(OperationError::Stop(StopError::Overdue | StopError::Rejected(_))) => {
                self.selected.collected |= self.selected.interrupt.is_some();
                Ok(())
            }
            Err(OperationError::Stop(StopError::UncertainProvider(error))) => Err(error),
            Err(OperationError::Stop(StopError::Domain(error)) | OperationError::Domain(error)) => {
                Err(collection_failure(error))
            }
            Err(OperationError::WorkerFailed(error)) => Err(worker_failure(error)),
            // The provider answered, so its state is known.
            Err(OperationError::Compaction { .. } | OperationError::Validation(_)) => Ok(()),
            Err(_) => Err(ProviderError::MutationUnconfirmed),
        }
    }

    /// Select the approvals and checks that the stop never reached.
    fn remaining_work(&self, resources: StopResources) -> Result<RunningWork, ProviderError> {
        let checks = if self.stop_checks {
            resources
                .checks
                .cancel_active_for_collection()
                .map_err(collection_failure)?
        } else {
            Vec::new()
        };
        Ok(RunningWork {
            resources,
            checks,
            cancel_approvals: self.selected.purpose != StopPurpose::WriteScope,
            provider_guard: self.selected.provider_guard.clone(),
            interrupt: None,
        })
    }

    /// Check whether the provider stopped but Forge's own cleanup did not finish.
    pub(in crate::session) fn host_cleanup_unconfirmed(&self) -> bool {
        self.selected.interrupt.as_ref().is_some_and(|interrupt| {
            interrupt.answered() || (self.timed_out && !interrupt.requested())
        })
    }

    /// Tell the interrupted turn that its provider work has stopped.
    pub(in crate::session) fn confirmed_event(&self) -> ExchangeEvent {
        ExchangeEvent::Stop(StopUpdate::Confirmed(self.selected.purpose.reason()))
    }

    /// Clear the stop label that the failed owner can no longer clear.
    pub(in crate::session) fn finish_collection(
        &self,
        live: &mut Session,
    ) -> Result<Vec<EditorUpdate>, StopError> {
        live.finish_turn_collection(
            self.selected.exchange_id(),
            self.selected.purpose.label(false),
        )
        .map_err(stop_error)
    }

    /// Record an exchange the owner did not finish closing, so the next request can retry it.
    pub(in crate::session) fn record_unfinished_close(
        &mut self,
        live: &mut Session,
    ) -> crate::error::Result<()> {
        self.selected.record_close_error(
            live,
            &crate::HarnessError::Rejected(
                "cancellation settlement ended before it finalized the exchange".to_owned(),
            ),
        )
    }

    /// Save the results that arrived after the caller had its answer.
    ///
    /// Each save runs once, and the first failure drops the rest.
    pub(in crate::session) fn save_results(
        &mut self,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<Vec<SessionUpdate>, StopError> {
        let mut updates = Vec::new();
        for mut save in std::mem::take(&mut self.unrecorded) {
            let result = save(live, services).map_err(stop_error)?;
            if let Some(failure) = result.failure {
                return Err(stop_error(failure));
            }
            updates.extend(result.updates);
        }
        Ok(updates)
    }

    /// Release the provider and command permits.
    pub(in crate::session) fn release_guards(&mut self) {
        self.selected.provider_guard = None;
        self.selected.permit = None;
    }
}

/// Wait for a job without applying its changes, but keep the results it wants saved.
async fn finish_job(
    job: &mut JoinHandle<Result<(), OperationError>>,
    steps: Option<mpsc::Receiver<StopStep>>,
    unrecorded: &mut Vec<Save>,
) -> Result<Result<(), OperationError>, tokio::task::JoinError> {
    if let Some(mut steps) = steps {
        while let Some(step) = steps.recv().await {
            if let StopStep::Record(record) = step {
                unrecorded.push(record.save);
            }
        }
    }
    job.await
}
