//! Finish work whose command, input or shutdown stopped waiting for it.

use tokio::sync::OwnedSemaphorePermit;
use tokio::task::JoinHandle;

use super::*;
use crate::session::compaction::Compaction;
use crate::session::rollback::RollbackError;
use crate::session::rollback_job::RollbackRun;
use crate::session::exchange::StopUpdate;

/// How long a stop can keep the session waiting after its owner already reported a timeout.
///
/// Twenty seconds is the longest any provider adapter takes to settle an interrupt (Claude's).
const COLLECTION_LIMIT: std::time::Duration = std::time::Duration::from_secs(20);

/// Hold the locks and jobs of an operation that failed or timed out until they finish.
pub(in crate::session) struct StoppedWork {
    stop_checks: bool,
    stage: StopStage,
    selected: SelectedTurn,
    /// Other work whose result only shows whether the provider is still in a known state.
    jobs: Vec<JoinHandle<Result<(), ProviderError>>>,
    /// A change whose provider or workspace result still needs to be saved.
    change: Option<Unrecorded>,
    /// Forge stopped waiting for its own cleanup.
    timed_out: bool,
}

pub(in crate::session) enum Unrecorded {
    Compaction(Compaction),
    Rollback(RollbackRun),
    RollbackFailed,
}

impl From<TurnStop> for StoppedWork {
    /// Transfer outstanding work without waiting for an unclaimed command permit.
    fn from(stop: TurnStop) -> Self {
        let stage = match stop.stage {
            job @ (StopStage::Collecting(_) | StopStage::Capturing(_)) => job,
            _ => StopStage::Inactive,
        };
        Self {
            stop_checks: stop.source.stops_checks(stop.selected.purpose),
            stage,
            selected: stop.selected,
            jobs: Vec::new(),
            change: None,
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
            stage: StopStage::Inactive,
            selected,
            jobs: Vec::new(),
            change: None,
            timed_out: false,
        }
    }

    pub(in crate::session) fn retain_change(&mut self, change: Unrecorded) {
        self.change = Some(change);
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
        match &mut self.change {
            Some(Unrecorded::Compaction(job)) => job.ready().await,
            Some(Unrecorded::Rollback(job)) => job.ready().await,
            Some(Unrecorded::RollbackFailed) | None => {}
        }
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
        match &mut self.stage {
            StopStage::Collecting(job) => {
                if tokio::time::timeout(COLLECTION_LIMIT, &mut *job).await.is_err() {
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
                Pin::new(job).take_output().expect("collection completed").map_err(worker_failure)??;
                self.selected.collected = true;
            }
            StopStage::Capturing(job) => {
                (&mut *job).await;
                Pin::new(job).take_output().expect("checkpoint completed").map_err(worker_failure)?;
            }
            _ => {}
        }
        Ok(())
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
        crate::session::stop::finish_turn_collection(live,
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
    pub(in crate::session) fn save_results(
        &mut self,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<Vec<SessionUpdate>, StopError> {
        match self.change.take() {
            None => Ok(Vec::new()),
            Some(Unrecorded::Compaction(mut job)) => {
                let (updates, _) = job.save(live).map_err(stop_error)?;
                Ok(updates)
            }
            Some(Unrecorded::Rollback(job)) => {
                let (result, updates) = job.save(live, services)
                    .map_err(|error| StopError::UncertainProvider(worker_failure(error)))?;
                if matches!(result, Err(RollbackError::RecoveryRequired)) {
                    return Err(stop_error(RollbackError::RecoveryRequired.into()));
                }
                Ok(updates)
            }
            Some(Unrecorded::RollbackFailed) => Err(stop_error(RollbackError::RecoveryRequired.into())),
        }
    }

    /// Release the provider and command permits.
    pub(in crate::session) fn release_guards(&mut self) {
        self.selected.provider_guard = None;
        self.selected.permit = None;
    }
}
