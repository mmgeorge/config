//! Scope native health and recovery proofs to one shared SDK client.

use super::file_change::SpillDirectory;
use super::request::SdkRequest;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, OnceLock};

use forge_provider_api::ProviderError;
use forge_provider_api::error::{CleanupFailure, ObservationCleanup};
use forge_provider_api::lifecycle::ObservationFailure;
use github_copilot_sdk::Client;
use tokio::sync::{Mutex, watch};
use tokio::task::JoinHandle;
use tracing::{Instrument, instrument::WithSubscriber};

/// Identifies a failed shared client without granting access to a successor.
#[derive(Clone)]
pub struct FailedGeneration {
    generation: ClientGeneration,
}

impl FailedGeneration {
    /// Return the first failure shared by every session on this client.
    pub fn failure(&self) -> ObservationFailure {
        self.generation
            .failure()
            .expect("failed generation retains its first failure")
    }

    /// Compare recovery ownership without exposing either native client.
    pub fn same(&self, other: &Self) -> bool {
        self.generation.same(&other.generation)
    }

    /// Compare the exact client allocation, independently of session identifiers.
    pub(crate) fn matches(&self, generation: &ClientGeneration) -> bool {
        self.generation.same(generation)
    }
}

/// Proves the failed SDK client's retained stop task has been joined.
#[derive(Clone)]
pub struct CollectedClient {
    failed: FailedGeneration,
}

impl CollectedClient {
    /// Identify the generation whose local session tasks may now be collected.
    pub fn failed_generation(&self) -> &FailedGeneration {
        &self.failed
    }
}

/// Proves all registered session work for a stopped client has been collected.
pub struct CollectedSessions {
    failed: FailedGeneration,
}

impl CollectedSessions {
    /// Seal the sessions registry's successful collection of this stopped client.
    pub(crate) fn new(client: &CollectedClient) -> Self {
        Self {
            failed: client.failed.clone(),
        }
    }

    /// Identify the cache entry that this collection proof may retire.
    pub(crate) fn failed_generation(&self) -> &FailedGeneration {
        &self.failed
    }
}

enum Collection {
    Idle,
    Running(JoinHandle<Result<(), Arc<ProviderError>>>),
    Complete(Result<(), Arc<ProviderError>>),
}

/// Share one transport's sticky failure and retained collection ownership.
#[derive(Clone)]
pub(crate) struct ClientGeneration(Arc<GenerationState>);

struct GenerationState {
    client: Client,
    spill_directory: Option<Arc<SpillDirectory>>,
    first_failure: OnceLock<ObservationFailure>,
    stopped: AtomicBool,
    failure: watch::Sender<Option<ObservationFailure>>,
    collection: Mutex<Collection>,
}

impl ClientGeneration {
    /// Bind fresh health to exactly one SDK client allocation.
    pub(super) fn new(client: Client, spill_directory: Option<SpillDirectory>) -> Self {
        let (failure, _) = watch::channel(None);
        Self(Arc::new(GenerationState {
            client,
            spill_directory: spill_directory.map(Arc::new),
            first_failure: OnceLock::new(),
            stopped: AtomicBool::new(false),
            failure,
            collection: Mutex::new(Collection::Idle),
        }))
    }

    /// Get the spill directory owned by this exact SDK client, if configured.
    pub(super) fn spill_directory(&self) -> Option<Arc<SpillDirectory>> {
        self.0.spill_directory.clone()
    }

    /// Get whether this generation is fenced by failure or its SDK stop has completed.
    pub(crate) fn is_stopped(&self) -> bool {
        self.failure().is_some() || self.0.stopped.load(Ordering::Acquire)
    }

    /// Get positive SDK collection evidence, independently of a transport failure fence.
    pub(crate) fn is_collected(&self) -> bool {
        self.0.stopped.load(Ordering::Acquire)
    }

    /// Publish successful SDK collection without inventing observation loss.
    pub(crate) fn mark_stopped(&self) {
        self.0.stopped.store(true, Ordering::Release);
    }

    /// Share the first failure directly with every native intake.
    pub(crate) fn failures(&self) -> watch::Receiver<Option<ObservationFailure>> {
        self.0.failure.subscribe()
    }

    /// Read sticky transport health before admitting new session work.
    pub(crate) fn failure(&self) -> Option<ObservationFailure> {
        self.0.first_failure.get().cloned()
    }

    /// Reject work on a stopped generation without implicitly replaying it elsewhere.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        match self.failure() {
            Some(reason) => Err(ProviderError::Observation(reason)),
            None if self.0.stopped.load(Ordering::Acquire) => Err(native_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                forge_provider_api::error::ProviderFailureKind::SessionMissing,
            )),
            None => Ok(()),
        }
    }

    /// Fence this transport before publishing the token that permits SDK collection.
    pub(crate) fn fail(&self, reason: ObservationFailure) {
        self.fail_after_fencing(reason, || self.0.client.force_stop());
    }

    /// Reject new writes immediately, but expose recovery only after synchronous fencing completes.
    fn fail_after_fencing(&self, reason: ObservationFailure, fence: impl FnOnce()) {
        let first = self.0.first_failure.get_or_init(|| reason).clone();
        fence();
        self.0.failure.send_if_modified(|current| {
            if current.is_some() {
                return false;
            }
            *current = Some(first);
            true
        });
    }

    /// Obtain an opaque recovery token only after a failure has been published.
    pub(crate) fn failed(&self) -> Option<FailedGeneration> {
        self.0.failure.borrow().as_ref().map(|_| FailedGeneration {
            generation: self.clone(),
        })
    }

    /// Wait for an already known failure's physical fence before admitting recovery.
    pub(crate) async fn failed_after_fencing(&self) -> Option<FailedGeneration> {
        self.failure()?;
        let mut failure = self.failures();
        failure
            .wait_for(Option::is_some)
            .await
            .expect("generation owns the fence completion sender");
        self.failed()
    }

    /// Join SDK collection with bounded waiting while retaining ownership on cancellation.
    pub(crate) async fn collect(
        &self,
        failed: &FailedGeneration,
    ) -> Result<CollectedClient, ProviderError> {
        if !failed.matches(self) {
            return Err(native_failure(
                forge_provider_api::error::ProviderOperation::InputReconcile,
                forge_provider_api::error::ProviderFailureKind::Rejected,
            ));
        }
        let mut collection = self.0.collection.lock().await;
        if matches!(*collection, Collection::Idle) {
            let client = self.0.client.clone();
            *collection = Collection::Running(tokio::spawn(
                async move {
                    client
                        .stop()
                        .trace_request("sdk.stop")
                        .await
                        .map_err(|error| {
                            super::handle::log_native_failure(
                                forge_provider_api::ProviderOperation::Shutdown,
                                &error,
                            );
                            Arc::new(native_failure(
                                forge_provider_api::error::ProviderOperation::Shutdown,
                                forge_provider_api::error::ProviderFailureKind::Transport,
                            ))
                        })
                }
                .in_current_span()
                .with_current_subscriber(),
            ));
        }
        if let Collection::Running(task) = &mut *collection {
            let result = super::operation::wait(task).await.map_err(|_| {
                ProviderError::Cleanup(Arc::new(ObservationCleanup::new(
                    failed.failure(),
                    None,
                    None,
                    Some(CleanupFailure::TimedOut),
                )))
            })?;
            *collection = Collection::Complete(result.unwrap_or_else(|_| {
                Err(Arc::new(native_failure(
                    forge_provider_api::error::ProviderOperation::Shutdown,
                    forge_provider_api::error::ProviderFailureKind::Runtime,
                )))
            }));
        }
        match &*collection {
            Collection::Complete(Ok(())) => {
                self.mark_stopped();
                Ok(CollectedClient {
                    failed: failed.clone(),
                })
            }
            Collection::Complete(Err(error)) => Err(ProviderError::PreparationCleanup {
                cause: Box::new(ProviderError::Observation(failed.failure())),
                cleanup: Box::new(error.as_ref().clone()),
            }),
            Collection::Idle | Collection::Running(_) => {
                unreachable!("collection is complete after joining its retained worker")
            }
        }
    }

    /// Compare identity without allowing old callbacks to target a new transport.
    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

fn native_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderFailureKind,
) -> ProviderError {
    ProviderError::Failure(forge_provider_api::error::ProviderFailure::new(
        operation, kind,
    ))
}
