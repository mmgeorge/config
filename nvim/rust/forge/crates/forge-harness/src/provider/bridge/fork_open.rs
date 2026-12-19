use super::*;
use forge_provider_api::capability::CapabilityId;
use forge_provider_api::{
    CheckpointId, ForkOpenRequest, ForkOutcome, ForkSource, OperationId, ProviderForkResult,
};
use tokio::sync::watch;

/// Keep one disposition and original native cancellation authority for a fork attempt.
#[derive(Clone)]
enum ForkRoute {
    History,
    Live(Arc<LiveFork>),
}

struct LiveFork {
    owner: ThreadOwner,
    control: OperationControl,
    outcome: watch::Receiver<Option<Result<ProviderForkResult, ProviderError>>>,
}

#[derive(Default)]
pub(super) struct ForkRoutes {
    attempts: std::sync::Mutex<HashMap<OperationId, ForkRoute>>,
}

impl ForkRoutes {
    pub(super) fn cancel(&self, owner: Option<&ThreadOwner>) {
        let attempts = self
            .attempts
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for route in attempts.values() {
            if let ForkRoute::Live(live) = route
                && owner.is_none_or(|owner| owner == &live.owner)
                && live.outcome.borrow().is_none()
            {
                live.control.cancel();
            }
        }
    }
}

impl ProviderBridge {
    /// Copy a pinned checkpoint. Adopt the returned binding only when the adapter supports it.
    pub(crate) async fn thread_fork_open(
        self: &Arc<Self>,
        request: super::super::ProviderForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        let id = fork_operation_id(&request)?;
        let source = request.source.owner().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::Rejected,
                error,
            )
        })?;
        // Only a shared interactive bridge can install the target for its future controller.
        let retained = self
            .fork_routes
            .attempts
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains_key(&id);
        let supports_adoption = !retained
            && self
                .instance
                .as_ref()
                .is_some_and(|instance| instance.shared())
            && self
                .capability_report(&source)
                .await
                .is_ok_and(|report| report.supports(CapabilityId::LiveForkAdoption));
        let route = {
            let mut attempts = self
                .fork_routes
                .attempts
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            self.ensure_admission(ProviderOperation::ThreadFork)?;
            if let Some(route) = attempts.get(&id) {
                route.clone()
            } else if supports_adoption && request.checkpoint_id.is_some() {
                let (complete, outcome) = watch::channel(None);
                let live = Arc::new(LiveFork {
                    owner: request.target.clone(),
                    control: OperationControl::new(ProviderOperation::ThreadFork, id.clone())?,
                    outcome,
                });
                let bridge = self.clone();
                let worker = live.clone();
                let original = request.clone();
                // The native worker retains the exact context, payload and sole reader even if
                // every current response waiter disconnects. A later observer joins its outcome.
                tokio::spawn(async move {
                    let result = bridge.adopt_native_fork(original, &worker.control).await;
                    complete.send_replace(Some(result));
                });
                let route = ForkRoute::Live(live);
                attempts.insert(id, route.clone());
                route
            } else {
                attempts.insert(id, ForkRoute::History);
                ForkRoute::History
            }
        };
        match route {
            ForkRoute::History => self.thread_fork_with_cancellation(request, None).await,
            ForkRoute::Live(live) => {
                let mut outcome = live.outcome.clone();
                let result = outcome.wait_for(Option::is_some).await.map_err(|_| {
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadFork,
                            ProviderFailureKind::Unknown,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Observation,
                            forge_provider_api::FailureDisposition::Uncertain,
                        ),
                    )
                })?;
                result.as_ref().expect("fork outcome was published").clone()
            }
        }
    }

    /// Run the retained operation once and transfer the sole native stream to its host owner.
    async fn adopt_native_fork(
        &self,
        request: super::super::ProviderForkRequest,
        operation: &OperationControl,
    ) -> Result<ProviderForkResult, ProviderError> {
        let native = self.binding_collection.adapter();

        // Build an independent owner and configure everything the new binding will expose.
        let _admission = self.provider_shared().await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        let owner = request.target.clone();
        let _owner = self.owner_shared(&owner).await;
        let context = operation.context();
        context.check_admission(ProviderOperation::ThreadFork)?;
        let host = self.session(owner.clone()).await;
        let _resources = self.resource_admission.read().await;
        let _preparation = host.preparation.lock().await;
        if host.initialized.get().is_some()
            || host.closing.load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let mut target = request.source;
        let checkpoint = CheckpointId::new(
            request
                .checkpoint_id
                .expect("live fork requires a pinned turn"),
        )
        .map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::Rejected,
                error,
            )
        })?;
        let provider_session_id = target.provider_session_id.take().ok_or_else(|| {
            failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::SessionMissing,
            )
        })?;
        let source = ForkSource::Checkpoint {
            provider_session_id,
            checkpoint,
        };
        let inherited_scope = std::mem::replace(
            &mut target.harness_session_id,
            owner.session_id().as_str().to_owned(),
        );
        let (opening, resources) = self
            .prepare_binding_open(&owner, &host, &target, Some(&inherited_scope))
            .await?;
        let outcome = super::super::operation::observe_owned(
            &self.core_events,
            ProviderOperation::ThreadFork,
            &context,
            super::super::operation::OperationTarget {
                scope: forge_provider_api::EventScope::Binding {
                    thread_id: owner.thread_id(),
                },
                binding: None,
            },
            native.thread_fork_open(
                context.clone(),
                ForkOpenRequest {
                    source,
                    target: opening,
                },
            ),
        )
        .await?;
        let (mut history, opened) = match outcome {
            ForkOutcome::Live { history, opened } => (history, opened),
            ForkOutcome::History(history) => return Ok(history),
        };

        // Transfer the reader exactly once. Subsequent thread_open observes this binding.
        let adoption_started = std::time::Instant::now();
        let opened = host
            .open_operation
            .adopt_fork(
                native.as_ref(),
                &self.core_events,
                &context,
                *opened,
                &self.binding_collection,
                &history.provider_session_id,
            )
            .await?;
        let binding = self.install_session(&owner, &host, opened, Some(resources));
        let healthy = !binding.retiring.load(std::sync::atomic::Ordering::Acquire);
        host.initialized.set(binding).map_err(|_| {
            failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::WrongInvocation,
            )
        })?;
        if !healthy {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        history
            .timing
            .push(forge_provider_api::ProviderTimingRecord {
                phase: "provider.adopt_live_binding".into(),
                duration_ms: adoption_started.elapsed().as_secs_f64() * 1000.0,
            });
        Ok(history)
    }
}
