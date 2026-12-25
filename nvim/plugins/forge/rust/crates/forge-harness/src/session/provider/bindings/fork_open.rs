use super::*;
use forge_provider_api::capability::CapabilityId;
use forge_provider_api::{ForkOpenRequest, ForkOutcome, OperationId, ProviderForkResult};
use tokio::sync::watch;

/// Keep one disposition and original native cancellation authority for a fork attempt.
#[derive(Clone)]
enum ForkRoute {
    History,
    Live(Arc<LiveFork>),
}

struct LiveFork {
    target: ThreadIdentity,
    control: OperationControl,
    outcome: watch::Receiver<Option<Result<ProviderForkResult, ProviderError>>>,
}

#[derive(Default)]
pub(super) struct ForkRoutes {
    attempts: std::sync::Mutex<HashMap<OperationId, ForkRoute>>,
}

impl ForkRoutes {
    pub(super) fn cancel(&self, target: Option<&ThreadIdentity>) {
        let attempts = self
            .attempts
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for route in attempts.values() {
            if let ForkRoute::Live(live) = route
                && target.is_none_or(|target| target == &live.target)
                && live.outcome.borrow().is_none()
            {
                live.control.cancel();
            }
        }
    }
}

impl Provider {
    /// Copy the requested native history and adopt the child binding when supported.
    pub(crate) async fn thread_fork_open(
        self: &Arc<Self>,
        request: super::super::ProviderForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        let id = fork_operation_id(&request)?;
        let source = request.source.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        // Only a shared interactive provider can keep the new thread open for the fork.
        let retained = self
            .fork_routes
            .attempts
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains_key(&id);
        let supports_adoption = !retained
            && self.binding_collection.lease().supports_fork_handoff()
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
            } else if supports_adoption {
                let (complete, outcome) = watch::channel(None);
                let live = Arc::new(LiveFork {
                    target: request.target.clone(),
                    control: OperationControl::new(ProviderOperation::ThreadFork, id.clone())?,
                    outcome,
                });
                let bridge = self.clone();
                let worker = live.clone();
                let original = request.clone();
                // The native worker retains the exact context, payload and sole reader even if
                // every current response waiter disconnects. A later caller can await the same result.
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
                        ProviderOperationError::new(
                            ProviderOperation::ThreadFork,
                            ProviderErrorKind::Unknown,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::ReadingResult,
                            forge_provider_api::FailureDisposition::Uncertain,
                        ),
                    )
                })?;
                result.as_ref().expect("fork outcome was published").clone()
            }
        }
    }

    /// Run the retained fork and install its native stream on the target thread.
    async fn adopt_native_fork(
        &self,
        request: super::super::ProviderForkRequest,
        operation: &OperationControl,
    ) -> Result<ProviderForkResult, ProviderError> {
        // Create the target thread and select its settings before opening the fork.
        let _admission = self.provider_shared().await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        let identity = request.target.clone();
        let _thread_lock = self.lock_thread_shared(&identity).await;
        let context = operation.context();
        context.check_admission(ProviderOperation::ThreadFork)?;
        let source = self
            .fork_source(&request.source, request.checkpoint_id)
            .await?;
        let thread = self.thread(identity.clone()).await;
        let _resources = self.resource_admission.read().await;
        let _send = thread.send_lock.lock().await;
        if thread.open_binding.get().is_some()
            || thread.closing.load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        let mut target = request.source;
        target.provider_session_id = None;
        target.harness_session_id = identity.session_id().as_str().to_owned();
        let (opening, resources) = self.prepare_binding_open(&identity, &thread, &target, &target.access).await?;
        let outcome = super::super::operation::run(
            &self.operations,
            ProviderOperation::ThreadFork,
            &context,
            forge_provider_api::EventScope::Binding {
                thread_id: identity.thread_id(),
            },
            None,
            self.binding_collection
                .fork_source(&source)?
                .thread_fork_open(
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
        let opened = thread
            .open_operation
            .adopt_fork(
                &self.operations,
                &context,
                *opened,
                &self.binding_collection,
                &history.provider_session_id,
            )
            .await?;
        let binding = NativeBinding::install(self, &identity, &thread, opened, Some(resources));
        let healthy = !binding.is_retiring();
        thread.open_binding.set(binding).map_err(|_| {
            failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::WrongInvocation,
            )
        })?;
        if !healthy {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::WrongInvocation,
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

    /// Cancel the fork's native operation when its target session closes.
    pub(crate) async fn thread_fork_with_cancellation(
        &self,
        request: super::super::ProviderForkRequest,
        cancellation: Option<&tokio_util::sync::CancellationToken>,
    ) -> Result<ProviderForkResult, ProviderError> {
        let _source_thread = request.source.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let _admission = self.provider_shared().await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        let id = fork_operation_id(&request)?;
        self.history_operations
            .fork(
                &self.binding_collection,
                &self.operations,
                id,
                self.prepare_fork_request(request),
                cancellation,
            )
            .await
    }

    /// Check the open conversation without asking the adapter to inspect it again.
    pub(crate) async fn supports_live_fork(&self, identity: &ThreadIdentity) -> bool {
        use forge_provider_api::capability::CapabilityId;

        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return false;
        };
        thread.open_binding.get().is_some()
            && thread
                .event_progress.state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .capabilities()
                .is_some_and(|manifest| manifest.supports(CapabilityId::LiveFork))
    }

    /// Capture the exact source generation and target resources before native fork admission.
    async fn prepare_fork_request(
        &self,
        request: super::super::ProviderForkRequest,
    ) -> Result<forge_provider_api::SessionForkRequest, ProviderError> {
        let identity = request.target;
        let scope = super::super::ResourceCatalogScope {
            workspace: &request.source.workspace,
            session_id: identity.session_id().as_str(),
        };
        let descriptor = self.descriptor();
        let resources = match descriptor.capability.integration.native_resources {
            true => crate::settings::SessionResources::load(
                self.providers,
                &self.root,
                scope,
                descriptor,
            )
            .map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::Rejected,
                    error,
                )
            })?
            .selection(),
            false => Default::default(),
        };
        let model = request.source.model_selection();
        // The forked target opens with its own binding and delivery record.
        let system_instructions = request
            .source
            .open_instructions(descriptor.capability.integration.context_channel);
        let source = self
            .fork_source(&request.source, request.checkpoint_id)
            .await?;
        let target = forge_provider_api::ForkTarget {
            thread_id: identity.thread_id(),
            workspace: request.source.workspace,
            configuration: forge_provider_api::SessionConfiguration {
                model,
                access: request.source.access,
                approval: request.source.approval_mode,
                resources,
            },
            system_instructions,
        };
        Ok(forge_provider_api::SessionForkRequest { source, target })
    }

    /// Resolve the fork source while the caller holds provider admission.
    async fn fork_source(
        &self,
        request: &ProviderRequest,
        checkpoint_id: Option<String>,
    ) -> Result<forge_provider_api::ForkSource, ProviderError> {
        use forge_provider_api::{CheckpointId, ForkSource};

        let Some(checkpoint_id) = checkpoint_id else {
            let identity = request.thread().map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::Rejected,
                    error,
                )
            })?;
            let (binding, _permit) = self
                .reserve_binding_read(ProviderOperation::ThreadFork, &identity, None)
                .await?;
            if self.binding_collection.ambiguous(&binding) {
                return Err(ProviderError::Execution(
                    forge_provider_api::ExecutionError::ownership_conflict(),
                ));
            }
            return Ok(ForkSource::Binding(binding));
        };
        let checkpoint = CheckpointId::new(checkpoint_id).map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let provider_session_id = request.provider_session_id.clone().ok_or_else(|| {
            failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::SessionMissing,
            )
        })?;
        Ok(ForkSource::Checkpoint {
            provider_session_id,
            checkpoint,
        })
    }
}

/// Identify a fork attempt consistently across the native and history-only paths.
fn fork_operation_id(
    request: &super::super::ProviderForkRequest,
) -> Result<forge_provider_api::OperationId, ProviderError> {
    Ok(forge_provider_api::OperationId::new(format!(
        "fork/{}/{}",
        request.target.thread_id(),
        request.attempt_id
    ))?)
}
