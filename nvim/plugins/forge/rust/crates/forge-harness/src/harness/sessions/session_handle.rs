//! Connect host requests to one running session.
use super::*;

/// The host side of one running session.
pub(super) struct SessionHandle {
    pub(super) services: Arc<crate::session::SessionServices>,
    pub(super) prompt_workers: Mutex<prompt::PromptWorkers>,
    pub(super) provider_startup: Mutex<Option<provider_lifecycle::ProviderStartupTask>>,
    pub(super) provider_startup_error:
        std::sync::Mutex<Option<crate::session::provider_lifecycle::ProviderLifecycleError>>,
    pub(super) fork_timing: std::sync::Mutex<Option<Vec<crate::session::provider::ProviderTimingRecord>>>,
    /// Retain the one background check of the inherited model settings against the catalog.
    pub(super) inherited_model_resolution: std::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    pub(super) receipts: Arc<RequestReceipts>,
    pub(super) input_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    pub(super) input_stopping: AtomicBool,
    /// Serialize shutdown of this handle with deletion and other stop requests.
    pub(super) stop_request: Mutex<()>,
    /// Name the automatic plan acceptance whose stop was last reported, so input admission
    /// reports a journaled acceptance it will not resubmit once rather than on every pass.
    pub(super) stopped_plan_acceptance: std::sync::Mutex<Option<String>>,
    pub(super) timeout_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    pub(super) parent_input: crate::session::provider::SteeringLane,
    pub(super) session_event_task: Mutex<Option<provider_lifecycle::SessionObservationTask>>,
    pub(super) plan_review: Arc<crate::session::planning::review_document::PlanReviewStore>,
    pub(super) session: Arc<Mutex<Session>>,
    pub(super) sender: crate::session::SessionSender,
    pub(super) session_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
}

impl SessionHandle {
    pub(super) async fn drain_provider(&self) -> Result<()> {
        let release = self.session.lock().await.drain_provider();
        release.await
    }

    /// Route document changes through the session's visual publication queue.
    pub(super) async fn publish_request_event(&self, event: SessionEvent, sink: &MessageSender) -> Result<()> {
        if event.event == "document_changed" && event.session_id == self.services.observer.session_id() {
            self.services.publications.publish(event)?;
        } else {
            sink.send_event(event).await?;
        }
        Ok(())
    }

    /// Snapshot the current provider without retaining the generation lock across I/O.
    pub(super) fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
        self.services.provider.snapshot()
    }

    /// Gate dependent provider requests on completed, successful initialization.
    pub(super) async fn provider_ready(&self) -> bool {
        self.provider_startup
            .lock()
            .await
            .as_ref()
            .is_some_and(|startup| startup.is_finished())
            && self
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .is_none()
    }

    pub(super) async fn background_terminals(
        &self,
    ) -> Result<crate::session::provider::terminal_status::BackgroundTerminalStatus> {
        let pending = || {
            crate::session::provider::terminal_status::BackgroundTerminalStatus::pending_startup(
                self.provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned")
                    .is_none(),
            )
        };
        if !self.provider_ready().await {
            return Ok(pending());
        }
        // Select the advertised generation only after retirement exclusion is acquired.
        let Ok(generation) = self.services.provider.lane.clone().try_read_owned() else {
            return Ok(pending());
        };
        if !self.provider_ready().await {
            return Ok(pending());
        }
        let request = self.services.provider.catalog.read().await.clone();
        let revision = self.services.provider.revision.load(Ordering::Acquire);
        let provider = self.provider_handle();
        let terminals = provider.clone();
        let mut query = tokio::spawn(async move {
            // A caller timeout detaches the query. The provider lease stays live until it exits.
            let _generation = generation;
            terminals.terminal_list(request).await
        });
        let result = tokio::time::timeout(Duration::from_secs(8), &mut query)
            .await
            .context("background terminal query timed out")
            .and_then(|result| result.context("background terminal query task failed"));
        if revision != self.services.provider.revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
            || !self.provider_ready().await
        {
            return Ok(pending());
        }
        Ok(
            crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                result??,
            ),
        )
    }

    /// Get the transcript attachment snapshot without waiting for the active turn.
    pub(super) fn attachment_snapshot(&self) -> Result<crate::session::LiveSessionSnapshot> {
        match self.session.try_lock() {
            Ok(live) => self.services.observer.publish_live(&live),
            Err(_) => self.services.observer.client_snapshot(),
        }
    }

    /// Start the session loop and retain its join handle.
    pub(super) fn start(mut live: Session) -> Result<Arc<Self>> {
        let observer = live.observer();
        // The inherited model settings are checked against the catalog after the open, in
        // `resolve_inherited_model_settings`, because a slow model list must not hold the open.
        let catalog_request = live.provider_session_settings()?;
        if let Some(plan) = observer.session_cache.runtime()?.active_plan() {
            observer.plan_file.reconcile_plan_artifacts(plan)?;
            if matches!(
                plan.state,
                crate::session::planning::PlanState::Generating
                    | crate::session::planning::PlanState::Revising
                    | crate::session::planning::PlanState::AwaitingInput
                    | crate::session::planning::PlanState::AwaitingReview
            ) {
                observer
                    .plan_file
                    .restore_baseline_copies(&plan.session_id, &plan.id)?;
            }
        }

        if live.is_provisional() {
            observer.input.begin_provisional();
        }
        let history = live.history_writer.clone();
        let publications = Arc::new(crate::session::SessionPublications::new(
            observer.session_id(),
        )?);
        let (sender, queue) = SessionQueue::open(
            live.tasks.commands.clone(),
            publications.clone(),
        );
        live.question_events = Some(sender.question_events());
        observer.timeline
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("session timeline lock poisoned")
            })?
            .enable_document_batching();
        let handle = Arc::new_cyclic(|weak| Self {
            services: Arc::new(crate::session::SessionServices {
                shutdown_failure: tokio::sync::watch::Sender::new(None),
                reopen_thread: Self::reopen_thread(weak.clone()),
                publications,
                submissions: live.submission_store.clone(),
                provider: Arc::new(SessionProvider {
                    current: std::sync::RwLock::new(live.provider_handle()),
                    lane: Arc::new(tokio::sync::RwLock::new(())),
                    catalog: RwLock::new(catalog_request),
                    revision: AtomicU64::new(0),
                }),
                history,
                tasks: live.tasks.clone(),
                observer,
                provider_slot: Arc::new(crate::session::provider_slot::ProviderSlot::new()),
                control: Arc::new(tokio::sync::Semaphore::new(1)),
                cancellation: live.turn_cancellation(),
                goal_max_turns: live.goal_max_turns,
            }),
            prompt_workers: Mutex::new(prompt::PromptWorkers::default()),
            provider_startup: Mutex::new(None),
            provider_startup_error: std::sync::Mutex::new(None),
            fork_timing: std::sync::Mutex::new(None),
            inherited_model_resolution: std::sync::Mutex::new(None),
            stopped_plan_acceptance: std::sync::Mutex::new(None),
            receipts: RequestReceipts::new(),
            input_task: Mutex::new(None),
            input_stopping: AtomicBool::new(false),
            stop_request: Mutex::new(()),
            timeout_task: Mutex::new(None),
            parent_input: live.parent_input.clone(),
            session_event_task: Mutex::new(None),
            plan_review: Arc::clone(&live.plan_review),
            session: Arc::new(Mutex::new(live)),
            sender,
            session_task: Mutex::new(None),
        });
        let task = Session::run(handle.session.clone(), queue, handle.services.clone());
        *handle
            .session_task
            .try_lock()
            .expect("new handle has no session task waiter") = Some(task);
        Ok(handle)
    }

    /// Check whether the failed session loop refuses new work.
    pub(super) fn has_failed(&self) -> bool {
        self.services.observer
            .activity
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .phase
            == crate::session::ActivityPhase::Unavailable
    }

    /// Close input admission and cancel model discovery before collecting retained work.
    pub(super) fn begin_shutdown(&self) {
        self.input_stopping.store(true, Ordering::Release);
        self.services.observer.input.close_admission();
        let discovery = self
            .inherited_model_resolution
            .lock()
            .expect("inherited model resolution slot poisoned")
            .take();
        if let Some(task) = discovery {
            task.abort();
        }
    }

    /// Stop the failed session loop and release its lease for reopening.
    ///
    /// Abort the failed session task to release its state lock without committing pending work.
    /// Collect the provider before its replacement can acquire the same conversation.
    ///
    /// Only a binding that could not be collected fails retirement. A lease that
    /// cannot be released is reported and left to the replacement, which takes over a lease this
    /// client holds once the old session state drops its runtime lock.
    pub(super) async fn stop_failed_session(&self, reported_startup_failure: bool) -> Result<()> {
        let session_id = self.services.observer.session_id().to_owned();
        let mut failure = None;
        if let Some(mut startup) = self.provider_startup.lock().await.take() {
            match tokio::time::timeout(FAILED_SESSION_STOP_BOUND, &mut startup.task).await {
                Ok(Ok(())) => {
                    if !reported_startup_failure && let Some(error) = startup.failure() {
                        retain_shutdown_failure(
                            &mut failure,
                            crate::error::HarnessError::from(error),
                        );
                    }
                }
                Ok(Err(error)) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("provider startup worker failed before reopening"),
                ),
                Err(error) => {
                    startup.task.abort();
                    let _ = startup.task.await;
                    retain_shutdown_failure(
                        &mut failure,
                        crate::error::HarnessError::from(error)
                            .context("provider startup did not stop before reopening"),
                    );
                }
            }
        }
        self.begin_shutdown();
        self.services.observer.input.pending.retire();
        if let Err(error) = self.plan_review.close_all() {
            retain_shutdown_failure(&mut failure, error);
        }
        if let Some(task) = self.session_task.lock().await.take() {
            task.abort();
            if let Err(error) = task.await
                && !error.is_cancelled()
            {
                retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("failed session did not stop before reopening"),
                );
            }
        }
        match tokio::time::timeout(FAILED_SESSION_STOP_BOUND, self.finish_prompt_workers()).await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => retain_shutdown_failure(&mut failure, error),
            Err(error) => retain_shutdown_failure(
                &mut failure,
                crate::error::HarnessError::from(error)
                    .context("prompt workers did not stop before reopening"),
            ),
        }
        match tokio::time::timeout(
            FAILED_SESSION_STOP_BOUND,
            self.stop_session_tasks("before reopening"),
        )
        .await
        {
            Ok(Ok(())) => {}
            Ok(Err(error)) => retain_shutdown_failure(&mut failure, error),
            Err(error) => retain_shutdown_failure(
                &mut failure,
                crate::error::HarnessError::from(error)
                    .context("session tasks did not stop before reopening"),
            ),
        }
        let session_id = crate::session::provider::SessionId::from(session_id.as_str());
        let registry = self.session.lock().await.provider_threads();
        if let Err(primary) = registry.forget(&session_id).await {
            match registry.recover_failed_close(&session_id, &primary).await {
                Ok(()) => {
                    tracing::warn!(%session_id, error = %primary, "collected failed provider binding");
                }
                Err(error) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error).context(primary),
                ),
            }
        }
        if let Err(error) = self.close_transcript() {
            retain_shutdown_failure(&mut failure, error);
        }
        self.drain_provider().await?;
        if let Err(error) = self.session.lock().await.release_lease() {
            retain_shutdown_failure(&mut failure, error);
        }
        self.services.provider_slot.close();
        self.services.control.close();
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// Close the transcript still attached to the session.
    pub(super) fn close_transcript(&self) -> Result<()> {
        self.services
            .observer
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .close_all()
    }

    /// Join the input worker and stop the session's subscriptions and observation listener.
    ///
    /// The caller has marked input as stopping and joined the session task, so the input
    /// worker ends by itself. The listeners have no work to finish and are aborted. `stage`
    /// names the caller's purpose in each failure, such as "before deletion".
    pub(super) async fn stop_session_tasks(&self, stage: &str) -> Result<()> {
        self.services.observer.input.pending.retire();
        let mut failure = None;
        {
            let mut input = self.input_task.lock().await;
            if let Some(task) = input.as_mut() {
                if let Err(error) = task
                    .await
                    .with_context(|| format!("input worker failed {stage}"))
                {
                    retain_shutdown_failure(&mut failure, error);
                }
                input.take();
            }
        }
        {
            let mut slot = self.timeout_task.lock().await;
            if let Some(task) = slot.as_mut() {
                task.abort();
                if let Err(error) = task.await
                    && !error.is_cancelled()
                {
                    retain_shutdown_failure(
                        &mut failure,
                        crate::error::HarnessError::from(error)
                            .context(format!("session subscription failed {stage}")),
                    );
                }
                slot.take();
            }
        }
        let mut observation = self.session_event_task.lock().await;
        self.services.observer.input.retire();
        if let Some(task) = observation.as_mut() {
            task.abort();
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => retain_shutdown_failure(
                    &mut failure,
                    error.context(format!("session observation failed {stage}")),
                ),
                Err(error) if error.is_cancelled() => {}
                Err(error) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context(format!("session observation failed {stage}")),
                ),
            }
            observation.take();
        }
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// Close the session queue and wait for `Session::run` to finish retained work.
    pub(super) async fn finish_session_task(&self) -> Result<()> {
        let mut task = self.session_task.lock().await;
        if let Some(pending) = task.as_mut() {
            let mut failures = self.services.shutdown_failure.subscribe();
            self.sender.close().await;
            tokio::select! {
                result = &mut *pending => {
                    task.take();
                    result.context("session loop failed during shutdown")?;
                }
                _ = failures.changed() => {
                    let failure = failures.borrow_and_update().clone();
                    return Err(crate::HarnessError::Rejected(failure.context("session shutdown lost its result")?));
                }
            }
        }
        Ok(())
    }

    /// Wait for the session to recover its provider event stream before attaching.
    pub(super) async fn recover_session_events(self: &Arc<Self>) -> Result<()> {
        let observer = &self.services.observer;
        let selected = observer.session_events();
        if !selected.is_closed() && !observer.session_cache.configuration_is_uncertain() {
            return Ok(());
        }
        self.sender.recover_observation(selected).await?;
        Ok(())
    }

    /// Request provider event recovery while the session continues accepting queued input.
    ///
    /// The session waits for recovery before sending the queued input. If recovery fails,
    /// the session retains the input and reports the cause.
    pub(super) async fn recover_session_events_for_queued_input(
        self: &Arc<Self>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        let observer = &self.services.observer;
        let selected = observer.session_events();
        if !selected.is_closed() && !observer.session_cache.configuration_is_uncertain() {
            return Ok(());
        }
        let recovery = self.sender.request_observation_recovery(selected).await?;
        let handle = self.clone();
        let message_sink = message_sink.clone();
        tokio::spawn(async move {
            let attached = match recovery.await {
                Ok(()) => handle.attach_session_events(&message_sink).await,
                Err(error) => Err(error.into()),
            };
            let _ = attached;
        });
        Ok(())
    }

    /// Watch queued inputs and approval deadlines for the session's root thread.
    pub(super) async fn attach_timeout(self: &Arc<Self>) -> Result<()> {
        let mut task = self.timeout_task.lock().await;
        if task.is_some() {
            return Ok(());
        }
        let mut schedule = self.services.observer.input_schedule.subscribe();
        let observer = &self.services.observer;
        let thread = crate::session::provider::ThreadIdentity::root(observer.session_id());
        let mut feedback = observer.approvals.subscribe_timeout_feedback(&thread)?;
        let mut cancellation = self.services.cancellation.subscribe();
        let handle = Arc::downgrade(self);
        *task = Some(tokio::spawn(async move {
            let mut attempted = None;
            loop {
                let current = schedule.borrow_and_update().clone();
                let pending_feedback = *feedback.borrow_and_update();
                let cancelled = *cancellation.borrow_and_update();
                let identity = (current.revision, pending_feedback);
                let ready = async {
                    if cancelled || attempted == Some(identity) {
                        return std::future::pending::<()>().await;
                    }
                    if current.approval_allowed && pending_feedback {
                        return;
                    }
                    if let Some(mut deadline) = current.deadline.clone() {
                        tokio::time::sleep_until(deadline.instant(0)).await;
                    } else {
                        std::future::pending::<()>().await;
                    }
                };
                tokio::select! {
                    biased;
                    changed = schedule.changed() => { if changed.is_err() { return; } continue; }
                    changed = feedback.changed() => { if changed.is_err() { return; } attempted = None; continue; }
                    changed = cancellation.changed() => {
                        // `TurnCancellation::arm` installs a fresh signal for every invocation and
                        // closes the one this watcher observed, so a closed signal means a new
                        // turn began, not that the session ended. Follow the current invocation.
                        if changed.is_err() {
                            let Some(handle) = handle.upgrade() else {
                                return;
                            };
                            cancellation = handle.services.cancellation.subscribe();
                        }
                        attempted = None;
                        continue;
                    }
                    () = ready => {}
                }
                let Some(handle) = handle.upgrade() else {
                    return;
                };
                attempted = Some(identity);
                if handle
                    .sender
                    .approval_timeout(current.revision)
                    .await
                    .is_err()
                {
                    return;
                }
            }
        }));
        Ok(())
    }
}

impl Drop for SessionHandle {
    fn drop(&mut self) {
        if let Some(task) = self.provider_startup.get_mut().take() {
            task.task.abort();
        }
        self.input_stopping.store(true, Ordering::Release);
        self.services.observer.input.retire();
        if let Some(task) = self
            .inherited_model_resolution
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        {
            task.abort();
        }
        self.services.observer.input.pending.retire();
        if let Some(task) = self.timeout_task.get_mut().take() {
            task.abort();
        }
        if let Some(task) = self.session_event_task.get_mut().take() {
            task.abort();
        }
    }
}
