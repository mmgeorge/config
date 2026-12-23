use super::*;
use tokio::task::JoinSet;

use crate::session::input::{InputDelivery, InputRoute, InputUpdate};

impl SessionControl {
    /// Release admitted drafts only after the complete native session row commits.
    pub(super) fn commit_provisional_input(
        &self,
        provider: &crate::session::provider::Provider,
    ) -> Result<()> {
        let started = Instant::now();
        let owner = crate::session::provider::ThreadOwner::root(self.observer.session_id());
        let result = self
            .input
            .commit_provisional(|| provider.check_startup_resources(&owner));
        tracing::info!(
            event_name = "startup.input",
            session_id = self.observer.session_id(),
            phase = "commit_provisional",
            duration_ms = started.elapsed().as_secs_f64() * 1000.0,
            success = result.is_ok()
        );
        result
    }

    /// Classify a submit that has no applied delivery claim using the owner's published state.
    pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
        let activity = self
            .observer
            .activity
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
            .clone();
        if activity.foreground_id.is_some() && self.observer.native_steer_supported()? {
            Ok(Some(InputRoute::Steering))
        } else if activity.phase != crate::session::ActivityPhase::Idle
            || self
                .observer
                .admission
                .snapshot()
                .is_ok_and(|state| state.has_elicitation)
        {
            Ok(Some(InputRoute::Turn))
        } else {
            Ok(None)
        }
    }

    /// Keep automatic work behind both the required gate and committed answers awaiting delivery.
    pub(super) fn questions_block_work(&self) -> Result<bool> {
        crate::session::input::questions_block_task_work(&self.input.snapshot()?, &self.questions)
            .map_err(Into::into)
    }
    /// Submit caller input mutations to the owner and read committed transport projections.
    pub(super) async fn input_request(
        &self,
        request: Request,
        method: RuntimeMethod,
        sink: &MessageSender,
    ) -> Result<()> {
        ensure!(
            !self.input_stopping.load(Ordering::Acquire),
            "Harness session is closing"
        );
        let response = match method {
            RuntimeMethod::SessionTurnSteer => {
                let fields: crate::session::command::SteeringFields = request.decode_params()?;
                crate::protocol::validate_root_control(fields.target.as_ref())?;
                let command = crate::session::command::CommandRequest::from_steering(fields)?;
                match self.execute_command(command, sink).await {
                    Ok(result) => Response::success(request.id, result)?,
                    Err(error) => {
                        sink.send_response(Response::failure(
                            request.id,
                            error.code(),
                            error.to_string(),
                        ))
                        .await?;
                        return Ok(());
                    }
                }
            }
            RuntimeMethod::SessionInputApply => {
                use crate::session::command::{Command, InputCommand, InputSubmissionTarget};
                let started = Instant::now();
                let crate::protocol::input::ApplyInput { operation, target } =
                    request.decode_params()?;
                let command = match target {
                    Some(target) => crate::session::command::CommandRequest::from_targeted_input(
                        operation, target,
                    )?,
                    None => crate::session::command::CommandRequest::from_input(operation)?,
                };
                let submitting =
                    matches!(&command.command, Command::Input(InputCommand::Submit(_)));
                let queue = &self.input;
                if queue.is_provisional() {
                    ensure!(
                        !matches!(&command.command, Command::Input(InputCommand::Submit(input))
                            if !matches!(&input.target, InputSubmissionTarget::Conversation)),
                        "targeted input requires an established session"
                    );
                    let (prepared, warnings) = crate::session::prepare_provisional_input(
                        &command,
                        queue.workspace(),
                        self.observer.session_id(),
                    )
                    .await?;
                    let operation = prepared.input_operation(&queue.snapshot()?);
                    if let Some(update) = queue.apply_provisional(operation)? {
                        if submitting {
                            tracing::info!(
                                event_name = "startup.input",
                                session_id = self.observer.session_id(),
                                request_id = request.id,
                                phase = "accept_provisional",
                                duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                                success = update.error.is_none()
                            );
                        }
                        if update.error.is_none()
                            || update.error_code
                                == Some(crate::session::input::InputRejection::MissingContent)
                        {
                            for event in warnings {
                                self.publications.publish(event, Some(sink))?;
                            }
                        }
                        self.publications.publish(
                            SessionEvent::new(
                                self.observer.session_id().into(),
                                forge_protocol::contract::SessionEventName::InputChanged,
                                &update,
                            )?,
                            Some(sink),
                        )?;
                        sink.send_response(Response::success(request.id, update)?)
                            .await?;
                        return Ok(());
                    }
                }
                let id = command.id.clone();
                let outcome = self.execute_command(command, sink).await;
                match outcome {
                    Ok(_) => {}
                    Err(crate::session::command::ExecuteCommandError::Failed(
                        crate::session::command::CommandFailure::Input(_),
                    )) if self.input.operation(id.as_str())?.is_some() => {}
                    Err(error) => {
                        sink.send_response(Response::failure(
                            request.id,
                            error.code(),
                            error.to_string(),
                        ))
                        .await?;
                        return Ok(());
                    }
                }
                let update = self
                    .input_operation_receipt(id.as_str())?
                    .context("committed input command has no domain receipt")?;
                if submitting {
                    tracing::info!(
                        event_name = "startup.input",
                        session_id = self.observer.session_id(),
                        request_id = request.id,
                        operation_id = id.as_str(),
                        phase = "accept_committed",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                        success = update.error.is_none()
                    );
                }
                Response::success(request.id, update)?
            }
            RuntimeMethod::SessionInputOperationGet => {
                #[derive(Deserialize)]
                struct OperationQuery<'a> {
                    id: &'a str,
                }
                let query = OperationQuery::deserialize(&request.params)
                    .context("input operation identity is required")?;
                Response::success(request.id, self.input_operation_receipt(query.id)?)?
            }
            RuntimeMethod::SessionInputGet => {
                Response::success(request.id, self.input.snapshot()?)?
            }
            _ => unreachable!("input routing accepts only input commands and queries"),
        };
        sink.send_response(response).await?;
        Ok(())
    }

    fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
        let queue = &self.input;
        if let Some(update) = queue.operation(id)? {
            return Ok(Some(update));
        }
        if self.questions.has_clarification_operation(id)? {
            return Ok(Some(InputUpdate::question_committed(
                id.into(),
                queue.snapshot()?,
            )));
        }
        Ok(None)
    }

    pub(super) async fn attach_input(self: &Arc<Self>, sink: &MessageSender) -> Result<()> {
        let mut task = self.input_task.lock().await;
        if task.is_some() || self.input_stopping.load(Ordering::Acquire) {
            return Ok(());
        }
        let owner = Arc::downgrade(self);
        let input = self.input.clone();
        let admission_changed = self.observer.admission.changed.clone();
        let sink = sink.clone();
        *task = Some(tokio::spawn(async move {
            let mut jobs = JoinSet::new();
            loop {
                let notified = input.changed.notified();
                let state_changed = admission_changed.notified();
                let Some(controller) = owner.upgrade() else {
                    break;
                };
                if controller.input_stopping.load(Ordering::Acquire)
                    || controller.execution.is_closed()
                {
                    while jobs.join_next().await.is_some() {}
                    break;
                }
                let inbox = controller.observer.session_events();
                let progress = controller.admit_input(&sink, &mut jobs).await;
                let wait_execution = match progress {
                    Ok(InputProgress::Started) => continue,
                    Ok(InputProgress::WaitExecution) => true,
                    Ok(InputProgress::Waiting) => false,
                    // Shutdown can close the exchange owner between the stopping check
                    // above and this admission attempt. No input remains deliverable once
                    // shutdown began, so that failure ends the loop without an error.
                    Err(_)
                        if controller.input_stopping.load(Ordering::Acquire)
                            || controller.execution.is_closed() =>
                    {
                        while jobs.join_next().await.is_some() {}
                        break;
                    }
                    // The session listener reports this generation's terminal failure.
                    // Queue wakeups can observe it repeatedly while recovery runs.
                    Err(error) if inbox.is_terminal_failure(&error) => false,
                    Err(error) => {
                        let reason = crate::history::error_message(&error);
                        let _ = sink
                            .send_event(
                                ProviderNotice::error(
                                    format!("Input delivery failed: {reason}"),
                                    None,
                                )
                                .event(
                                    controller
                                        .provider
                                        .catalog
                                        .read()
                                        .await
                                        .harness_session_id
                                        .clone(),
                                ),
                            )
                            .await;
                        false
                    }
                };
                let admission = controller.execution.clone();
                drop(controller);
                tokio::select! {
                    _ = notified => {},
                    _ = state_changed => {},
                    result = jobs.join_next_with_id(), if !jobs.is_empty() => {
                        match result {
                            Some(Ok(_)) => {}
                            Some(Err(_)) => {
                                let Some(controller) = owner.upgrade() else { break };
                                let _ = sink.send_event(ProviderNotice::error("Queued local work ended before its outcome could be observed".into(),Some("local_work_observation_lost")).event(controller.provider.catalog.read().await.harness_session_id.clone())).await;
                            }
                            None => {}
                        }
                    }
                    permit = admission.acquire_owned(), if wait_execution => { drop(permit); }
                }
            }
        }));
        self.input.changed.notify_one();
        Ok(())
    }

    async fn admit_input(
        self: &Arc<Self>,
        sink: &MessageSender,
        jobs: &mut JoinSet<()>,
    ) -> Result<InputProgress> {
        if self.input.is_provisional() {
            return Ok(InputProgress::Waiting);
        }
        if !self.observer.pending.is_empty() {
            // Supply the current transport to the owner of already committed input.
            self.executor.input_ready(sink.clone()).await?;
        }
        if matches!(
            self.recover_recorded_plan_acceptance(sink).await?,
            AutomaticAcceptanceRecovery::Applied
        ) {
            return Ok(InputProgress::Started);
        }
        let Ok(control) = self.control.clone().try_acquire_owned() else {
            return Ok(InputProgress::Waiting);
        };
        let snapshot = self.observer.input_readiness()?;
        let engine = self
            .broker
            .lock()
            .await
            .execution_registry()
            .existing_owner(&crate::session::provider::ThreadOwner::root(
                &snapshot.session.id,
            ))?;
        let native_active = engine
            .map(|engine| engine.active_invocation_scope())
            .transpose()?
            .flatten()
            .is_some();
        let steering_available = self.execution.available_permits() == 0
            && (self.parent_input.is_active() || snapshot.native_steer && native_active);
        let policy = if steering_available || snapshot.checks_running {
            crate::session::input::InputQueuePolicy::AllowSteering
        } else {
            crate::session::input::InputQueuePolicy::Ordered
        };
        if matches!(
            crate::session::input::select_pending_input(
                self.input.snapshot()?,
                &self.questions,
                policy,
            )?,
            crate::session::input::PendingInput::Empty
        ) {
            drop(control);
            if matches!(
                self.executor.input_ready(sink.clone()).await?,
                crate::session::input::InputReadiness::Started
            ) {
                return Ok(InputProgress::Started);
            }
            return self.complete_input_checks(sink, jobs).await;
        }
        drop(control);
        let readiness = self.executor.input_ready(sink.clone()).await?;
        Ok(match readiness {
            crate::session::input::InputReadiness::Started => InputProgress::Started,
            crate::session::input::InputReadiness::WaitExecution => InputProgress::WaitExecution,
            crate::session::input::InputReadiness::Waiting => InputProgress::Waiting,
        })
    }

    /// Resume a reviewer's recorded decision. New automatic approvals are applied at exchange close.
    async fn recover_recorded_plan_acceptance(
        &self,
        sink: &MessageSender,
    ) -> Result<AutomaticAcceptanceRecovery> {
        if self.questions_block_work()? {
            return Ok(AutomaticAcceptanceRecovery::Unchanged);
        }
        let Some(task) = self.task_controller.current()? else {
            return Ok(AutomaticAcceptanceRecovery::Unchanged);
        };
        if !matches!(
            task.status(),
            crate::session::tasks::TaskStatus::Running | crate::session::tasks::TaskStatus::Waiting
        ) {
            return Ok(AutomaticAcceptanceRecovery::Unchanged);
        }
        let snapshot = self.input.snapshot()?;
        // Recover complete submissions without replaying provider work.
        if !snapshot.messages.iter().any(|message| {
            !snapshot.suspended
                && message.is_direct_prompt()
                && message.delivery() == InputDelivery::Queued
                && message.reservation().is_none()
        }) && crate::session::tasks::command::SessionCommand::recorded_acceptance(&task)
            .is_some()
        {
            task.permit()
                .validate(self.task_controller.current()?.as_ref())?;
            let current = self
                .task_controller
                .current()?
                .context("planning task is missing")?;
            let Some(command) =
                crate::session::tasks::command::SessionCommand::recorded_acceptance_command(
                    &current,
                )
            else {
                return Ok(AutomaticAcceptanceRecovery::Unchanged);
            };
            // The command journal answers a repeated operation identity with its recorded
            // reply and changes nothing, so resubmitting a journaled acceptance cannot make
            // progress. A finished one is reported once and left for the user; an unfinished
            // one already belongs to the exchange owner.
            let id = crate::session::command::CommandId::new(command.operation_id.clone())?;
            if let Some(record) = self.executor.command_status(id).await? {
                if record.completion().is_some()
                    && let Some(current) = self.task_controller.current()?
                    && crate::session::tasks::command::SessionCommand::recorded_acceptance_command(
                        &current,
                    )
                    .is_some_and(|eligible| eligible.operation_id == command.operation_id)
                {
                    self.report_stopped_plan_acceptance(&command.operation_id, sink)
                        .await;
                }
                return Ok(AutomaticAcceptanceRecovery::Unchanged);
            }
            super::task_state::apply_command(self, &command, None, sink).await?;
            return Ok(AutomaticAcceptanceRecovery::Applied);
        }
        Ok(AutomaticAcceptanceRecovery::Unchanged)
    }

    /// Tell the editor, once per operation, that an eligible automatic acceptance was not
    /// submitted because the command journal already finished it.
    async fn report_stopped_plan_acceptance(&self, operation_id: &str, sink: &MessageSender) {
        {
            let mut reported = self
                .stopped_plan_acceptance
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if reported.as_deref() == Some(operation_id) {
                return;
            }
            *reported = Some(operation_id.to_owned());
        }
        let _ = sink
            .send_event(ProviderNotice::error("Automatic plan acceptance stopped: this revision's acceptance already finished, so it was not submitted again. Accept the plan from the review, or run /plan accept off and /plan accept on to accept it as a new decision.".into(),Some("automatic_acceptance_stopped")).event(self.observer.session_id().to_owned()))
            .await;
    }

    /// Request deferred checks without acquiring execution or lifecycle authority.
    async fn complete_input_checks(
        self: &Arc<Self>,
        sink: &MessageSender,
        jobs: &mut JoinSet<()>,
    ) -> Result<InputProgress> {
        // The retained request owns queue completion until its reply is observed.
        // Input notifications must not enqueue the same obligation repeatedly.
        if !jobs.is_empty()
            || !self.observer.completion_queue.deferred()?
            || self.checks.active()?.is_some()
        {
            return Ok(InputProgress::Waiting);
        }
        let sender = self.observer.check_owner_sender()?;
        let controller = self.clone();
        let sink = sink.clone();
        jobs.spawn(async move {
            match sender.complete().await {
                Ok(outcome) => {
                    for event in outcome.events {
                        if sink.send_event(event).await.is_err() {
                            break;
                        }
                    }
                }
                Err(error) => {
                    let _ = sink
                        .send_event(
                            ProviderNotice::error(
                                format!("Queue completion checks failed: {error}"),
                                None,
                            )
                            .event(controller.observer.session_id().to_owned()),
                        )
                        .await;
                }
            }
            controller.input.changed.notify_one();
        });
        Ok(InputProgress::Started)
    }
}

enum AutomaticAcceptanceRecovery {
    Applied,
    Unchanged,
}

enum InputProgress {
    Started,
    WaitExecution,
    Waiting,
}
