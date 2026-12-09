use super::*;
use crate::input::{InputDelivery, InputOperation, InputRoute, InputUpdate};

impl SessionController {
    /// Classify a submit that has no applied delivery claim using the owner's published state.
    pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
        let activity = self
            .observer
            .activity
            .read()
            .map_err(|_| anyhow::anyhow!("session activity lock poisoned"))?
            .clone();
        if activity.foreground_id.is_some() && self.observer.native_steer_supported()? {
            Ok(Some(InputRoute::Steering))
        } else if activity.phase != crate::exchange::ActivityPhase::Idle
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
        crate::exchange::questions_block_task_work(
            &self.coordinator.submissions.snapshot()?,
            &self.questions,
        )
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
        let result = match method {
            RuntimeMethod::SessionTurnSteer => {
                crate::protocol::validate_root_control(request.params.get("target"))?;
                let command =
                    crate::exchange::command::CommandRequest::from_steering(request.params)?;
                match self.execute_command(command, sink).await {
                    Ok(result) => serde_json::to_value(result)?,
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
                let target = request
                    .params
                    .get("target")
                    .cloned()
                    .map(serde_json::from_value::<crate::exchange::command::InputSubmissionTarget>)
                    .transpose()?;
                let operation: InputOperation = crate::codec::from_value(request.params)?;
                let command = match target {
                    Some(target) => crate::exchange::command::CommandRequest::from_targeted_input(
                        operation, target,
                    )?,
                    None => crate::exchange::command::CommandRequest::from_input(operation)?,
                };
                let id = command.id.clone();
                let outcome = self.execute_command(command, sink).await;
                match outcome {
                    Ok(_) => {}
                    Err(crate::exchange::command::ExecuteCommandError::Failed(
                        crate::exchange::command::CommandFailure::Input(_)
                        | crate::exchange::command::CommandFailure::LegacyInputRejected,
                    )) if self
                        .coordinator
                        .submissions
                        .operation(id.as_str())?
                        .is_some() => {}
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
                serde_json::to_value(
                    self.input_operation_receipt(id.as_str())?
                        .context("committed input command has no domain receipt")?,
                )?
            }
            RuntimeMethod::SessionInputOperationGet => serde_json::to_value(
                self.input_operation_receipt(
                    request.params["id"]
                        .as_str()
                        .context("input operation identity is required")?,
                )?,
            )?,
            RuntimeMethod::SessionInputGet => {
                serde_json::to_value(self.coordinator.submissions.snapshot()?)?
            }
            _ => unreachable!("input routing accepts only input commands and queries"),
        };
        sink.send_response(Response::success(request.id, result)?)
            .await?;
        Ok(())
    }

    fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
        let queue = &self.coordinator.submissions;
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
        let input = self.coordinator.submissions.clone();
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
                    || controller.coordinator.execution.is_closed()
                {
                    while jobs.join_next().await.is_some() {}
                    break;
                }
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
                            || controller.coordinator.execution.is_closed() =>
                    {
                        while jobs.join_next().await.is_some() {}
                        break;
                    }
                    Err(error) => {
                        let _ = sink.send_event(SessionEvent {
                            session_id: controller.catalog_request.read().await.harness_session_id.clone(),
                            event: "provider_event".into(),
                            payload: json!({"kind":"error","text":format!("Input delivery failed: {error:#}")}),
                        }).await;
                        false
                    }
                };
                let admission = controller.coordinator.execution.clone();
                drop(controller);
                tokio::select! {
                    _ = notified => {},
                    _ = state_changed => {},
                    result = jobs.join_next_with_id(), if !jobs.is_empty() => {
                        match result {
                            Some(Ok(_)) => {}
                            Some(Err(error)) => {
                                let Some(controller) = owner.upgrade() else { break };
                                controller.trace.record(controller.observer.session_id(), "local_work.observation_lost", json!({"job_id":error.id().to_string(),"cancelled":error.is_cancelled(),"panicked":error.is_panic()}));
                                let _ = sink.send_event(SessionEvent {
                                    session_id: controller.catalog_request.read().await.harness_session_id.clone(),
                                    event: "provider_event".into(),
                                    payload: json!({"kind":"error","code":"local_work_observation_lost","text":"Queued local work ended before its outcome could be observed"}),
                                }).await;
                            }
                            None => {}
                        }
                    }
                    permit = admission.acquire_owned(), if wait_execution => { drop(permit); }
                }
            }
        }));
        self.coordinator.submissions.changed.notify_one();
        Ok(())
    }

    async fn admit_input(
        self: &Arc<Self>,
        sink: &MessageSender,
        jobs: &mut JoinSet<()>,
    ) -> Result<InputProgress> {
        if !self.observer.pending.is_empty() {
            // Supply the current transport to the owner of already committed input.
            self.exchange_owner.input_ready(sink.clone()).await?;
        }
        if matches!(
            self.recover_automatic_plan_acceptance(sink).await?,
            AutomaticAcceptanceRecovery::Applied
        ) {
            return Ok(InputProgress::Started);
        }
        let Ok(control) = self.coordinator.control.clone().try_acquire_owned() else {
            return Ok(InputProgress::Waiting);
        };
        let snapshot = self.observer.input_readiness()?;
        let engine = self
            .broker
            .lock()
            .await
            .execution_registry()
            .existing_owner(&crate::provider::ThreadOwner::root(&snapshot.session.id))?;
        let native_active = engine
            .map(|engine| engine.active_invocation_scope())
            .transpose()?
            .flatten()
            .is_some();
        let steering_available = self.coordinator.execution.available_permits() == 0
            && (self.parent_input.is_active() || snapshot.native_steer && native_active);
        let policy = if steering_available || snapshot.checks_running {
            crate::exchange::InputQueuePolicy::AllowSteering
        } else {
            crate::exchange::InputQueuePolicy::Ordered
        };
        let (message, command) = match crate::exchange::select_pending_input(
            self.coordinator.submissions.snapshot()?,
            &self.questions,
            policy,
        )? {
            crate::exchange::PendingInput::Empty => {
                drop(control);
                if matches!(
                    self.exchange_owner.input_ready(sink.clone()).await?,
                    crate::exchange::InputReadiness::Started
                ) {
                    return Ok(InputProgress::Started);
                }
                return self.complete_input_checks(sink, jobs).await;
            }
            crate::exchange::PendingInput::Waiting
            | crate::exchange::PendingInput::WaitExecution => {
                drop(control);
                return Ok(match self.exchange_owner.input_ready(sink.clone()).await? {
                    crate::exchange::InputReadiness::Started => InputProgress::Started,
                    crate::exchange::InputReadiness::WaitExecution => InputProgress::WaitExecution,
                    crate::exchange::InputReadiness::Waiting => InputProgress::Waiting,
                });
            }
            crate::exchange::PendingInput::Ready(selection) => selection.into_parts(),
        };
        if let Some(command) = command {
            drop(control);
            let result = super::task_state::apply_command(
                self,
                &snapshot.session.id,
                &command,
                None,
                self.goal_max_turns,
                sink,
            )
            .await;
            let outcome = result.map_err(|error| {
                use crate::exchange::command::{CommandFailure, ExecuteCommandError};
                if let Some(ExecuteCommandError::Failed(failure)) =
                    error.downcast_ref::<ExecuteCommandError>()
                {
                    return failure.clone();
                }
                if let Some(failure) =
                    error.downcast_ref::<crate::exchange::command::TaskCommandFailure>()
                {
                    return CommandFailure::Task(failure.clone());
                }
                CommandFailure::PrerequisiteFailed
            });
            self.exchange_owner
                .settle_local_input(
                    crate::exchange::command::InputRevision {
                        id: crate::exchange::command::InputId::new(message.id.clone())?,
                        revision: message.revision,
                    },
                    outcome,
                    sink.clone(),
                )
                .await?;
            return Ok(InputProgress::Started);
        }
        drop(control);
        let readiness = self.exchange_owner.input_ready(sink.clone()).await?;
        Ok(match readiness {
            crate::exchange::InputReadiness::Started => InputProgress::Started,
            crate::exchange::InputReadiness::WaitExecution => InputProgress::WaitExecution,
            crate::exchange::InputReadiness::Waiting => InputProgress::Waiting,
        })
    }

    /// Schedule an eligible immutable ExecutePlan intent; the owner revalidates approval and dispatch.
    async fn recover_automatic_plan_acceptance(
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
            crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
        ) {
            return Ok(AutomaticAcceptanceRecovery::Unchanged);
        }
        let snapshot = self.coordinator.submissions.snapshot()?;
        // Recover complete submissions without replaying provider work.
        if !snapshot.messages.iter().any(|message| {
            !snapshot.suspended
                && message.is_direct_prompt()
                && message.delivery() == InputDelivery::Queued
                && message.reservation().is_none()
        }) && crate::task::command::SessionCommand::approved_revision(&task)?.is_some()
        {
            task.permit()
                .validate(self.task_controller.current()?.as_ref())?;
            let current = self
                .task_controller
                .current()?
                .context("planning task is missing")?;
            let Some(mut command) =
                crate::task::command::SessionCommand::approved_revision(&current)?
            else {
                return Ok(AutomaticAcceptanceRecovery::Unchanged);
            };
            // The command journal answers a repeated operation identity with its recorded
            // reply and changes nothing, so resubmitting a journaled acceptance cannot make
            // progress. A finished one is reported once and left for the user; an unfinished
            // one already belongs to the exchange owner.
            let id = crate::exchange::command::CommandId::new(command.operation_id.clone())?;
            if let Some(record) = self.exchange_owner.command_status(id).await? {
                if record.completion().is_some()
                    && let Some(current) = self.task_controller.current()?
                    && crate::task::command::SessionCommand::approved_revision(&current)?
                        .is_some_and(|eligible| eligible.operation_id == command.operation_id)
                {
                    self.report_stopped_plan_acceptance(&command.operation_id, sink)
                        .await;
                }
                return Ok(AutomaticAcceptanceRecovery::Unchanged);
            }
            if crate::task::command::SessionCommand::recorded_acceptance(&current).is_none()
                && let crate::task::command::SessionAction::Execute { selection } =
                    &mut command.action
            {
                let session = crate::storage::HistoryReader::current(&self.data_root)?
                    .load_session(self.observer.session_id())?
                    .context("session is missing")?;
                selection.approval_mode = Some(session.approval_mode);
            }
            super::task_state::apply_command(
                self,
                self.observer.session_id(),
                &command,
                None,
                self.goal_max_turns,
                sink,
            )
            .await?;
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
        self.trace.record(
            self.observer.session_id(),
            "plan.automatic_acceptance_stopped",
            json!({"command_id":operation_id,"reason":"operation_already_finished"}),
        );
        let _ = sink
            .send_event(SessionEvent {
                session_id: self.observer.session_id().to_owned(),
                event: "provider_event".into(),
                payload: json!({
                    "kind":"error",
                    "code":"automatic_acceptance_stopped",
                    "text":"Automatic plan acceptance stopped: this revision's acceptance already finished, so it was not submitted again. Accept the plan from the review, or run /plan accept off and /plan accept on to accept it as a new decision.",
                }),
            })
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
                        if sink.send_event(event).await.is_err() { break; }
                    }
                }
                Err(error) => {
                    let _ = sink.send_event(SessionEvent {
                        session_id: controller.observer.session_id().to_owned(),
                        event: "provider_event".into(),
                        payload: json!({"kind":"error","text":format!("Queue completion checks failed: {error}")}),
                    }).await;
                }
            }
            controller.coordinator.submissions.changed.notify_one();
        });
        Ok(InputProgress::Started)
    }

    /// Read the same revision-scoped authority that the owner revalidates before dispatch.
    #[cfg(test)]
    pub(super) fn task_input_is_current(
        &self,
        purpose: &crate::input::InputPurpose,
    ) -> Result<bool> {
        crate::input::input_purpose_is_current(
            &self.task_controller,
            &self.questions,
            purpose,
            &self.data_root,
            self.observer.session_id(),
        )
        .map_err(Into::into)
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
