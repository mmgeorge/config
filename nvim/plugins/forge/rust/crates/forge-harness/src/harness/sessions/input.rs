use super::*;
use crate::session::input::ScheduleResult;

use crate::session::input::{InputStatus, InputRoute, InputUpdate};

impl SessionHandle {
    /// Release admitted drafts only after the complete native session row commits.
    pub(super) fn commit_provisional_input(
        &self,
        provider: &crate::session::provider::Provider,
    ) -> Result<()> {
        let started = Instant::now();
        let thread =
            crate::session::provider::ThreadIdentity::root(self.services.observer.session_id());
        let result = self
            .services.observer.input
            .commit_provisional(|| provider.check_startup_resources(&thread));
        tracing::info!(
            event_name = "startup.input",
            session_id = self.services.observer.session_id(),
            phase = "commit_provisional",
            duration_ms = started.elapsed().as_secs_f64() * 1000.0,
            success = result.is_ok()
        );
        result
    }

    /// Choose a route from published session activity when no input route was recorded.
    pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
        let activity = self
            .services.observer
            .activity
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
            .clone();
        if activity.foreground_id.is_some() && self.services.observer.native_steer_supported()? {
            Ok(Some(InputRoute::Steering))
        } else if activity.phase != crate::session::ActivityPhase::Idle
            || self
                .services.observer
                .session_cache
                .has_elicitation()
                .is_ok_and(|has_elicitation| has_elicitation)
        {
            Ok(Some(InputRoute::Turn))
        } else {
            Ok(None)
        }
    }

    /// Keep automatic work behind both the required gate and committed answers awaiting delivery.
    pub(super) fn questions_block_work(&self) -> Result<bool> {
        crate::session::input::questions_block_task_work(&self.services.observer.input.snapshot()?, &self.services.observer.questions)
            .map_err(Into::into)
    }
    /// Submit changes to the session's input queue and return its current view.
    pub(super) async fn input_request(
        &self,
        request: Request,
        method: RuntimeMethod,
        sink: &MessageSender,
    ) -> Result<()> {
        let observer = &self.services.observer;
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
                use crate::session::command::{CommandRequest, ExecuteCommandError};
                let started = Instant::now();
                let crate::protocol::input::ApplyInput { operation, target } =
                    request.decode_params()?;
                let command = CommandRequest::from_input(operation, target)?;
                let submitting = command.command.submission().is_some();
                match self.provisional_input(&command).await {
                    Ok(Some(update)) => {
                        if submitting {
                            tracing::info!(
                                event_name = "startup.input",
                                session_id = observer.session_id(),
                                request_id = request.id,
                                phase = "accept_provisional",
                                duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                                success = update.error.is_none()
                            );
                        }
                        sink.send_response(Response::success(request.id, update)?)
                            .await?;
                        return Ok(());
                    }
                    Ok(None) => {}
                    Err(error) => {
                        if let crate::error::HarnessError::CommandRecordError(record) = error.kind()
                            && matches!(
                                record.as_ref(),
                                crate::session::command_records::CommandRecordError::IdentityConflict
                            )
                        {
                            let conflict = ExecuteCommandError::IdentityConflict;
                            sink.send_response(Response::failure(
                                request.id,
                                conflict.code(),
                                conflict.to_string(),
                            ))
                            .await?;
                            return Ok(());
                        }
                        return Err(error);
                    }
                }
                let id = command.id.clone();
                let outcome = self.execute_command(command, sink).await;
                match outcome {
                    Ok(_) => {}
                    Err(crate::session::command::ExecuteCommandError::Failed(
                        crate::session::command::CommandError::Input(_),
                    )) if observer.input.operation(id.as_str())?.is_some() => {}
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
                        session_id = observer.session_id(),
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
                Response::success(request.id, observer.input.snapshot()?)?
            }
            _ => unreachable!("input routing accepts only input commands and queries"),
        };
        sink.send_response(response).await?;
        Ok(())
    }

    async fn provisional_input(
        &self,
        command: &crate::session::command::CommandRequest,
    ) -> Result<Option<InputUpdate>> {
        use crate::session::input::{
            InputKind, InputRejectedError, ProvisionalInput, ProvisionalInputUpdate,
        };

        let queue = &self.services.observer.input;
        let mut operation = match queue.provisional_input(command)? {
            ProvisionalInput::Live => return Ok(None),
            ProvisionalInput::Replay(update) => return Ok(Some(update)),
            ProvisionalInput::Draft(operation) => operation,
        };
        ensure!(
            command.command.submission().is_none_or(|message| {
                matches!(message.kind, InputKind::User) && message.turn().is_none()
            }),
            "targeted input requires an established session"
        );
        let session = self.services.observer.session_id();
        let warnings = crate::session::prepare_provisional_input(
            &mut operation,
            queue.workspace(),
            session,
        )
        .await?;
        let update = match queue.apply_provisional(command, operation)? {
            None => return Ok(None),
            Some(ProvisionalInputUpdate::Replay(update)) => return Ok(Some(update)),
            Some(ProvisionalInputUpdate::Applied(update)) => update,
        };
        if update.error.is_none() || update.error_code == Some(InputRejectedError::MissingContent) {
            for event in warnings {
                self.services.publications.publish(event)?;
            }
        }
        self.services.publications.publish(SessionEvent::new(
            session.into(),
            forge_protocol::contract::SessionEventName::InputChanged,
            &update,
        )?)?;
        Ok(Some(update))
    }

    fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
        let queue = &self.services.observer.input;
        if let Some(update) = queue.operation(id)? {
            return Ok(Some(update));
        }
        if self.services.observer.questions.has_clarification_operation(id)? {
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
        let weak_handle = Arc::downgrade(self);
        let input = self.services.observer.input.clone();
        let cache_changed = self.services.observer.session_cache.changed.clone();
        let sink = sink.clone();
        *task = Some(tokio::spawn(async move {
            loop {
                let notified = input.changed.notified();
                let state_changed = cache_changed.notified();
                let Some(handle) = weak_handle.upgrade() else {
                    break;
                };
                if handle.input_stopping.load(Ordering::Acquire)
                    || handle.services.provider_slot.is_closed()
                {
                    break;
                }
                let event_queue = handle.services.observer.session_events();
                let progress = handle.admit_input(&sink).await;
                let wait_execution = match progress {
                    Ok(ScheduleResult::Started) => continue,
                    Ok(ScheduleResult::WaitForTurn) => true,
                    Ok(ScheduleResult::Waiting | ScheduleResult::QueueEmpty) => false,
                    // Shutdown can close the session queue between the stopping check
                    // above and this admission attempt. No input remains deliverable once
                    // shutdown began, so that failure ends the loop without an error.
                    Err(_)
                        if handle.input_stopping.load(Ordering::Acquire)
                            || handle.services.provider_slot.is_closed() =>
                    {
                        break;
                    }
                    // The session listener reports this generation's terminal failure.
                    // Queue wakeups can observe it repeatedly while recovery runs.
                    Err(error) if event_queue.is_terminal_failure(&error) => false,
                    Err(error) => {
                        let reason = error.display_message();
                        let _ = sink
                            .send_event(
                                ProviderNotice::error(
                                    format!("Input delivery failed: {reason}"),
                                    None,
                                )
                                .event(
                                    handle
                                        .services.provider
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
                let provider = handle.services.provider_slot.clone();
                drop(handle);
                tokio::select! {
                    _ = notified => {},
                    _ = state_changed => {},
                    permit = provider.acquire(), if wait_execution => { drop(permit); }
                }
            }
        }));
        self.services.observer.input.changed.notify_one();
        Ok(())
    }

    async fn admit_input(self: &Arc<Self>, sink: &MessageSender) -> Result<ScheduleResult> {
        if self.services.observer.input.is_provisional() {
            return Ok(ScheduleResult::Waiting);
        }
        if !self.services.observer.input.pending.is_empty() {
            // Let the session send the next queued input using the current connection.
            self.sender.schedule_next_message(sink.clone()).await?;
        }
        if self.resume_approved_plan(sink).await? {
            return Ok(ScheduleResult::Started);
        }
        Ok(self.sender.schedule_next_message(sink.clone()).await?)
    }

    /// Resume a reviewer's recorded decision. New automatic approvals are applied at exchange close.
    async fn resume_approved_plan(&self, sink: &MessageSender) -> Result<bool> {
        if self.questions_block_work()? {
            return Ok(false);
        }
        let Some(task) = self.services.tasks.current()? else {
            return Ok(false);
        };
        if !matches!(
            task.status(),
            crate::session::tasks::TaskStatus::Running | crate::session::tasks::TaskStatus::Waiting
        ) {
            return Ok(false);
        }
        let snapshot = self.services.observer.input.snapshot()?;
        // Recover complete submissions without replaying provider work.
        if !snapshot.messages.iter().any(|message| {
            !snapshot.suspended
                && message.is_direct_prompt()
                && message.status() == InputStatus::Queued
                && message.reservation().is_none()
        }) && crate::session::tasks::command::SessionCommand::recorded_acceptance(&task)
            .is_some()
        {
            task.permit()
                .validate(self.services.tasks.current()?.as_ref())?;
            let current = self
                .services.tasks
                .current()?
                .context("planning task is missing")?;
            let Some(command) =
                crate::session::tasks::command::SessionCommand::recorded_acceptance_command(
                    &current,
                )
            else {
                return Ok(false);
            };
            // The command journal answers a repeated operation identity with its recorded
            // reply and changes nothing, so resubmitting a journaled acceptance cannot make
            // progress. A finished one is reported once and left for the user; an unfinished
            // one is already scheduled by the session.
            let id = crate::session::command::CommandId::new(command.operation_id.clone())?;
            if let Some(record) = self.sender.command_status(id).await? {
                if record.result().is_some()
                    && let Some(current) = self.services.tasks.current()?
                    && crate::session::tasks::command::SessionCommand::recorded_acceptance_command(
                        &current,
                    )
                    .is_some_and(|eligible| eligible.operation_id == command.operation_id)
                {
                    self.report_stopped_plan_acceptance(&command.operation_id, sink)
                        .await;
                }
                return Ok(false);
            }
            super::task_state::apply_command(self, &command, None, sink).await?;
            return Ok(true);
        }
        Ok(false)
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
            .send_event(ProviderNotice::error("Automatic plan acceptance stopped: this revision's acceptance already finished, so it was not submitted again. Accept the plan from the review, or run /plan accept off and /plan accept on to accept it as a new decision.".into(),Some("automatic_acceptance_stopped")).event(self.services.observer.session_id().to_owned()))
            .await;
    }

}
