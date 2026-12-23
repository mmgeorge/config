//! Apply mailbox events at the start of each session step.

use super::*;

impl Session {
    /// Admit caller intent and internal evidence without running nested lifecycle commands.
    pub(super) async fn handle_event(
        &mut self,
        event: OwnerEvent,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) {
        let RunnerContext {
            session_state,
            services,
            session_id: session,
        } = env;
        match event {
            OwnerEvent::PlanQuestionAnswer { answer, reply } => {
                if self.inbox.commands.storage_unavailable() {
                    let _ = reply.send(Err(crate::session::QuestionEventError::AdmissionClosed));
                    return;
                }
                let operation = answer.operation_id().to_owned();
                let permit = QuestionUpdatePermit::for_update_step(session);
                let result = crate::session::plan_question::commit(&permit, &answer, services);
                if result.is_ok() {
                    self.question_inputs.request();
                    services.input.changed.notify_one();
                }
                let code = result
                    .as_ref()
                    .err()
                    .map(crate::session::QuestionEventError::code);
                let observed = reply.send(result).is_ok();
                tracing::debug!(
                    session,
                    step,
                    ?operation,
                    ?code,
                    observed,
                    "plan question answer resolved"
                );
            }
            OwnerEvent::QuestionChange { change, reply } => {
                if self.inbox.commands.storage_unavailable() {
                    let _ = reply.send(Err(crate::session::QuestionEventError::AdmissionClosed));
                    return;
                }
                if change.tool_call().is_some() {
                    self.stage_question_tool(crate::session::question_tool::QuestionTool::Change {
                        change,
                        reply,
                    });
                    return;
                }
                if let Err(error) = self.question_waits.update(services, session, step)
                    && error.error().requires_storage_fence()
                {
                    self.inbox.commands.retention_failed(session, step);
                    services.execution.close();
                }
                let result = change.apply(&services.questions, &services.tasks);
                if result.is_ok() {
                    self.question_inputs.request();
                    services.input.changed.notify_one();
                    let _ = crate::session::question_input::present_question_change(services);
                }
                let _ = reply.send(result);
            }
            OwnerEvent::QuestionCreate { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Create {
                    creation,
                    reply,
                });
            }
            OwnerEvent::QuestionWait { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Wait {
                    creation: creation.waiting(),
                    reply,
                });
            }
            #[cfg(test)]
            OwnerEvent::QuestionsReady {
                messages: output,
                reply,
            } => {
                if let Some(output) = output {
                    state.command_messages = Some(output);
                }
                self.question_inputs.request();
                let result = self
                    .question_inputs
                    .update(services, state.command_messages.as_ref())
                    .and_then(|progress| {
                        progress.ok_or(crate::session::QuestionInputError::ObservationLost)
                    });
                let _ = reply.send(result);
            }

            OwnerEvent::ScheduleNextMessage { messages, reply } => {
                state.command_messages = Some(messages.clone());
                let outcome = self
                    .schedule_next_message(&messages, env, state, step)
                    .await;
                if let Err(error) = &outcome {
                    tracing::debug!(
                        session,
                        step,
                        code = error.code(),
                        "message delivery declined"
                    );
                }
                let _ = reply.send(outcome);
            }
            OwnerEvent::CommandStorageFailed(reason) => {
                tracing::error!(session, step, ?reason, "command storage failed");
                self.inbox.commands.retention_failed(session, step);
            }
            OwnerEvent::Command {
                request,
                messages: output,
                reply,
            } => {
                let request = *request;
                if let Some(output) = output {
                    state.command_messages = Some(output);
                }
                let observed = state
                    .command
                    .as_mut()
                    .map(|command| command.observer_command(&request.id));
                let stop_target = if matches!(&request.command, Command::CancelExchange(cancel) if cancel.steering.is_empty())
                {
                    state
                        .foreground
                        .as_ref()
                        .map(|turn| crate::session::queue::CapturedTurn {
                            foreground: turn.id,
                            invocation: turn.transaction.invocation_scope().ok().flatten(),
                        })
                } else {
                    None
                };
                self.inbox.commands.admit(
                    CommandAdmission {
                        stop_target,
                        request,
                        reply,
                    },
                    observed,
                    session,
                    step,
                );
            }
            OwnerEvent::ApprovalTimeout { schedule_revision } => {
                self.pending_approval_timeout = Some(schedule_revision);
            }
            OwnerEvent::RecoverObservation { inbox, reply } => {
                // A failed owner never reopens execution, so a recovery would restart the
                // provider for nothing and leave the caller waiting on it; report the cause.
                if self.execution_state == ExecutionState::Failed {
                    let reason = self
                        .failure_reason
                        .clone()
                        .expect("failed execution retains its cause");
                    let _ = reply.send(Err(
                        crate::session::provider_lifecycle::ProviderLifecycleFailure::SessionUnavailable(
                            reason,
                        ),
                    ));
                    return;
                }
                self.restart
                    .request(inbox, &services.observer.session_events(), reply);
            }
            OwnerEvent::ProviderInitialized {
                initialized,
                messages: output,
                reply,
            } => {
                if let Some(output) = output.as_ref() {
                    state.command_messages = Some(output.clone());
                }
                let mut result = if self.inbox.commands.storage_unavailable() {
                    Err(crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable)
                } else {
                    let mut session_state = session_state.lock().await;
                    initialized.and_then(|initialized| initialized.commit(&mut session_state))
                };
                if result.is_ok() {
                    let catalog = { session_state.lock().await.provider_session_settings() };
                    match catalog {
                        Ok(catalog) => {
                            services.provider.publish(catalog).await;
                        }
                        Err(_) => result = Err(
                            crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable,
                        ),
                    }
                }
                if matches!(
                    &result,
                    Err(crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable)
                ) {
                    self.execution_fail(services);
                }
                let _ = reply.send(result);
            }
            OwnerEvent::AttachPublications { messages: output } => {
                if state
                    .command_messages
                    .as_ref()
                    .is_none_or(MessageSender::is_closed)
                {
                    state.command_messages = Some(output);
                }
            }
            OwnerEvent::ProviderReady {
                messages: output,
                reply,
            } => {
                if state.command_messages.is_none() {
                    state.command_messages = output.clone();
                }
                let observed = {
                    let mut session_state = session_state.lock().await;
                    self.inputs
                        .pending
                        .observe_acceptance(services)
                        .map_err(crate::error::HarnessError::from)
                        .and_then(|()| session_state.drain_session_events())
                };
                let observed = observed
                    .and_then(|events| {
                        for event in events {
                            retain_publication(event, output.as_ref(), services, session, step)?;
                        }
                        Ok(())
                    })
                    .map_err(ProviderObservationError::Commit);
                if let Err(ProviderObservationError::Commit(error)) = &observed
                    && error.chain().any(|cause| {
                        cause.downcast_ref::<forge_provider_api::ExecutionFault>()
                            == Some(&forge_provider_api::ExecutionFault::ExecutionOwnershipConflict)
                    })
                {}
                let _ = reply.send(observed);
            }
            OwnerEvent::ReconnectSnapshot { reply } => {
                if self.reconnect_requests.len() >= OWNER_QUEUE_CAPACITY {
                    let _ = reply.send(Err(crate::session::ReconnectError::QueueFull));
                } else {
                    self.reconnect_requests.push_back(reply);
                }
            }
            OwnerEvent::ReconnectConfirmed {
                confirmation,
                messages: output,
                reply,
            } => {
                let result = confirmation.confirm(services);
                if result.is_ok() && output.is_some() {
                    state.command_messages = output;
                }
                let _ = reply.send(result);
            }
            OwnerEvent::Status { id, reply } => {
                let _ = reply.send(
                    self.inbox
                        .commands
                        .committed(&id)
                        .map_err(|_| ExecuteCommandError::ObservationLost),
                );
            }
            OwnerEvent::Close => {
                for request in self.reconnect_requests.drain(..) {
                    let _ = request.send(Err(crate::session::ReconnectError::OwnerClosed));
                }
                self.question_waits.close();
                self.inbox.receiver.close();
                self.inbox.commands.close(session, step);
            }
        }
    }
}
