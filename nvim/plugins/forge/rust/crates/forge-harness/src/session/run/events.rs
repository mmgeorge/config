//! Handle queued requests and provider events before advancing session work.

use super::*;
use crate::session::planning::{PlanQuestionAnswerError, PlanQuestionAnswerRequest, SavedPlanAnswer};
use crate::session::provider_lifecycle::ProviderLifecycleError;
use crate::session::publication::PublicationOrigin;
use crate::session::QuestionEventError;

impl SessionLoop {
    /// Handle one queue entry before the session schedules more work.
    pub(super) async fn handle_event(
        &mut self,
        event: SessionEvent,
        env: &SessionContext,
        step: u64,
    ) {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        match event {
            SessionEvent::PlanQuestionAnswer { answer, reply } => {
                if self.queue.commands.storage_unavailable() {
                    let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
                    return;
                }
                let operation = answer.operation_id();
                let result = self.answer_plan_question(env, &answer);
                let code = result
                    .as_ref()
                    .err()
                    .map(QuestionEventError::code);
                let reply_sent = reply.send(result).is_ok();
                tracing::debug!(
                    session,
                    step,
                    ?operation,
                    ?code,
                    reply_sent,
                    "plan question answer resolved"
                );
            }
            SessionEvent::QuestionChange { change, reply } => {
                if self.queue.commands.storage_unavailable() {
                    let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
                    return;
                }
                if change.tool_call().is_some() {
                    self.stage_question_tool(crate::session::question_tool::QuestionTool::Change {
                        change,
                        reply,
                    });
                    return;
                }
                let observer = &services.observer;
                if let Err(error) = self.question_waits.update(&observer.questions)
                    && error.error().requires_storage_fence()
                {
                    self.queue.commands.retention_failed(session, step);
                    services.provider_slot.close();
                }
                let result = match change.replay(&observer.questions) {
                    Ok(Some(snapshot)) => Ok(snapshot),
                    Ok(None) => change.apply_new(&observer.questions, &services.tasks),
                    Err(error) => Err(error),
                };
                if result.is_ok() {
                    self.question_inputs.request();
                    observer.input.changed.notify_one();
                    let _ = crate::session::question_input::refresh_question_rows(observer);
                }
                let _ = reply.send(result);
            }
            SessionEvent::QuestionCreate { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Create {
                    creation,
                    reply,
                });
            }
            SessionEvent::QuestionWait { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Wait {
                    creation: creation.waiting(),
                    reply,
                });
            }
            #[cfg(test)]
            SessionEvent::QuestionsReady {
                messages: output,
                reply,
            } => {
                if let Some(output) = output {
                    self.command_messages = Some(output);
                }
                self.question_inputs.request();
                let result = self
                    .question_inputs
                    .update(services)
                    .and_then(|progress| {
                        progress.ok_or(crate::session::QuestionInputError::ReplyLost)
                    });
                let _ = reply.send(result);
            }

            SessionEvent::ScheduleNextMessage { messages, reply } => {
                self.command_messages = Some(messages);
                let outcome = self
                    .schedule_next_message(env, step)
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
            SessionEvent::CommandStorageFailed(reason) => {
                tracing::error!(session, step, ?reason, "command storage failed");
                self.queue.commands.retention_failed(session, step);
            }
            SessionEvent::Command {
                request,
                messages: output,
                reply,
            } => {
                if let Some(output) = output {
                    self.command_messages = Some(output);
                }
                let active_command = self
                    .command
                    .as_mut()
                    .map(|command| command.observer_command(&request.id));
                let stop_target = if matches!(&request.command, Command::CancelExchange(cancel) if cancel.steering.is_empty())
                {
                    self
                        .foreground
                        .as_ref()
                        .map(|turn| crate::session::command_queue::CapturedTurn {
                            foreground: turn.id,
                            invocation: turn.transaction.invocation_scope().ok().flatten(),
                        })
                } else {
                    None
                };
                self.queue.commands.admit(
                    CommandAdmission {
                        stop_target,
                        request,
                        reply,
                    },
                    active_command,
                    session,
                    step,
                );
            }
            SessionEvent::ApprovalTimeout { schedule_revision } => {
                self.pending_approval_timeout = Some(schedule_revision);
            }
            SessionEvent::RecoverObservation { queue, reply } => {
                // A failed owner never reopens execution, so a recovery would restart the
                // provider for nothing and leave the caller waiting on it; report the cause.
                if self.provider_state == ProviderState::Failed {
                    let reason = self
                        .failure_reason
                        .clone()
                        .expect("failed execution retains its cause");
                    let _ = reply.send(Err(
                        crate::session::provider_lifecycle::ProviderLifecycleError::SessionUnavailable(
                            reason,
                        ),
                    ));
                    return;
                }
                self.restart
                    .request(queue, &services.observer.session_events(), reply);
            }
            SessionEvent::ProviderInitialized {
                initialized,
                messages: output,
                reply,
            } => {
                if let Some(output) = output.as_ref() {
                    self.command_messages = Some(output.clone());
                }
                let settings = if self.queue.commands.storage_unavailable() {
                    Err(ProviderLifecycleError::StateUnavailable)
                } else {
                    let mut live = live.lock().await;
                    initialized.and_then(|initialized| {
                        initialized.apply(&mut live)?;
                        live
                            .provider_session_settings()
                            .map_err(|_| ProviderLifecycleError::StateUnavailable)
                    })
                };
                let result = match settings {
                    Ok(settings) => {
                        services.provider.publish(settings).await;
                        Ok(())
                    }
                    Err(error) => {
                        if matches!(error, ProviderLifecycleError::StateUnavailable) {
                            self.fail_session(services);
                        }
                        Err(error)
                    }
                };
                let _ = reply.send(result);
            }
            SessionEvent::AttachPublications { messages: output } => {
                if self
                    .command_messages
                    .as_ref()
                    .is_none_or(MessageSender::is_closed)
                {
                    self.command_messages = Some(output);
                }
            }
            SessionEvent::ApplyProviderEvents {
                messages: output,
                reply,
            } => {
                if self.command_messages.is_none() {
                    self.command_messages = output;
                }
                let applied = {
                    let mut live = live.lock().await;
                    self.inputs
                        .submissions
                        .record_acceptance(services)
                        .map_err(crate::error::HarnessError::from)
                        .and_then(|()| live.drain_session_events())
                };
                let applied = applied
                    .and_then(|events| {
                        for event in events {
                            retain_publication(event, services, session, step)?;
                        }
                        Ok(())
                    })
                    .map_err(ProviderObservationError::Apply);
                let _ = reply.send(applied);
            }
            SessionEvent::ReconnectSnapshot { reply } => {
                if self.reconnect_requests.len() >= SESSION_QUEUE_CAPACITY {
                    let _ = reply.send(Err(crate::session::ReconnectError::QueueFull));
                } else {
                    self.reconnect_requests.push_back(reply);
                }
            }
            SessionEvent::ReconnectConfirmed {
                lease,
                messages: output,
                reply,
            } => {
                let result = services.publications.confirm_reconnect(&lease).map_err(Into::into);
                if result.is_ok() && output.is_some() {
                    self.command_messages = output;
                }
                let _ = reply.send(result);
            }
            SessionEvent::Status { id, reply } => {
                let _ = reply.send(Ok(self.queue.commands.record(&id)));
            }
            SessionEvent::Close => {
                for request in self.reconnect_requests.drain(..) {
                    let _ = request.send(Err(crate::session::ReconnectError::SessionClosed));
                }
                self.question_waits.close();
                self.queue.receiver.close();
                self.queue.commands.close(session, step);
            }
        }
    }

    /// Save the answer once before waking input and notifying the editor.
    fn answer_plan_question(
        &mut self,
        env: &SessionContext,
        request: &PlanQuestionAnswerRequest,
    ) -> std::result::Result<SavedPlanAnswer, QuestionEventError> {
        let services = &env.services;
        let observer = &services.observer;
        let permit = QuestionUpdatePermit::for_update_step(&env.session_id);
        let mut store = crate::history::writer::HistoryWriter::lease_for(&observer.data_root)
            .map_err(|error| QuestionEventError::PlanAnswer(PlanQuestionAnswerError::State(error.into())))?;
        let result = services.publications.ordered_mutation(QuestionEventError::AdmissionClosed, || {
            store.commit_question_answer(&permit, request, &|answer, workspace, provider| {
                answer.prepare_prompt(
                    observer.providers,
                    &observer.data_root,
                    workspace,
                    permit.session(),
                    provider,
                )
            }).map_err(QuestionEventError::PlanAnswer)
        })?;
        let event = result
            .notification(permit.session())
            .map_err(|error| QuestionEventError::State(error.into()))?;
        services.publications.publish_once(
            PublicationOrigin::PlanQuestionAnswer(request.operation_id().to_owned()),
            event,
        ).map_err(|error| QuestionEventError::State(error.into()))?;
        drop(store);
        self.question_inputs.request();
        observer.input.changed.notify_one();
        Ok(result)
    }
}
