//! Handle queued requests and provider events before advancing session work.

use super::*;
use crate::plan_answer::{PlanQuestionAnswerError, PlanQuestionAnswerRequest, SavedPlanAnswer};
use crate::session::provider_lifecycle::ProviderLifecycleError;
use crate::session::editor::QuestionEventKey;
use crate::session::question_event::{QuestionEventError, QuestionRequest, QuestionTool};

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
            SessionEvent::Question(request) => self.handle_question_request(request, env, step),
            #[cfg(test)]
            SessionEvent::QuestionsReady { reply } => {
                self.question_inputs.request();
                let result = self
                    .question_inputs
                    .update(services)
                    .and_then(|progress| {
                        progress.ok_or(crate::session::QuestionInputError::ReplyLost)
                    });
                let _ = reply.send(result);
            }

            SessionEvent::ScheduleNextMessage { reply } => {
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
            SessionEvent::Command { request, reply } => {
                let active_command = self
                    .command
                    .as_mut()
                    .and_then(|command| command.command_for_retry(&request.id));
                let stop_target = if matches!(&request.command, Command::CancelExchange(cancel) if cancel.steering.is_empty())
                {
                    self
                        .scheduled_input
                        .as_ref()
                        .map(|turn| crate::session::command_queue::StopTargetId {
                            operation_id: turn.id,
                            invocation: turn.request.as_ref().and_then(|request| request.invocation_scope().ok().flatten()),
                        })
                } else {
                    None
                };
                self.queue.commands.admit(
                    &request.id,
                    stop_target,
                    reply,
                    active_command,
                    session,
                    step,
                );
            }
            SessionEvent::ApprovalTimeout { schedule_revision } => {
                self.pending_approval_timeout = Some(schedule_revision);
            }
            SessionEvent::RecoverListener { queue, reply } => {
                // A failed owner never reopens execution, so a recovery would restart the
                // provider for nothing and leave the caller waiting on it; report the cause.
                if let ProviderState::Failed(reason) = &self.provider_state {
                    let _ = reply.send(Err(
                        crate::session::provider_lifecycle::ProviderLifecycleError::SessionUnavailable(
                            reason.clone(),
                        ),
                    ));
                    return;
                }
                self.restart
                    .request(queue, &services.provider_events.current(), reply);
            }
            SessionEvent::ProviderInitialized { initialized, reply } => {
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
                            self.fail_session(services, SESSION_FAILED);
                        }
                        Err(error)
                    }
                };
                let _ = reply.send(result);
            }
            SessionEvent::ApplyProviderEvents { reply } => {
                let applied = {
                    let mut live = live.lock().await;
                    self.inputs
                        .submissions
                        .record_acceptance(services)
                        .map_err(crate::error::HarnessError::from)
                        .and_then(|()| live.drain_session_events())
                };
                let applied = applied
                    .and_then(|events| services.editor.send_batch(events).map_err(Into::into))
                    .map_err(ProviderEventError::Apply);
                let _ = reply.send(applied);
            }
            SessionEvent::ReconnectSnapshot { reply } => {
                if self.reconnect_requests.len() >= SESSION_QUEUE_CAPACITY {
                    let _ = reply.send(Err(crate::session::ReconnectError::QueueFull));
                } else {
                    self.reconnect_requests.push_back(reply);
                }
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

    fn handle_question_request(&mut self, request: QuestionRequest, env: &SessionContext, step: u64) {
        let services = &env.services;
        let session = &env.session_id;
        match request {
            QuestionRequest::AnswerPlan { answer, reply } => {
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
            QuestionRequest::Change { change, reply } => {
                if self.queue.commands.storage_unavailable() {
                    let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
                    return;
                }
                let view = &services.view;
                if let Err(error) = self.question_waits.update(&view.questions)
                    && error.error().requires_storage_fence()
                {
                    self.queue.commands.retention_failed(session, step);
                    services.provider_slot.close();
                }
                let result = match change.replay(&view.questions) {
                    Ok(Some(snapshot)) => Ok(snapshot),
                    Ok(None) => change.apply_new(&view.questions, &services.tasks),
                    Err(error) => Err(error),
                };
                if result.is_ok() {
                    self.question_inputs.request();
                    view.input.changed.notify_one();
                    let _ = crate::session::question_input::refresh_question_rows(view);
                }
                let _ = reply.send(result);
            }
            QuestionRequest::Tool(tool) => {
                if matches!(&tool, QuestionTool::Change { .. })
                    && self.queue.commands.storage_unavailable()
                {
                    tool.reject();
                    return;
                }
                self.stage_question_tool(tool);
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
        let view = &services.view;
        let session_id = &env.session_id;
        let mut store = crate::history::writer::HistoryWriter::lease_for(&view.data_root)
            .map_err(|error| QuestionEventError::PlanAnswer(PlanQuestionAnswerError::State(error.into())))?;
        let result = services.editor.ordered_mutation(QuestionEventError::AdmissionClosed, || {
            store.commit_question_answer(session_id, request, &|answer, workspace, provider| {
                crate::session::question_event::prepare_plan_answer_prompt(
                    answer,
                    services.providers,
                    &view.data_root,
                    workspace,
                    session_id,
                    provider,
                )
            }).map_err(QuestionEventError::PlanAnswer)
        })?;
        let event = result
            .notification(session_id)
            .map_err(|error| QuestionEventError::State(error.into()))?;
        services.editor.send_question(
            QuestionEventKey::PlanQuestionAnswer(request.operation_id().to_owned()),
            event,
        ).map_err(|error| QuestionEventError::State(error.into()))?;
        drop(store);
        self.question_inputs.request();
        view.input.changed.notify_one();
        Ok(result)
    }
}
