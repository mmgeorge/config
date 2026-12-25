//! Apply input wakes for the session loop.

use super::super::editor_updates::{refresh_idle_status, send_task_state, send_updates};
use super::super::*;
use crate::session::{
    command_records::{CommandRecordError, CommandState, input_outcome},
    input::InputKind,
    input_command::{AttachmentAvailability, InputCommandError, InputCommandRun, apply_input},
};

impl SessionLoop {
    /// Apply the input change and send its result.
    pub(in crate::session::run) async fn finish_input(
        &mut self,
        run: InputCommandRun,
        prepared: AttachmentAvailability,
        env: &SessionContext,
        step: u64,
    ) {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        if self.queue.commands.storage_unavailable() {
            let mut command = run.command;
            command.fail_waiters(ExecuteCommandError::OutcomeUncommitted);
            return;
        }
        if let Err(error) = self.inputs.submissions.record_acceptance(services) {
            services.provider_slot.close();
            self.queue.commands.fail_unrecorded(
                run.command,
                CommandRecordError::InputFailure(Box::new(error)),
                session,
                step,
            );
            return;
        }
        match apply_input(&run, &prepared, &services.view) {
            Ok(update) => {
                if update.error.is_none()
                    || update.error_code
                        == Some(crate::session::input::InputRejectedError::MissingContent)
                {
                    for warning in prepared.warnings {
                        let _ = services.editor.send(
                            forge_protocol::message::SessionEvent::new(
                                session.into(),
                                forge_protocol::contract::SessionEventName::ProviderEvent,
                                crate::session::event::ProviderDiagnostic {
                                    code: None,
                                    text: &warning,
                                    data: Some(crate::session::event::Severity::Warning),
                                },
                            )
                            .expect("provider diagnostic is serializable"),
                        );
                    }
                }
                if run.command.request.command.submission().is_some_and(|message| {
                    matches!(message.kind, InputKind::Clarification { .. })
                }) {
                    self.question_inputs.request();
                    let _ = crate::session::question_input::refresh_question_rows(&services.view);
                }
                if let Err(error) = services.editor.send_input_update(&update) {
                    tracing::warn!(session, step, %error, "could not send input queue change");
                }
                // Changing the queue can also change which prompt the idle status shows next.
                refresh_idle_status(
                    &mut *live.lock().await,
                    services,
                    session,
                    step,
                    run.command.request.id.as_str(),
                );
                services.view.input.changed.notify_one();
                match self
                    .queue
                    .commands
                    .record(&run.command.request.id)
                {
                    Some(record) if matches!(record.state, CommandState::Finished { .. }) => {
                        self.queue.commands.complete(run.command, record, session, step);
                    }
                    _ => {
                        let Command::Input { action, .. } =
                            &run.command.request.command
                        else {
                            unreachable!("input changes require an input command");
                        };
                        let outcome = input_outcome(action, &update);
                        self.queue
                            .commands
                            .finish(run.command, outcome, session, step);
                    }
                }
            }
            Err(InputCommandError::Rejected(error)) => {
                self.queue
                    .commands
                    .finish(run.command, Err(error), session, step)
            }
            Err(error) => {
                self.queue.commands.fail_unrecorded(
                    run.command,
                    CommandRecordError::InputFailure(Box::new(error)),
                    session,
                    step,
                );
            }
        }
    }

    /// Apply one prompt or steering result.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn handle_input_result(
        &mut self,
        env: &SessionContext,
        step: u64,
        input_status: &TurnStatus,
        wake: (InputSendTarget, InputSendEvent),
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let (target, event) = wake;
        let mut run = self.inputs.take(&target);
        let input = run.input.clone();
        let progress = run.update(
            event,
            input_status.clone(),
            &mut *live.lock().await,
            services,
            &mut self.inputs.submissions,
            crate::session::input::send::InputPermissions {
                session_closing: self.queue.receiver.is_closed(),
                storage_available: !self.queue.commands.storage_unavailable(),
            },
        );
        match progress {
            Ok(InputSendProgress::Waiting {
                events,
                updates,
                input: changed,
            }) => {
                if let Err(error) = services.editor.send_batch(events) {
                    tracing::warn!(session_id, step, revision = input.revision, %error, "could not send input events");
                }
                send_updates(
                    &mut self.queue.commands,
                    updates,
                    &env.services,
                    step,
                )
                .await;
                if let Some(changed) = changed {
                    if let Err(error) = services.editor.send_input_update(&changed) {
                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                    }
                }
                self.inputs.restore(target, run);
            }
            Ok(InputSendProgress::Prompt(start)) => {
                if let Some(ActiveCommand::Task(run)) = self.command.as_mut()
                    && let Some(receipt) = start.receipt
                {
                    run.prompt_request(&input, start.id, receipt);
                }
                send_updates(
                    &mut self.queue.commands,
                    start.committed,
                    &env.services,
                    step,
                )
                .await;
                if let Some(changed) = start.input {
                    if let Err(error) = services.editor.send_input_update(&changed) {
                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                    }
                }
                self.queued_input = Some(ScheduledInput::new(
                    start.id, start.request, Some(start.reply), start.updates, start.provider_permit,
                ));
                self.inputs.restore(target, run);
            }
            Ok(InputSendProgress::Finished {
                events,
                input: changed,
            }) => {
                if let Some(ActiveCommand::Task(task)) = self.command.as_mut() {
                    task.input_ended(&input);
                }
                drop(run);

                if let Err(error) = services.editor.send_batch(events) {
                    tracing::warn!(session_id, step, revision = input.revision, %error, "could not send input events");
                }
                if let Some(changed) = changed {
                    if let Err(error) = services.editor.send_input_update(&changed) {
                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                    }
                }
                // A turn that failed before it started settles its input here, after the status
                // last predicted that input's turn as `Working`.
                refresh_idle_status(
                    &mut *live.lock().await,
                    services,
                    session_id,
                    step,
                    input.id.as_str(),
                );
                services.view.input.changed.notify_one();
            }
            Err(error) => {
                if let Some(ActiveCommand::Task(task)) = self.command.as_mut() {
                    task.input_ended(&input);
                }
                let safe = matches!(
                    &error,
                    OperationError::Validation(_)
                        | OperationError::Stop(StopError::Rejected(_))
                );
                // The record above keeps only metadata, and the published text names a code.
                // The cause itself goes to the local log.
                let diagnostic = forge_protocol::message::SessionEvent::new(
                    session_id.clone(),
                    forge_protocol::contract::SessionEventName::ProviderEvent,
                    crate::session::event::ProviderDiagnostic {
                        code: Some(error.code()),
                        text: &format!("Input failed: {}", error.diagnostic()),
                        data: None,
                    },
                )
                .expect("provider diagnostic is serializable");
                if let Err(send_error) = services.editor.send(diagnostic) {
                    tracing::warn!(session_id, step, revision = input.revision, %send_error, "could not send input failure");
                }
                if !safe {
                    self.begin_stop(services);
                }
                let receipt = if matches!(&error, OperationError::StorageUncommitted)
                    || self.queue.commands.storage_unavailable()
                {
                    Ok(None)
                } else {
                    run.record_failure(error.diagnostic(), &mut self.inputs.submissions, services)
                };
                let (changed, submission_error) = match receipt {
                    Ok(changed) => (changed, None),
                    Err(failure) => {
                        tracing::error!(session_id, step, %failure, "input receipt failed");
                        if safe && failure.blocks_provider_work() {
                            self.fail_session(services, SESSION_FAILED);
                        }
                        (None, Some(failure))
                    }
                };
                if safe {
                    drop(run);
                    services.view.input.changed.notify_one();
                } else {
                    let mut work = run.retain(error, submission_error);
                    if let Err(error) = services.editor.send_batch(std::mem::take(&mut work.terminal_events)) {
                        tracing::warn!(session_id, step, revision = work.input.revision, %error, "could not send input events");
                    }

                    let recovery = services.stop_resources();
                    self.tasks.input_stops.spawn(async move {
                        let outcome =
                            std::panic::AssertUnwindSafe(work.retained.collect(&recovery))
                                .catch_unwind()
                                .await
                                .unwrap_or(Err(
                                    crate::session::provider::ProviderError::MutationUnconfirmed,
                                ));
                        CollectedInput {
                            work,
                            update: StopUpdate::Native(outcome),
                        }
                    });
                }
                if let Some(changed) = changed {
                    if let Err(error) = services.editor.send_input_update(&changed) {
                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                    }
                }
            }
        }
    }

    /// Apply a change in provider acceptance.
    pub(in crate::session::run) async fn submission_update(
        &mut self,
        env: &SessionContext,
        step: u64,
        update: SubmissionUpdate,
    ) -> WakeEnd {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let submission = match update {
            SubmissionUpdate::Evidence(id) => id,
            SubmissionUpdate::Unavailable(id) => {
                self.inputs.submissions.suspend_watch(&id);
                tracing::warn!(
                    session_id,
                    step,
                    "input receipt observation ended without new evidence"
                );
                return WakeEnd::RestartStep;
            }
        };
        let carries_task_input = self.inputs.submissions.carries_task_input(&submission);
        match self.inputs.submissions.apply(&submission, InputOutcome::Acceptance, services) {
            Ok(update) => {
                if let Some(update) = update {
                    if let Err(error) = services.editor.send_input_update(&update) {
                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                    }
                    // Acceptance of task input acknowledged the task entry or
                    // continuation; a held native turn may not settle for a long
                    // time, so clients must see the accepted task state now.
                    if carries_task_input {
                        send_task_state(&env.live, services, None, step).await;
                    }
                }
            }
            Err(error) => {
                tracing::error!(session_id, step, %error, "input receipt acceptance failed");
                self.inputs.submissions.suspend_watch(&submission);
                if error.blocks_provider_work() {
                    self.fail_session(services, SESSION_FAILED);
                }
            }
        }
        WakeEnd::Finished
    }
}
