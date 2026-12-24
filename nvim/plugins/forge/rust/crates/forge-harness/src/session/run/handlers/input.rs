//! Apply input wakes for the session loop.

use super::super::*;

impl SessionLoop {
    /// Apply one prompt or steering result.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn handle_input_result(
        &mut self,
        env: &SessionContext,
        step: u64,
        foreground_status: &TurnStatus,
        wake: (InputSendTarget, InputSendEvent),
    ) -> WakeEnd {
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
            foreground_status.clone(),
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
                publish_input_events(events, services, session_id, &input, step);
                publish_updates(
                    &mut self.deferred_publications,
                    &mut self.queue.commands,
                    updates,
                    &env.services,
                    step,
                )
                .await;
                if let Some(changed) = changed {
                    publish_input_update(&changed, services, session_id, step);
                }
                self.inputs.restore(target, run);
            }
            Ok(InputSendProgress::Foreground(start)) => {
                if let Some(ActiveCommand::Task(run)) = self.command.as_mut()
                    && let Some(receipt) = start.receipt
                {
                    run.input_foreground(&input, start.id, receipt);
                }
                publish_updates(
                    &mut self.deferred_publications,
                    &mut self.queue.commands,
                    start.committed,
                    &env.services,
                    step,
                )
                .await;
                if let Some(changed) = start.input {
                    publish_input_update(&changed, services, session_id, step);
                }
                self.staged_turn = Some(QueuedTurn {
                    id: start.id,
                    transaction: start.transaction,
                    reply: TurnReply::Caller(start.reply),
                    updates: Some(start.updates),
                    provider_permit: start.provider_permit,
                });
                self.inputs.restore(target, run);
            }
            Ok(InputSendProgress::Finished {
                events,
                input: changed,
                reply,
            }) => {
                if let Some(ActiveCommand::Task(task)) = self.command.as_mut() {
                    task.input_ended(&input);
                }
                drop(run);
                if let Some(reply) = reply {
                    self.tasks.reply_jobs
                        .spawn(reply.forward(services.publications.clone()));
                }
                publish_input_events(events, services, session_id, &input, step);
                if let Some(changed) = changed {
                    publish_input_update(&changed, services, session_id, step);
                }
                // A turn that failed before it started settles its input here, after the status
                // last predicted that input's turn as `Working`.
                super::super::refresh_idle_status(
                    &mut *live.lock().await,
                    services,
                    session_id,
                    step,
                    input.id.as_str(),
                );
                services.observer.input.changed.notify_one();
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
                publish_input_events(
                    vec![
                        forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            crate::session::notification::ProviderDiagnostic {
                                code: Some(error.code()),
                                text: &format!("Input failed: {}", error.diagnostic()),
                                data: None,
                            },
                        )
                        .expect("provider diagnostic is serializable"),
                    ],
                    services,
                    session_id,
                    &input,
                    step,
                );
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
                            self.fail_session(services);
                        }
                        (None, Some(failure))
                    }
                };
                if safe {
                    drop(run);
                    services.observer.input.changed.notify_one();
                } else {
                    let mut work = run.retain(error, submission_error);
                    publish_input_events(
                        std::mem::take(&mut work.terminal_events),
                        services,
                        session_id,
                        &work.input,
                        step,
                    );
                    if let Some(reply) = work.reply.take() {
                        self.tasks.reply_jobs.spawn(
                            reply
                                .forward(services.publications.clone()),
                        );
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
                    publish_input_update(&changed, services, session_id, step);
                }
            }
        }
        WakeEnd::Finished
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
                    publish_input_update(
                        &update,
                        services,
                        session_id,
                        step,
                    );
                    // Acceptance of task input acknowledged the task entry or
                    // continuation; a held native turn may not settle for a long
                    // time, so clients must see the accepted task state now.
                    if carries_task_input {
                        publish_task_snapshot(env, step).await;
                    }
                }
            }
            Err(error) => {
                tracing::error!(session_id, step, %error, "input receipt acceptance failed");
                self.inputs.submissions.suspend_watch(&submission);
                if error.blocks_provider_work() {
                    self.fail_session(services);
                }
            }
        }
        WakeEnd::Finished
    }
}
