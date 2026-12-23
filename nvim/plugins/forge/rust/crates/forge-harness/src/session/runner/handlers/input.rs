//! Apply input wakes for the exchange driver loop.

use super::super::*;

impl Session {
    /// Apply one input delivery or steering fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::runner) async fn input_delivery_wake(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        foreground_status: &TurnStatus,
        closed: &mut bool,
        wake: (InputDeliveryTarget, InputDeliveryEvent),
    ) -> WakeEnd {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        let RunnerState {
            pending,
            command,
            deferred_publications,
            tasks:
                RunningTasks {
                    internal_completions,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        let (target, event) = wake;
        let mut run = self.inputs.take(&target);
        let input = run.input.clone();
        let output = run.messages.clone();
        let progress = run.update(
            event,
            foreground_status.clone(),
            &mut *broker.lock().await,
            services,
            &mut self.inputs.pending,
            crate::session::input_delivery::InputEffectAdmission {
                owner_closed: *closed || self.inbox.receiver.is_closed(),
                can_commit: !self.inbox.commands.storage_unavailable(),
            },
        );
        match progress {
            Ok(InputDeliveryProgress::Waiting {
                events,
                updates,
                input: changed,
            }) => {
                publish_input_events(events, output.as_ref(), services, session_id, &input, step);
                publish_updates(
                    deferred_publications,
                    &mut self.inbox.commands,
                    updates,
                    output.as_ref(),
                    env.context(step),
                )
                .await;
                if let Some(changed) = changed {
                    publish_input_observation(changed, output.as_ref(), services, session_id, step);
                }
                self.inputs.restore(target, run);
            }
            Ok(InputDeliveryProgress::Foreground(start)) => {
                if let Some(ActiveCommand::Task(run)) = command.as_mut()
                    && let InputForegroundSource::Input(receipt) = &start.source
                    && run.input_foreground(&input, start.id, receipt.clone())
                {}
                publish_updates(
                    deferred_publications,
                    &mut self.inbox.commands,
                    start.committed,
                    output.as_ref(),
                    env.context(step),
                )
                .await;
                if let Some(changed) = start.input {
                    publish_input_observation(changed, output.as_ref(), services, session_id, step);
                }
                pending.push_back(QueuedTurn {
                    id: start.id,
                    transaction: start.transaction,
                    messages: output,
                    initial: None,
                    completion: ForegroundCompletion::Caller(start.completion),
                    updates: Some(start.updates),
                    execution: start.execution,
                });
                self.inputs.restore(target, run);
            }
            Ok(InputDeliveryProgress::Finished {
                events,
                input: changed,
                completion,
            }) => {
                if let Some(ActiveCommand::Task(task)) = command.as_mut() {
                    task.input_ended(&input);
                }
                drop(run);
                if let Some(completion) = completion {
                    internal_completions
                        .spawn(completion.forward(services.publications.clone(), output.clone()));
                }
                publish_input_events(events, output.as_ref(), services, session_id, &input, step);
                if let Some(changed) = changed {
                    publish_input_observation(changed, output.as_ref(), services, session_id, step);
                }
                // A turn that failed before it started settles its input here, after the status
                // last predicted that input's turn as `Working`.
                super::super::refresh_idle_status(
                    &mut *broker.lock().await,
                    services,
                    session_id,
                    step,
                    input.id.as_str(),
                );
                services.input.changed.notify_one();
            }
            Err(error) => {
                if let Some(ActiveCommand::Task(task)) = command.as_mut() {
                    task.input_ended(&input);
                }
                let safe = matches!(
                    &error,
                    OperationFailure::Validation(_)
                        | OperationFailure::Transition(TransitionFailure::Rejected(_))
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
                                text: &format!("Input delivery failed: {}", error.diagnostic()),
                                data: None,
                            },
                        )
                        .expect("provider diagnostic is serializable"),
                    ],
                    output.as_ref(),
                    services,
                    session_id,
                    &input,
                    step,
                );
                if !safe {
                    self.execution_stop_begin(services);
                }
                let receipt = if matches!(&error, OperationFailure::StorageUncommitted)
                    || self.inbox.commands.storage_unavailable()
                {
                    Ok(None)
                } else {
                    let direct_unregistered =
                        self.inputs.pending.registered_input(&input).is_none();
                    self.inputs
                        .pending
                        .fail(input.clone(), error.diagnostic(), services)
                        .and_then(|update| {
                            if direct_unregistered {
                                run.fail_direct_source(services)?;
                            }
                            Ok(update)
                        })
                };
                let (changed, receipt_failure) = match receipt {
                    Ok(changed) => (changed, None),
                    Err(failure) => {
                        tracing::error!(session_id, step, %failure, "input receipt failed");
                        if safe && failure.fences_execution() {
                            self.execution_fail(services);
                        }
                        (None, Some(failure))
                    }
                };
                if safe {
                    drop(run);
                    services.input.changed.notify_one();
                } else {
                    let mut work = run.retain(error, receipt_failure);
                    publish_input_events(
                        std::mem::take(&mut work.terminal_events),
                        work.messages.as_ref(),
                        services,
                        session_id,
                        &work.input,
                        step,
                    );
                    if let Some(completion) = work.completion.take() {
                        internal_completions.spawn(
                            completion
                                .forward(services.publications.clone(), work.messages.clone()),
                        );
                    }
                    let recovery = services.stop_resources();
                    input_cleanup.spawn(async move {
                        let outcome =
                            std::panic::AssertUnwindSafe(work.retained.collect(&recovery))
                                .catch_unwind()
                                .await
                                .unwrap_or(Err(
                                    crate::session::provider::ProviderError::MutationUnconfirmed,
                                ));
                        CollectedInput {
                            work,
                            phase: InputCleanupPhase::Native(outcome),
                        }
                    });
                }
                if let Some(changed) = changed {
                    publish_input_observation(changed, output.as_ref(), services, session_id, step);
                }
            }
        }
        WakeEnd::Finished
    }

    /// Apply one native input receipt fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::runner) async fn input_receipt_wake(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        wake: InputReceiptWake,
    ) -> WakeEnd {
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let RunnerState {
            command_messages, ..
        } = state;
        let submission = match wake {
            InputReceiptWake::Evidence(id) => id,
            InputReceiptWake::Unavailable(id) => {
                self.inputs.pending.suspend_observation(&id);
                tracing::warn!(
                    session_id,
                    step,
                    "input receipt observation ended without new evidence"
                );
                return WakeEnd::RestartStep;
            }
        };
        let carries_task_input = self.inputs.pending.carries_task_input(&submission);
        match self.inputs.pending.apply(
            InputOutcome::Acceptance {
                submission: submission.clone(),
            },
            services,
        ) {
            Ok(update) => {
                if let Some(update) = update {
                    publish_input_observation(
                        update,
                        command_messages.as_ref(),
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
                self.inputs.pending.suspend_observation(&submission);
                if error.fences_execution() {
                    self.execution_fail(services);
                }
            }
        }
        WakeEnd::Finished
    }
}
