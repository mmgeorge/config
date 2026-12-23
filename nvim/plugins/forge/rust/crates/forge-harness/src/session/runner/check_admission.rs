//! Admit tool, task, and automatic check work during the driver's effect phase.

use super::*;

impl Session {
    /// Start, advance, and apply automatic check work under the current resource gates.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn automatic_checks_advance(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        waiting_for_state: &mut bool,
    ) {
        let RunnerContext {
            session_state,
            session_id,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let RunnerState {
            staged_turn,
            command_messages,
            deferred_publications,
            pending_automatic_checks,
            automatic_checks,
            automatic_action,
            automatic_publication,
            automatic_repair,
            ..
        } = state;
        if let Some(runtime) = state.foreground.as_mut()
            && let TurnTransaction::Finalizing { admission, .. } = &mut runtime.transaction
            && let Some(checks) = admission.completion_checks.take()
        {
            pending_automatic_checks.push_back(checks);
        }
        // Advance automatic work only after caller-command admission and under the same resource gates.
        // A Ready outcome is a finished run still publishing its updates, so closing tool
        // admission leaves it to complete below rather than reporting the run as interrupted.
        if admission.cancel_automatic_checks
            && !matches!(
                automatic_action,
                Some(crate::session::state::OwnedCheckProgress::Ready(_))
            )
        {
            if let Some(checks) = automatic_checks.as_mut() {
                let _ = checks.cancel();
            }
            *automatic_action = None;
        }
        let automatic_available = admission.run_automatic_checks;
        if admission.start_approval_timeout
            && let Some(revision) = self.pending_approval_timeout.take()
        {
            // The continuation is root work like any other turn, so it holds the root execution
            // permit from staging through settlement. Without it, queued input would see an idle
            // owner and start a second foreground delivery that collects the continuation.
            let staged = match services.execution.clone().try_acquire_owned() {
                Ok(execution) => match session_state.try_lock() {
                    Ok(mut session_state) => match session_state.approval_timeout_ready(revision) {
                        Ok(true) => {
                            let (sink, updates) = crate::session::state::publication::channel();
                            Some(
                                session_state
                                    .with_publication_sink(&sink, |session_state| {
                                        session_state.begin_approval_timeout_dispatch(sink.clone())
                                    })
                                    .map(|(transaction, delivery)| {
                                        (transaction, delivery, updates, execution)
                                    }),
                            )
                        }
                        Ok(false) => None,
                        Err(error) => Some(Err(error)),
                    },
                    Err(_) => {
                        self.pending_approval_timeout = Some(revision);
                        *waiting_for_state = true;
                        None
                    }
                },
                // Root input holds the permit; the continuation waits for it to settle, and a
                // turn that input starts first carries the timeout feedback itself.
                Err(_) => {
                    self.pending_approval_timeout = Some(revision);
                    None
                }
            };
            if let Some(staged) = staged
                && let Ok((transaction, delivery, updates, execution)) = staged
            {
                publish_updates(
                    deferred_publications,
                    &mut self.inbox.commands,
                    delivery.into_updates(),
                    command_messages.as_ref(),
                    env.context(step),
                )
                .await;
                if let Some(transaction) = transaction {
                    *staged_turn = Some(QueuedTurn {
                        id: uuid::Uuid::new_v4(),
                        transaction,
                        messages: command_messages.clone(),
                        completion: ForegroundCompletion::Retained {
                            publications: services.publications.clone(),
                            messages: command_messages.clone(),
                        },
                        updates: Some(updates),
                        execution,
                    });
                }
            }
        }
        if automatic_checks.is_none()
            && automatic_publication.is_none()
            && automatic_available
            && staged_turn.is_none()
            && let Some(request) = pending_automatic_checks.pop_front()
        {
            match session_state.try_lock() {
                Ok(mut session_state) => {
                    let (sink, updates) = crate::session::state::publication::channel();
                    if let Ok(checks) = crate::session::state::OwnedCheckCompletion::start(
                        &mut session_state,
                        request,
                        sink.clone(),
                    ) {
                        *automatic_checks = Some(checks);
                        *automatic_publication = Some(AutomaticPublication::Open {
                            sink,
                            stream: updates,
                        });
                    }
                }
                Err(_) => {
                    pending_automatic_checks.push_front(request);
                    *waiting_for_state = true;
                }
            }
        }
        if automatic_action.is_none()
            && automatic_repair.is_none()
            && let Some(checks) = automatic_checks.as_mut()
        {
            match checks.advance(session_id) {
                Ok(crate::session::state::OwnedCheckProgress::Pending) => {}
                Ok(crate::session::state::OwnedCheckProgress::Finished) => {
                    *automatic_checks = None;
                    services.input.changed.notify_one();
                    *automatic_publication = automatic_publication
                        .take()
                        .map(AutomaticPublication::close);
                }
                Ok(action) => *automatic_action = Some(action),
                Err(error) => {
                    checks.fail(error);
                    let _ = checks.cancel();
                }
            }
        }
        if matches!(
            automatic_action,
            Some(crate::session::state::OwnedCheckProgress::Ready(_))
        ) {
            let Some(crate::session::state::OwnedCheckProgress::Ready(mut outcome)) =
                automatic_action.take()
            else {
                unreachable!("ready automatic outcome remains retained until publication")
            };
            let mut drained = true;
            if let Some(updates) = automatic_publication
                .as_mut()
                .map(AutomaticPublication::stream)
            {
                let mut retained = Vec::new();
                for index in 0..OWNER_INTAKE_BUDGET {
                    match updates.try_recv() {
                        Ok(update) => {
                            retained.push(update);
                            if index + 1 == OWNER_INTAKE_BUDGET {
                                drained = false;
                            }
                        }
                        Err(_) => break,
                    }
                }
                publish_updates(
                    deferred_publications,
                    &mut self.inbox.commands,
                    retained,
                    command_messages.as_ref(),
                    env.context(step),
                )
                .await;
            }
            if drained {
                let events = std::mem::take(&mut outcome.events);
                let retained = services.publications.publish_batch(events);
                if let Some(checks) = automatic_checks.as_mut() {
                    match retained {
                        Ok(()) => checks.complete(outcome),
                        Err(error) => checks.fail(error.into()),
                    }
                }
                *automatic_checks = None;
                services.input.changed.notify_one();
                *automatic_publication = automatic_publication
                    .take()
                    .map(AutomaticPublication::close);
            } else {
                *automatic_action = Some(crate::session::state::OwnedCheckProgress::Ready(outcome));
            }
        }
        if automatic_available && let Some(action) = automatic_action.take() {
            match action {
                crate::session::state::OwnedCheckProgress::Revalidate => {
                    if let Some(checks) = automatic_checks.as_mut() {
                        match session_state.try_lock() {
                            Ok(mut session_state) => {
                                if let Err(error) = checks.revalidate(&mut session_state) {
                                    checks.fail(error);
                                    let _ = checks.cancel();
                                }
                            }
                            Err(_) => {
                                *automatic_action =
                                    Some(crate::session::state::OwnedCheckProgress::Revalidate);
                                *waiting_for_state = true;
                            }
                        }
                    }
                }
                crate::session::state::OwnedCheckProgress::Repair {
                    prompt,
                    change_owner,
                } => match services.execution.clone().try_acquire_owned() {
                    Ok(execution) => match session_state.try_lock() {
                        Ok(mut session_state) => {
                            let sink = automatic_publication
                                .as_ref()
                                .and_then(AutomaticPublication::sink)
                                .expect("repair retains its open publication stream")
                                .clone();
                            match session_state.begin_check_repair(0, prompt, change_owner, sink) {
                                Ok(transaction) => {
                                    let (completion, response) = oneshot::channel();
                                    *staged_turn = Some(QueuedTurn {
                                        id: uuid::Uuid::new_v4(),
                                        transaction,
                                        messages: command_messages.clone(),
                                        completion: ForegroundCompletion::Caller(completion),
                                        updates: None,
                                        execution,
                                    });
                                    *automatic_repair = Some(response);
                                }
                                Err(error) => {
                                    if let Some(checks) = automatic_checks.as_mut() {
                                        checks.fail(error);
                                        let _ = checks.cancel();
                                    }
                                }
                            }
                        }
                        Err(_) => {
                            *automatic_action =
                                Some(crate::session::state::OwnedCheckProgress::Repair {
                                    prompt,
                                    change_owner,
                                });
                            *waiting_for_state = true;
                        }
                    },
                    Err(_) => {
                        *automatic_action =
                            Some(crate::session::state::OwnedCheckProgress::Repair {
                                prompt,
                                change_owner,
                            })
                    }
                },
                action @ crate::session::state::OwnedCheckProgress::Ready(_) => {
                    *automatic_action = Some(action)
                }
                crate::session::state::OwnedCheckProgress::Pending
                | crate::session::state::OwnedCheckProgress::Finished => {}
            }
        }
    }

    /// Admit task verification and tool checks.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn checks_admit(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        waiting_for_state: &mut bool,
    ) {
        let RunnerContext {
            session_state,
            session_id,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let RunnerState {
            foreground,
            command_messages,
            check_runs,
            check_scope,
            pending_check_tools,
            tool_check_sink,
            ..
        } = state;
        // Revalidate tool candidates after this update's command has closed any collection gate.
        if let Some(request) = pending_check_tools.pop_front() {
            if !admission.open_check_tools {
                request.reject(crate::session::checks::owner::CheckOwnerFailure::Unavailable);
            } else {
                match session_state.try_lock() {
                    Ok(mut session_state) => {
                        match session_state.owner_control_view() {
                            Ok(view) => {
                                // The check request and the provider's turn observation travel on
                                // separate channels, so a fast tool call can precede the observed
                                // turn. The foreground transaction's dispatched scope remains
                                // authoritative until that observation is drained. A finalizing
                                // turn has already returned from the provider, so no live tool
                                // call can still await this check; its scope is stale.
                                let dispatched = foreground
                                    .as_ref()
                                    .filter(|runtime| {
                                        !matches!(
                                            runtime.transaction,
                                            TurnTransaction::Finalizing { .. }
                                        )
                                    })
                                    .and_then(|runtime| {
                                        runtime.transaction.invocation_scope().ok().flatten()
                                    });
                                let current = dispatched.as_ref() == Some(request.scope())
                                    || view.steering_scope.as_ref() == Some(request.scope());
                                let published = view.events.into_iter().try_for_each(|event| {
                                    retain_publication(
                                        event,
                                        command_messages.as_ref(),
                                        services,
                                        session_id,
                                        step,
                                    )
                                });
                                if published.is_err() {
                                    self.execution_fail(services);
                                    request
                                    .reject(crate::session::checks::owner::CheckOwnerFailure::Unavailable);
                                } else if current {
                                    if check_scope.as_ref() != Some(request.scope())
                                        && let Some(prior) =
                                            check_scope.replace(request.scope().clone())
                                    {
                                        let _ = check_runs.retire_scope(&prior);
                                    }
                                    let _ = check_runs.accept(request);
                                } else {
                                    request.reject(crate::session::checks::owner::CheckOwnerFailure::StaleScope);
                                }
                            }
                            Err(error) => {
                                request.reject(
                                    crate::session::checks::owner::CheckOwnerFailure::Worker(error),
                                );
                            }
                        }
                    }
                    Err(_) => {
                        pending_check_tools.push_front(request);
                        *waiting_for_state = true;
                    }
                }
            }
        }
        if closed {
            let _ = check_runs.cancel_all();
        }
        check_runs.advance_queue(admission.open_check_tools);
        let _ = check_runs.publish_queue(tool_check_sink);
    }
}
