//! Admit approval timeout continuations and tool checks during the driver's effect phase.

use super::*;

impl Session {
    /// Stage an eligible approval timeout continuation.
    pub(super) async fn approval_timeout_advance(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        waiting_for_state: &mut bool,
    ) {
        let RunnerContext {
            session_state,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let RunnerState {
            staged_turn,
            command_messages,
            deferred_publications,
            ..
        } = state;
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
