//! Apply an explicit Stop or task Pause in the session loop.

use std::sync::Arc;

use super::{
    ForegroundRetirement, ProviderState, SessionContext, SessionLoop, collect_failed_foreground,
    publish_activity, publish_control, staged_turn_reject, stop_collect_spawn,
};
use crate::error::{HarnessError, Result};
use crate::session::{
    ForegroundTurn, Session, SessionServices,
    active_command::ActiveCommand,
    command::{
        CancellationOutcome, CancelledInputPolicy, Command, CommandError, CommandId, CommandOutcome,
        CommandRequest, StopForeground, TaskCommand, TaskCommandError,
    },
    command_queue::QueuedCommand,
    failure::OperationError,
    input::{InputMatch, InputUpdate, SessionInputQueue},
    provider::{InvocationScope, ThreadIdentity},
    tasks::TaskStatus,
    exchange_stop::StopError,
};
use forge_protocol::{contract::SessionEventName, message::SessionEvent};

/// Track which work must be cleaned up even if recording Stop fails.
#[derive(Default)]
struct StopCleanup {
    stops_work: bool,
    collect_provider: bool,
    background_scope: Option<Box<InvocationScope>>,
}

struct StopReply {
    outcome: CommandOutcome,
    events: Vec<SessionEvent>,
    input: Vec<InputUpdate>,
    discard_earlier_prompts: bool,
}

impl StopReply {
    fn stopped(events: Vec<SessionEvent>, input: InputUpdate) -> Self {
        Self {
            outcome: CommandOutcome::Cancelled(CancellationOutcome::Stopped),
            events,
            input: vec![input],
            discard_earlier_prompts: false,
        }
    }
}

impl SessionLoop {
    /// Reject a Stop captured for a different foreground or invocation.
    pub(super) fn stop_target_matches(
        &self,
        queued: &QueuedCommand,
        services: &SessionServices,
    ) -> bool {
        let Command::CancelExchange(request) = &queued.request.command else {
            return true;
        };
        let foreground = self.foreground.as_ref();
        // Between collection and a steering send, Stop can still target the held handoff.
        if foreground.is_none()
            && request.steering.is_empty()
            && let StopForeground::Exact(id) = request.foreground
            && matches!(&self.command, Some(ActiveCommand::NativeCommand(run)) if run.steering_foreground() == Some(id))
        {
            return true;
        }
        if !request.foreground.admits(
            foreground.map(|turn| turn.id),
            &services.observer,
        ) {
            return false;
        }
        if foreground.is_none()
            && matches!(&request.foreground, StopForeground::Checks { .. } | StopForeground::Idle { .. })
        {
            return true;
        }
        queued.stop_target.as_ref().is_none_or(|target| {
            foreground.is_some_and(|turn| {
                turn.id == target.foreground
                    && target.invocation.as_ref().is_none_or(|scope| {
                        turn.transaction.invocation_scope().ok().flatten().as_ref() == Some(scope)
                    })
            })
        })
    }

    /// Record Stop before replying, and let native cleanup run independently.
    pub(super) async fn stop(&mut self, env: &SessionContext, queued: QueuedCommand, step: u64) {
        let SessionContext { live, services, session_id } = env;
        let provider = live.lock().await.provider_handle();
        let thread = ThreadIdentity::root(session_id);
        let opening = provider.opening_pending(&thread).await;

        let mut live = live.lock().await;
        let mut cleanup = StopCleanup::default();
        let result = self.apply_stop(&mut live, services, &queued.request, opening, &mut cleanup);
        let retirement = cleanup.collect_provider.then(|| ForegroundRetirement::Stop {
            background_interrupt: cleanup.background_scope,
            engine: live.provider_threads().existing_thread(thread.session_id()),
            provider,
            settlement: live.turn_settlement.pending().cloned(),
            services: Arc::clone(services),
        });
        drop(live);

        if cleanup.stops_work {
            self.retire_provider(services);
        }
        if let Some(retirement) = retirement {
            self.collect_stopped_turn(env, retirement);
        }
        let check_cleanup = if cleanup.stops_work {
            self.cancel_stopped_work(env, step);
            self.stop_checks(session_id)
        } else {
            None
        };

        let mut reply = match result {
            Ok(reply) => reply,
            Err(error) => {
                publish_control(
                    check_cleanup.into_iter().collect(),
                    None,
                    services,
                    step,
                    &queued.request.id,
                );
                self.reject_stop(env, queued, step, error);
                return;
            }
        };
        if reply.discard_earlier_prompts {
            self.queue.commands.discard_before_stop(
                &queued,
                &services.observer.input,
                session_id,
                step,
            );
        }
        reply.events.extend(check_cleanup);
        publish_control(reply.events, &reply.input, services, step, &queued.request.id);
        if cleanup.stops_work {
            services.publications.expedite_document();
            publish_activity(crate::session::ActivityPhase::Idle, None, None, services);
        }
        self.queue.commands.finish(queued, Ok(reply.outcome), session_id, step);
    }

    fn apply_stop(
        &self,
        live: &mut Session,
        services: &SessionServices,
        command: &CommandRequest,
        opening: bool,
        cleanup: &mut StopCleanup,
    ) -> Result<StopReply> {
        let (restore, pause) = match &command.command {
            Command::CancelExchange(request) => (
                request.input == CancelledInputPolicy::RestoreIfUnconsumed && request.steering.is_empty(),
                None,
            ),
            Command::Task(command @ TaskCommand::Pause(_)) => (false, Some(command)),
            _ => unreachable!("only explicit stop and task pause reach this boundary"),
        };
        let provider_work = self.foreground.is_some()
            || self.inputs.prompt.is_some()
            || !self.inputs.steering.is_empty()
            || opening;
        let active = provider_work
            || self.staged_turn.is_some()
            || !self.check_runs.is_empty()
            || !self.pending_checks.is_empty()
            || self.check_runs.queued_count() > 0
            || !self.question_tools.is_empty()
            || !self.question_waits.is_idle()
            || self.pending_approval_timeout.is_some()
            || self.command.as_ref().is_some_and(ActiveCommand::can_stop);

        let foreground = self.foreground.as_ref().map(|turn| &turn.transaction);
        cleanup.background_scope = match foreground {
            Some(turn) => turn.exchange()
                .and_then(crate::session::Exchange::background_interrupt_scope)
                .cloned(),
            None => live.background_interrupt_scope()?,
        }.map(Box::new);
        let provider_work = provider_work || cleanup.background_scope.is_some();

        let task = services.tasks.current();
        if let Some(pause) = pause {
            let task = task.as_ref().map_err(|error| HarnessError::Rejected(format!("{error:#}")))?;
            pause.validate_target(task.as_ref())?;
        }
        let task_status = task.as_ref().ok().and_then(Option::as_ref).map(|task| task.status());
        let can_stop = pause.is_none() || task_status.is_some_and(|status| !status.terminal());
        let task_has_work = task_status.is_some_and(TaskStatus::can_request_turn);
        cleanup.stops_work = can_stop
            && self.provider_state == ProviderState::Ready
            && (active || provider_work || task_has_work || live.exchange_awaiting_checks()?.is_some());
        if cleanup.stops_work && provider_work {
            // Ask the provider to interrupt. Keep its process unless interrupt fails or times out.
            services.cancellation.request();
            cleanup.collect_provider = true;
        }
        let task = task?;
        let id = command.id.as_str();
        let queue = &services.observer.input;

        if !cleanup.stops_work && pause.is_none()
            && let Some(reply) = self.stop_after_steering(live, queue, id)?
        {
            return Ok(reply);
        }
        let mut input = Vec::new();
        let mut restored_input = None;
        if restore && self.provider_state == ProviderState::Ready {
            restored_input = self.restore_unsent_prompt(queue, id, &mut input, cleanup)?;
            if !active && !cleanup.stops_work
                && let Some(update) = queue.discard_idle_stop_inputs(id)?
            {
                return Ok(StopReply::stopped(Vec::new(), update));
            }
        }

        let (outcome, mut events) = if cleanup.stops_work {
            input.push(if restore {
                queue.suspend_and_discard_stop_inputs(id)?
            } else {
                queue.suspend_for_stop(id)?
            });
            live.stop_exchange(
                foreground.and_then(ForegroundTurn::exchange),
                restored_input.as_deref(),
                foreground.is_some_and(ForegroundTurn::stop_unrecorded_provider_work),
            )?
        } else {
            (CancellationOutcome::NoWork, Vec::new())
        };
        cleanup.collect_provider |= live.stopped_close_pending();

        let outcome = if let Some(pause) = pause {
            let task = task.as_ref().ok_or(TaskCommandError::MissingTask)?;
            CommandOutcome::Task(live.commit_task_pause(&command.id, pause, task, &mut events)?)
        } else {
            if cleanup.stops_work {
                let (prior, paused) = live.cancel_pending_work(None)?;
                debug_assert!(prior.is_none());
                events.extend(paused);
            }
            CommandOutcome::Cancelled(outcome)
        };
        Ok(StopReply {
            outcome,
            events,
            input,
            discard_earlier_prompts: restore && cleanup.stops_work,
        })
    }

    /// Suspend the queue when Stop follows an interrupted steering send.
    fn stop_after_steering(
        &self,
        live: &mut Session,
        queue: &SessionInputQueue,
        id: &str,
    ) -> Result<Option<StopReply>> {
        if !matches!(
            self.provider_state,
            ProviderState::Stopping | ProviderState::Retiring | ProviderState::Restarting
        ) {
            return Ok(None);
        }
        let snapshot = queue.snapshot()?;
        if snapshot.suspended {
            return Ok(None);
        }
        let Some(operation) = snapshot.control_operation_id else {
            return Ok(None);
        };
        let prior = self.queue.commands.record(&CommandId::new(operation)?);
        if !prior.is_some_and(|prior| {
            matches!(&prior.request.command, Command::CancelExchange(request) if !request.steering.is_empty())
        }) {
            return Ok(None);
        }
        let input = queue.suspend(true, Some(id))?;
        let (prior, events) = live.cancel_pending_work(None)?;
        debug_assert!(prior.is_none());
        Ok(Some(StopReply::stopped(events, input)))
    }

    /// Restore an unsent prompt and identify it when already attached to the foreground exchange.
    fn restore_unsent_prompt(
        &self,
        queue: &SessionInputQueue,
        id: &str,
        input: &mut Vec<InputUpdate>,
        cleanup: &mut StopCleanup,
    ) -> Result<Option<String>> {
        if let Some(turn) = self.foreground.as_ref() {
            let Some((input_id, submission)) = turn.transaction.stop_unsent_prompt()? else {
                return Ok(None);
            };
            if let Some(update) = queue.restore_unsent(
                &input_id,
                InputMatch::Receipt(&submission),
                Some(id),
            )? {
                input.push(update);
                return Ok(Some(input_id));
            }
            return Ok(None);
        }
        if let Some(sending) = self.inputs.prompt.as_ref() {
            if let Some(prompt) = sending.unsent_user_prompt() {
                input.extend(queue.restore_unsent(
                    prompt.id.as_str(),
                    InputMatch::Claimed(prompt.revision),
                    Some(id),
                )?);
            }
        } else if let Some(update) = queue.restore_unclaimed_prompt(id)? {
            cleanup.stops_work = true;
            input.push(update);
        }
        Ok(None)
    }

    fn collect_stopped_turn(&mut self, env: &SessionContext, retirement: ForegroundRetirement) {
        if let Some(turn) = self.foreground.as_mut() {
            // Release each paused steering input before acknowledging Stop.
            turn.release_steering();
        }
        self.tasks.failed_turns.spawn(collect_failed_foreground(
            self.foreground.take(),
            crate::session::TurnCancelledError.into(),
            retirement,
            env.services.observer.approvals.clone(),
            env.session_id.clone(),
        ));
    }

    fn cancel_stopped_work(&mut self, env: &SessionContext, step: u64) {
        let SessionContext { services, session_id, .. } = env;
        if let Some(ActiveCommand::Task(run)) = self.command.as_mut() {
            run.stop();
        }
        if matches!(&self.command, Some(ActiveCommand::NativeCommand(run)) if run.can_stop())
            && let Some(ActiveCommand::NativeCommand(run)) = self.command.take()
        {
            let (interrupted, retained) = run.into_retained();
            stop_collect_spawn(&mut self.tasks.stops, interrupted.request.id.clone(), retained, services);
            self.queue.commands.finish(
                interrupted,
                Err(CommandError::Interrupted),
                session_id,
                step,
            );
        }
        staged_turn_reject(&mut self.staged_turn, "the session was stopped", session_id, step);
        self.pending_approval_timeout = None;
        self.check_scope = None;
        for question in self.question_tools.drain(..) {
            question.reject();
        }
        for check in self.pending_checks.drain(..) {
            check.reject(crate::session::checks::tool_runs::CheckRequestError::StaleScope);
        }
    }

    fn stop_checks(&mut self, session_id: &str) -> Option<SessionEvent> {
        let mut failures = Vec::new();
        if let Err(error) = self.check_runs.cancel_all() {
            failures.push(error.to_string());
        }
        self.check_runs.advance_queue(false);
        if let Err(error) = self.check_runs.publish_queue() {
            failures.push(error.to_string());
        }
        if failures.is_empty() {
            return None;
        }
        Some(
            SessionEvent::new(
                session_id.into(),
                SessionEventName::ProviderEvent,
                crate::session::notification::ProviderDiagnostic {
                    code: Some("stop_check_cleanup_failed"),
                    text: &format!("Forge could not stop every check. {}", failures.join(". ")),
                    data: None,
                },
            )
            .expect("provider diagnostic is serializable"),
        )
    }

    fn reject_stop(
        &mut self,
        env: &SessionContext,
        queued: QueuedCommand,
        step: u64,
        error: HarnessError,
    ) {
        let session_id = &env.session_id;
        let failure = match error.kind() {
            HarnessError::CommandError(failure) => failure.as_ref().clone(),
            HarnessError::TaskCommandError(failure) => CommandError::Task(failure.as_ref().clone()),
            _ => {
                tracing::error!(session_id, step, error = %format_args!("{error:#}"), "failed to commit Stop");
                self.stopped_command_finish(
                    env,
                    step,
                    queued,
                    OperationError::Stop(StopError::Domain(error)),
                );
                return;
            }
        };
        self.queue.commands.finish(queued, Err(failure), session_id, step);
    }
}
