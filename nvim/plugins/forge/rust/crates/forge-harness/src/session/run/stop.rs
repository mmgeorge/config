//! Apply an explicit Stop or task Pause in the session loop.

use super::{
    InputEnd, ProviderState, SessionContext, SessionLoop,
    editor_updates::{send_activity, send_command_events},
    finish_ended_input,
};
use crate::error::{HarnessError, Result};
use crate::session::{
    EditorUpdate, Session, SessionServices,
    active_command::ActiveCommand,
    command::{
        CancellationOutcome, CancelledInputPolicy, Command, CommandError, CommandId,
        CommandOutcome, CommandRequest, StopTarget, TaskCommand, TaskCommandError,
    },
    command_queue::QueuedCommand,
    failure::{OperationError, StopError},
    input::{InputMatch, InputUpdate, SessionInputQueue},
    provider::{InvocationScope, ThreadIdentity},
    turn_interrupt::{InterruptFailure, TurnInterrupt},
};
use crate::task::TaskStatus;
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
    events: Vec<EditorUpdate>,
    input: Vec<InputUpdate>,
    discard_earlier_prompts: bool,
}

impl StopReply {
    fn stopped(events: Vec<EditorUpdate>, input: InputUpdate) -> Self {
        Self {
            outcome: CommandOutcome::Cancelled(CancellationOutcome::Stopped),
            events,
            input: vec![input],
            discard_earlier_prompts: false,
        }
    }
}

impl SessionServices {
    /// Check that Stop still refers to the work selected by the editor.
    pub(crate) fn matches_stop(&self, target: &StopTarget, operation: Option<uuid::Uuid>) -> bool {
        match target {
            StopTarget::Unspecified => true,
            StopTarget::Absent => operation.is_none(),
            StopTarget::Exact(id) => operation == Some(*id),
            StopTarget::Idle {
                runtime_epoch,
                previous_operation,
                operation_with_terminals,
            } => {
                if self.view.runtime_epoch() != runtime_epoch {
                    return false;
                }
                if operation.is_some() {
                    return operation == *operation_with_terminals;
                }
                let activity = self
                    .view
                    .activity
                    .read()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                activity.last_operation_id == *previous_operation
                    && matches!(self.view.check_runner.active(), Ok(None))
            }
            StopTarget::Checks {
                operation: selected,
                run,
            } => {
                (operation.is_none() || operation == *selected)
                    && self
                        .view
                        .check_runner
                        .active()
                        .is_ok_and(|current| current.as_deref() == Some(run))
            }
        }
    }
}

impl SessionLoop {
    /// Reject a Stop captured for a different request or invocation.
    pub(super) fn stop_target_matches(
        &self,
        queued: &QueuedCommand,
        services: &SessionServices,
    ) -> bool {
        let Command::CancelExchange(request) = &queued.request.command else {
            return true;
        };
        let running_input = self.running_input.as_ref();
        // Between collection and a steering send, Stop can still target the held handoff.
        if running_input.is_none()
            && request.steering.is_empty()
            && let StopTarget::Exact(id) = request.target
            && matches!(&self.command, Some(ActiveCommand::Turn(run)) if run.steering_request() == Some(id))
        {
            return true;
        }
        if !services.matches_stop(&request.target, running_input.map(|turn| turn.id)) {
            return false;
        }
        if running_input.is_none()
            && matches!(
                &request.target,
                StopTarget::Checks { .. } | StopTarget::Idle { .. }
            )
        {
            return true;
        }
        queued.stop_target.as_ref().is_none_or(|target| {
            running_input.is_some_and(|turn| {
                turn.id == target.operation_id
                    && target.invocation.as_ref().is_none_or(|scope| {
                        turn.request
                            .as_ref()
                            .and_then(|input| input.invocation_scope().ok().flatten())
                            .as_ref()
                            == Some(scope)
                    })
            })
        })
    }

    /// Record Stop before replying, and let native cleanup run independently.
    pub(super) async fn stop(&mut self, env: &SessionContext, queued: QueuedCommand, step: u64) {
        let SessionContext {
            live,
            services,
            session_id,
        } = env;
        let provider = live.lock().await.provider_handle();
        let thread = ThreadIdentity::root(session_id);
        let opening = provider.opening_pending(&thread).await;

        let mut live = live.lock().await;
        let mut cleanup = StopCleanup::default();
        let result = self.apply_stop(&mut live, services, &queued.request, opening, &mut cleanup);
        let interrupt = cleanup.collect_provider.then(|| {
            let target = self
                .running_input
                .as_ref()
                .and_then(|input| input.request.as_ref())
                .and_then(|request| request.interrupt_target());
            TurnInterrupt::select(target, cleanup.background_scope.take(), &live, services)
        });
        drop(live);

        if cleanup.stops_work {
            self.provider.retire(services);
        }
        if let Some(interrupt) = interrupt {
            self.collect_stopped_turn(env, interrupt);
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
                send_command_events(
                    check_cleanup.into_iter().collect(),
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
                &services.view.input,
                session_id,
                step,
            );
            if let Some(ActiveCommand::Input(held)) = self
                .command
                .take_if(|command| matches!(command, ActiveCommand::Input(_)))
            {
                self.queue.commands.discard_input(
                    held.command,
                    &services.view.input,
                    session_id,
                    step,
                );
            }
        }
        reply.events.extend(check_cleanup);
        for input in &reply.input {
            match services.editor.input_event(input) {
                Ok(event) => reply.events.push(event.into()),
                Err(error) => {
                    tracing::warn!(session_id, step, %error, "could not encode input queue change");
                }
            }
        }
        send_command_events(reply.events, services, step, &queued.request.id);
        if cleanup.stops_work {
            services.editor.expedite_document();
            send_activity(crate::session::ActivityPhase::Idle, None, None, services);
        }
        self.queue
            .commands
            .finish(queued, Ok(reply.outcome), session_id, step);
    }

    fn apply_stop(
        &mut self,
        live: &mut Session,
        services: &SessionServices,
        command: &CommandRequest,
        opening: bool,
        cleanup: &mut StopCleanup,
    ) -> Result<StopReply> {
        let (restore, pause) = match &command.command {
            Command::CancelExchange(request) => (
                request.input == CancelledInputPolicy::RestoreIfUnconsumed
                    && request.steering.is_empty(),
                None,
            ),
            Command::Task(command @ TaskCommand::Pause(_)) => (false, Some(command)),
            _ => unreachable!("only explicit stop and task pause reach this boundary"),
        };
        let provider_work = self.running_input.is_some()
            || self.inputs.prompt.is_some()
            || !self.inputs.steering.is_empty()
            || opening;
        let active = provider_work
            || self.queued_input.is_some()
            || !self.checks.runs.is_empty()
            || self.checks.queued()
            || !self.questions.tools_idle()
            || super::approval_timeout::approval_timeout_waiting(services).unwrap_or(false)
            || self.command.as_ref().is_some_and(ActiveCommand::can_stop);

        let request = self
            .running_input
            .as_ref()
            .and_then(|input| input.request.as_ref());
        cleanup.background_scope = match request {
            Some(_) => live
                .exchange
                .as_ref()
                .and_then(|active| active.shared())
                .and_then(|exchange| exchange.background_interrupt_scope())
                .cloned(),
            None => live
                .current_exchange()?
                .as_deref()
                .and_then(|exchange| exchange.background_interrupt_scope())
                .cloned(),
        }
        .map(Box::new);
        let provider_work = provider_work || cleanup.background_scope.is_some();

        let task = services.tasks.current();
        if let Some(pause) = pause {
            let task = task
                .as_ref()
                .map_err(|error| HarnessError::Rejected(format!("{error:#}")))?;
            pause.validate_target(task.as_ref())?;
        }
        let task_status = task
            .as_ref()
            .ok()
            .and_then(Option::as_ref)
            .map(|task| task.status());
        let can_stop = pause.is_none() || task_status.is_some_and(|status| !status.terminal());
        let task_has_work = task_status.is_some_and(TaskStatus::can_request_turn);
        cleanup.stops_work = can_stop
            && self.provider.ready()
            && (active
                || provider_work
                || task_has_work
                || live.exchange_awaiting_checks()?.is_some());
        if cleanup.stops_work && provider_work {
            // Ask the provider to interrupt. Keep its process unless interrupt fails or times out.
            services.cancellation.request();
            cleanup.collect_provider = true;
        }
        let task = task?;
        let id = command.id.as_str();
        let queue = &services.view.input;

        if !cleanup.stops_work
            && pause.is_none()
            && let Some(reply) = self.stop_after_steering(live, queue, id)?
        {
            return Ok(reply);
        }
        let mut input = Vec::new();
        let mut restored_input = None;
        if restore && self.provider.ready() {
            restored_input = self.restore_unsent_prompt(live, queue, id, &mut input, cleanup)?;
            if !active
                && !cleanup.stops_work
                && let Some(update) = queue.discard_idle_stop_inputs(id)?
            {
                return Ok(StopReply::stopped(Vec::new(), update));
            }
        }

        let (outcome, mut events) = if cleanup.stops_work {
            input.push(if restore {
                queue.stop_sends(id, true)?
            } else {
                queue.stop_sends(id, false)?
            });
            let request = self
                .running_input
                .as_mut()
                .and_then(|input| input.request.as_mut());
            live.stop_exchange(request, restored_input.as_deref())?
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
            self.provider.state,
            ProviderState::Stopping | ProviderState::Retiring | ProviderState::Restarting
        ) {
            return Ok(None);
        }
        let snapshot = queue.snapshot()?;
        if snapshot.suspended {
            return Ok(None);
        }
        let Some(operation) = snapshot.pause_operation_id else {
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

    /// Restore an unsent prompt and identify it when already attached to the active exchange.
    fn restore_unsent_prompt(
        &self,
        live: &Session,
        queue: &SessionInputQueue,
        id: &str,
        input: &mut Vec<InputUpdate>,
        cleanup: &mut StopCleanup,
    ) -> Result<Option<String>> {
        if let Some(request) = self
            .running_input
            .as_ref()
            .and_then(|input| input.request.as_ref())
        {
            let can_restore = live
                .exchange
                .as_ref()
                .is_some_and(|active| active.can_restore_prompt);
            let Some((input_id, submission)) =
                request.stop_unsent_prompt(can_restore, &live.view.timeline)?
            else {
                return Ok(None);
            };
            if let Some(update) =
                queue.restore_unsent(&input_id, InputMatch::Receipt(&submission), Some(id))?
            {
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

    fn collect_stopped_turn(
        &mut self,
        env: &SessionContext,
        interrupt: Result<Option<TurnInterrupt>, InterruptFailure>,
    ) {
        if let Some(turn) = self.running_input.as_mut() {
            // Release each paused steering input before acknowledging Stop.
            turn.release_steering();
        }
        self.cleanup.turns.spawn(finish_ended_input(
            self.running_input.take(),
            crate::session::TurnCancelledError.into(),
            InputEnd::Stopped(interrupt),
            env.services.view.approvals.clone(),
            env.session_id.clone(),
        ));
    }

    fn cancel_stopped_work(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            services,
            session_id,
            ..
        } = env;
        if let Some(ActiveCommand::Task(run)) = self.command.as_mut() {
            run.stop();
        }
        if matches!(&self.command, Some(ActiveCommand::Turn(run)) if run.can_stop())
            && let Some(ActiveCommand::Turn(mut run)) = self.command.take()
        {
            // A prompt waiting to join the steering turn still owes its caller a reply.
            self.command = run.handoff_input.take().map(ActiveCommand::Input);
            let (interrupted, work) = run.into_stopped_work();
            self.cleanup
                .stop_command(interrupted.request.id.clone(), work, services);
            self.queue.commands.finish(
                interrupted,
                Err(CommandError::Interrupted),
                session_id,
                step,
            );
        }
        if let Some(input) = self.queued_input.take() {
            input.reject("the session was stopped", session_id, step);
        }
        self.questions.stop();
        self.checks.end_turn();
    }

    fn stop_checks(&mut self, session_id: &str) -> Option<EditorUpdate> {
        let cancelled = self.checks.runs.cancel_all();
        self.checks.runs.advance_queue(false);
        let error = cancelled.err()?;
        Some(
            SessionEvent::new(
                session_id.into(),
                SessionEventName::ProviderEvent,
                crate::session::event::ProviderDiagnostic {
                    code: Some("stop_check_cleanup_failed"),
                    text: &format!("Forge could not stop every check. {error}"),
                    data: None,
                },
            )
            .expect("provider diagnostic is serializable")
            .into(),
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
        if let HarnessError::TaskCommandError(failure) = error.kind() {
            let failure = CommandError::Task(failure.as_ref().clone());
            self.queue
                .commands
                .finish(queued, Err(failure), session_id, step);
            return;
        }
        tracing::error!(session_id, step, error = %format_args!("{error:#}"), "failed to commit Stop");
        self.stopped_command_finish(
            env,
            step,
            queued,
            OperationError::Stop(StopError::Domain(error)),
        );
    }
}
