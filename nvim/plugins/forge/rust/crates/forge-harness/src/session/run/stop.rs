//! Apply an explicit Stop or task Pause in the session loop.

use super::{
    CheckWork, InputEnd, ProviderState, SessionContext, SessionLoop,
    editor_updates::{self, send_command_events},
    handlers,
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
    error::{OperationError, StopError},
    input::{InputMatch, InputUpdate, SessionInputQueue},
    provider::{InvocationScope, ThreadIdentity},
    turn_interrupt::{InterruptFailure, TurnInterrupt},
};
use crate::task::TaskStatus;
use forge_protocol::{contract::SessionEventName, message::SessionEvent};

/// Record the resources this Stop acquired, even if saving cancellation fails.
#[derive(Default)]
enum StopCleanup {
    #[default]
    Idle,
    Session,
    /// Collect a turn, its background work or its closing checkpoint.
    Turn(Option<Box<InvocationScope>>),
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

/// Reject a Stop captured for a different request or invocation.
pub(super) fn stop_target_matches(
    runner: &SessionLoop,
    queued: &QueuedCommand,
    services: &SessionServices,
) -> bool {
    let Command::CancelExchange(request) = &queued.request.command else {
        return true;
    };
    let running_input = runner.running_input.as_ref();
    // Between collection and a steering send, Stop can still target the held handoff.
    if running_input.is_none()
        && request.steering.is_empty()
        && let StopTarget::Exact(id) = request.target
        && matches!(&runner.command, Some(ActiveCommand::Turn(run)) if run.steering_request() == Some(id))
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
pub(super) async fn stop(runner: &mut SessionLoop, env: &SessionContext, queued: QueuedCommand, step: u64) {
    let SessionContext {
        live,
        services,
        session_id,
    } = env;
    let provider_work = if runner.running_input.is_some() || runner.inputs.active() {
        true
    } else {
        let provider = live.lock().await.provider_handle();
        provider.opening_pending(&ThreadIdentity::root(session_id)).await
    };

    let mut live = live.lock().await;
    let mut cleanup = StopCleanup::default();
    let result = apply_stop(runner, &mut live, services, &queued.request, provider_work, &mut cleanup);
    let stops_work = !matches!(cleanup, StopCleanup::Idle);
    let interrupt = if let StopCleanup::Turn(background) = cleanup {
        let target = runner
            .running_input
            .as_ref()
            .and_then(|input| input.request.as_ref())
            .and_then(|request| request.interrupt_target());
        Some(TurnInterrupt::select(target, background, &live, services))
    } else {
        None
    };
    drop(live);

    let check_cleanup = if stops_work {
        runner.provider.retire(services);
        if let Some(interrupt) = interrupt {
            collect_stopped_turn(runner, env, interrupt);
        }
        cancel_stopped_work(runner, env, step);
        stop_checks(&mut runner.checks, session_id)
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
            reject_stop(runner, env, queued, step, error);
            return;
        }
    };
    if reply.discard_earlier_prompts {
        runner.queue.commands.discard_before_stop(
            &queued,
            &services.view.input,
            session_id,
            step,
        );
        if let Some(ActiveCommand::Input(held)) = runner
            .command
            .take_if(|command| matches!(command, ActiveCommand::Input(_)))
        {
            runner.queue.commands.discard_input(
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
    if stops_work {
        services.editor.expedite_document();
        editor_updates::publish_activity(runner, services);
    }
    runner.queue
        .commands
        .finish(queued, Ok(reply.outcome), session_id, step);
}

fn apply_stop(
    runner: &mut SessionLoop,
    live: &mut Session,
    services: &SessionServices,
    command: &CommandRequest,
    provider_work: bool,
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
    let active = provider_work
        || runner.queued_turn.is_some()
        || !runner.checks.runs.is_empty()
        || runner.checks.queued()
        || !runner.questions.tools_idle()
        || super::approval_timeout::waiting(services).unwrap_or(false)
        || runner.command.as_ref().is_some_and(ActiveCommand::can_stop);

    let request = runner
        .running_input
        .as_ref()
        .and_then(|input| input.request.as_ref());
    let background_scope = match request {
        Some(_) => live
            .exchange
            .as_ref()
            .and_then(|active| active.shared())
            .and_then(|exchange| exchange.background_interrupt_scope())
            .cloned(),
        None => crate::session::exchange::open_exchange::current_exchange(live)?
            .as_deref()
            .and_then(|exchange| exchange.background_interrupt_scope())
            .cloned(),
    }
    .map(Box::new);
    let provider_work = provider_work || background_scope.is_some();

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
    if can_stop && runner.provider.ready()
        && (active || background_scope.is_some() || task_has_work || crate::session::exchange::open_exchange::exchange_awaiting_checks(live)?.is_some())
    {
        *cleanup = if provider_work {
            services.cancellation.request();
            StopCleanup::Turn(background_scope)
        } else {
            StopCleanup::Session
        };
    }
    let task = task?;
    let id = command.id.as_str();
    let queue = &services.view.input;

    if matches!(cleanup, StopCleanup::Idle)
        && pause.is_none()
        && let Some(reply) = stop_after_steering(runner, live, queue, id)?
    {
        return Ok(reply);
    }
    let mut input = Vec::new();
    let mut restored_input = None;
    if restore && runner.provider.ready() {
        restored_input = restore_unsent_prompt(runner, live, queue, id, &mut input, cleanup)?;
        if !active
            && matches!(cleanup, StopCleanup::Idle)
            && let Some(update) = queue.discard_idle_stop_inputs(id)?
        {
            return Ok(StopReply::stopped(Vec::new(), update));
        }
    }

    let stops_work = !matches!(cleanup, StopCleanup::Idle);
    let (outcome, mut events) = if stops_work {
        input.push(queue.stop_sends(id, restore)?);
        let request = runner.running_input.as_mut().and_then(|input| input.request.as_mut());
        let stopped = crate::session::stop::stop_exchange(live, request, restored_input.as_deref())?;
        // Only the Stop that committed the cancellation owns the closing checkpoint.
        if matches!(cleanup, StopCleanup::Session) && crate::session::checkpoint_settlement::stopped_close_pending(live) {
            *cleanup = StopCleanup::Turn(None);
        }
        stopped
    } else {
        (CancellationOutcome::NoWork, Vec::new())
    };

    let outcome = if let Some(pause) = pause {
        let task = task.as_ref().ok_or(TaskCommandError::MissingTask)?;
        CommandOutcome::Task(crate::session::stop::commit_task_pause(live, &command.id, pause, task, &mut events)?)
    } else {
        if stops_work {
            let (prior, paused) = crate::session::stop::cancel_pending_work(live, None)?;
            debug_assert!(prior.is_none());
            events.extend(paused);
        }
        CommandOutcome::Cancelled(outcome)
    };
    Ok(StopReply {
        outcome,
        events,
        input,
        discard_earlier_prompts: restore && stops_work,
    })
}

/// Suspend the queue when Stop follows an interrupted steering send.
fn stop_after_steering(
    runner: &SessionLoop,
    live: &mut Session,
    queue: &SessionInputQueue,
    id: &str,
) -> Result<Option<StopReply>> {
    if !matches!(
        runner.provider.state,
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
    let prior = runner.queue.commands.record(&CommandId::new(operation)?);
    if !prior.is_some_and(|prior| {
        matches!(&prior.request.command, Command::CancelExchange(request) if !request.steering.is_empty())
    }) {
        return Ok(None);
    }
    let input = queue.suspend(true, Some(id))?;
    let (prior, events) = crate::session::stop::cancel_pending_work(live, None)?;
    debug_assert!(prior.is_none());
    Ok(Some(StopReply::stopped(events, input)))
}

/// Restore an unsent prompt and identify it when already attached to the active exchange.
fn restore_unsent_prompt(
    runner: &SessionLoop,
    live: &Session,
    queue: &SessionInputQueue,
    id: &str,
    input: &mut Vec<InputUpdate>,
    cleanup: &mut StopCleanup,
) -> Result<Option<String>> {
    if let Some(request) = runner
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
    if let Some(sending) = runner.inputs.prompt.as_ref() {
        if let Some(prompt) = sending.unsent_user_prompt() {
            input.extend(queue.restore_unsent(
                prompt.id.as_str(),
                InputMatch::Claimed(prompt.revision),
                Some(id),
            )?);
        }
    } else if let Some(update) = queue.restore_unclaimed_prompt(id)? {
        if matches!(cleanup, StopCleanup::Idle) {
            *cleanup = StopCleanup::Session;
        }
        input.push(update);
    }
    Ok(None)
}

fn collect_stopped_turn(
    runner: &mut SessionLoop,
    env: &SessionContext,
    interrupt: Result<Option<TurnInterrupt>, InterruptFailure>,
) {
    if let Some(turn) = runner.running_input.as_mut() {
        // Release each paused steering input before acknowledging Stop.
        turn.release_steering();
    }
    runner.cleanup.turns.spawn(finish_ended_input(
        runner.running_input.take(),
        crate::session::TurnCancelledError.into(),
        InputEnd::Stopped(interrupt),
        env.services.view.approvals.clone(),
        env.session_id.clone(),
    ));
}

fn cancel_stopped_work(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext {
        services,
        session_id,
        ..
    } = env;
    if let Some(ActiveCommand::Task(run)) = runner.command.as_mut() {
        run.stop();
    }
    if matches!(&runner.command, Some(ActiveCommand::Turn(run)) if run.can_stop())
        && let Some(ActiveCommand::Turn(mut run)) = runner.command.take()
    {
        // A prompt waiting to join the steering turn still owes its caller a reply.
        runner.command = run.handoff_input.take().map(ActiveCommand::Input);
        let (interrupted, work) = run.into_stopped_work();
        runner.cleanup
            .stop_command(interrupted.request.id.clone(), work, services);
        runner.queue.commands.finish(
            interrupted,
            Err(CommandError::Interrupted),
            session_id,
            step,
        );
    }
    handlers::exchange::reject_queued_turn(runner, "the session was stopped", env, step);
    runner.questions.stop();
    runner.checks.end_turn();
}

fn stop_checks(checks: &mut CheckWork, session_id: &str) -> Option<EditorUpdate> {
    let cancelled = checks.runs.cancel_all();
    checks.runs.advance_queue(false);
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
    runner: &mut SessionLoop,
    env: &SessionContext,
    queued: QueuedCommand,
    step: u64,
    error: HarnessError,
) {
    let session_id = &env.session_id;
    if let HarnessError::TaskCommandError(failure) = error.kind() {
        let failure = CommandError::Task(failure.as_ref().clone());
        runner.queue
            .commands
            .finish(queued, Err(failure), session_id, step);
        return;
    }
    tracing::error!(session_id, step, error = %format_args!("{error:#}"), "failed to commit Stop");
    handlers::command::finish_stopped(
        &mut runner.queue,
        env,
        step,
        queued,
        OperationError::Stop(StopError::Domain(error)),
    );
}
