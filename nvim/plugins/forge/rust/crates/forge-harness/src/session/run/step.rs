//! Apply queued session work and decide when to wait for another event.

use super::editor_updates::{refresh_idle_status, send_command_events};
use super::messages::next_steering;
use super::scheduling::CommandStart;
use super::*;

/// Exit after shutdown, admit an idle command immediately or wait for a new event.
pub(super) async fn finish(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    waiting_for_state: bool,
) -> ControlFlow<()> {
    if runner.queue.drained && scheduling::allowed_work(runner, &env.services).finish_shutdown {
        runner.queue.commands.close(&env.session_id, step);
        return ControlFlow::Break(());
    }
    if runner.running_input.is_none()
        && runner.inputs.steering_ready.is_none()
        && scheduling::select_command(runner, &env.services).is_some()
    {
        return ControlFlow::Continue(());
    }
    wake::wait(runner, env, step, waiting_for_state).await;
    ControlFlow::Continue(())
}

/// Refresh idle status when a manual compaction starts or stops waiting for session access.
pub(super) async fn show_pending_compaction(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let waiting = runner
        .command
        .as_ref()
        .is_some_and(ActiveCommand::compaction_waiting)
        || runner.queue.commands.has_pending_compaction();
    let view = &env.services.view;
    if view
        .compaction_waiting
        .swap(waiting, std::sync::atomic::Ordering::AcqRel)
        == waiting
    {
        return;
    }
    refresh_idle_status(
        &mut *env.live.lock().await,
        &env.services,
        &env.session_id,
        step,
        "compaction_wait",
    );
}

/// Start the next queued turn and run any jobs allowed after processing commands.
pub(super) async fn advance_turn(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    had_request: bool,
) {
    let SessionContext {
        live,
        session_id,
        services,
        ..
    } = env;
    if !had_request
        && runner.queued_turn.is_some()
        && scheduling::allowed_work(runner, services).start_turn
        && let Some(queued) = runner.queued_turn.take()
    {
        tracing::debug!(session_id, step, "starting queued turn");
        let mut input = RunningInput::start(queued, services.stop_resources());
        if runner.queue.drained {
            input.stop_events.push_back(ExchangeEvent::JobFailed(
                CommandError::SessionClosing.into(),
            ));
        }
        runner.running_input = Some(input);
    }
    // Starting the turn can change which jobs may run.
    let allow_jobs =
        runner.running_input.is_some() && scheduling::allowed_work(runner, services).start_turn_jobs;
    if let Some(input) = runner.running_input.as_mut() {
        input
            .apply_pending_callback(live, allow_jobs && !services.binding_lost())
            .await;
        input.start_jobs(allow_jobs);
    }
}

/// Requeue a deferred settings change when its provider becomes available.
pub(super) async fn retry_configuration(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    waiting_for_state: &mut bool,
) {
    let SessionContext {
        live,
        session_id,
        services,
    } = env;
    let Some(refused) = runner.settings_retry.refused.as_ref() else {
        return;
    };
    if !scheduling::allowed_work(runner, services).retry_deferred_configuration {
        return;
    }
    let availability = services
        .provider_events
        .current()
        .configuration_availability();
    if availability.is_none_or(|receipt| Some(receipt) == refused.after) {
        return;
    }
    let Ok(live) = live.try_lock() else {
        *waiting_for_state = true;
        return;
    };
    let patch = match crate::session::provider_settings::retry_patch(&live, &refused.patch) {
        Ok(Some(patch)) => patch,
        Ok(None) => {
            runner.settings_retry.refused = None;
            return;
        }
        Err(error) => {
            tracing::error!(session_id, step, %error, "deferred configuration retention failed");
            runner.queue.commands.retention_failed(session_id, step);
            return;
        }
    };
    let (reply, _response) = oneshot::channel();
    let request = CommandRequest {
        id: CommandId::new(uuid::Uuid::new_v4().to_string())
            .expect("generated retry command identity is nonempty"),
        command: Command::ConfigureSession(
            crate::session::command::ConfigurationChange::Settings(patch),
        ),
    };
    match runner.queue.intake.submit(Arc::new(request), false, reply) {
        Ok(_) => runner.settings_retry.refused = None,
        Err(ExecuteCommandError::QueueFull) => {}
        Err(error) => {
            tracing::warn!(session_id, step, %error, "deferred configuration submission failed");
            runner.settings_retry.refused = None;
        }
    }
}

/// Close a waiting exchange once the command that planned to restart it has failed.
pub(super) async fn close_interrupted_turn(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    if runner.running_input.is_some()
        || runner.queued_turn.is_some()
        || runner.command.is_some()
        || !runner.cleanup.commands.is_empty()
    {
        return;
    }
    let Some(FailedRestart {
        command,
        reason,
        exchange,
    }) = runner.cleanup.failed_restart.take()
    else {
        return;
    };
    let reason = reason.unwrap_or_else(|| {
        "The turn was stopped to apply a change that then failed, so it did not run again."
            .into()
    });
    let result = crate::session::stop::fail_waiting_exchange(&mut *env.live.lock().await, &reason, exchange.as_ref());
    match result {
        Ok(events) => send_command_events(events, &env.services, step, &command),
        Err(error) => tracing::error!(step, %error, "failed to close interrupted exchange"),
    }
}

/// Start the first question tool with capacity, or reject the first callback after closure.
pub(super) fn start_question_tools(runner: &mut SessionLoop, env: &SessionContext) {
    use crate::session::question_tool::QuestionToolAdmission;

    let services = &env.services;
    let open = scheduling::allowed_work(runner, services).open_question_tools;
    let Some(request) = runner.questions.take_tool(open) else {
        return;
    };
    let admission = if open {
        let turn = runner
            .running_input
            .as_ref()
            .and_then(|running_input| running_input.request.as_ref()?.running());
        let scope = turn
            .filter(|turn| !turn.turn.stopping() && !turn.turn.draining())
            .map(|turn| turn.turn.scope());
        QuestionToolAdmission::Open { scope }
    } else {
        QuestionToolAdmission::Closed
    };
    if admission.apply(request, services, &mut runner.questions.waits) {
        runner.questions.inputs.request();
        services.view.input.changed.notify_one();
    }
}

/// Start one queued command, giving a selected Stop priority over the head.
pub(super) async fn start_command(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    command_at_entry: bool,
) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    let Some(selected) = scheduling::select_command(runner, services) else {
        return;
    };
    let stop = match selected {
        CommandStart::Head => None,
        CommandStart::Stop(sequence) => Some(sequence),
    };
    if command_at_entry
        && (stop.is_none() || !runner.command.as_ref().is_some_and(ActiveCommand::can_stop))
    {
        return;
    }
    let Some(queued) = runner.queue.commands.start(stop, session_id, step) else {
        return;
    };
    if let Some(reason) = runner.provider.failure_reason() {
        let failure = if matches!(queued.request.command, Command::CancelExchange(_)) {
            CommandError::ProviderFailed
        } else {
            CommandError::SessionUnavailable(reason.to_owned())
        };
        runner.queue
            .commands
            .finish(queued, Err(failure), session_id, step);
        return;
    }
    if matches!(
        &queued.request.command,
        Command::ConfigureSession(crate::session::command::ConfigurationChange::Settings(_))
    ) {
        runner.settings_retry = SettingsRetry {
            attempted: services
                .provider_events
                .current()
                .configuration_availability(),
            refused: None,
        };
    }
    if !stop::stop_target_matches(runner, &queued, services) {
        runner.queue.commands.finish(
            queued,
            Ok(CommandOutcome::Cancelled(
                crate::session::command::CancellationOutcome::NoWork,
            )),
            session_id,
            step,
        );
        return;
    }
    if matches!(&queued.request.command, Command::CancelExchange(request) if request.steering.is_empty())
        || matches!(
            &queued.request.command,
            Command::Task(crate::session::command::TaskCommand::Pause(_))
        )
    {
        stop::stop(runner, env, queued, step).await;
        return;
    }
    runner.command = Some(ActiveCommand::start(
        queued,
        services,
        runner.running_input.is_some(),
    ));
}

/// Advance a provider restart once the session is idle.
pub(super) async fn restart_provider(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext { live, services, .. } = env;
    let allowed = scheduling::allowed_work(runner, services);
    // A closed event stream cannot accept another prompt.
    if allowed.request_restart {
        if services.provider_events.current().binding_lost() {
            handlers::restart::recover_after_binding_loss(runner, env, step);
        } else {
            handlers::restart::recover_after_failure(
                runner,
                env,
                step,
                FailedWork::StreamClosed,
                RecoveryAction::ReplaceSession,
            );
        }
    }
    if !runner.provider.restart.active() {
        if runner.provider.state == ProviderState::Retiring && allowed.restart_idle {
            runner.provider.resume(services);
        }
        return;
    }
    if runner.queue.commands.storage_unavailable() {
        runner.provider.restart.block(
            crate::session::provider_lifecycle::ProviderLifecycleError::StateUnavailable,
        );
        runner.provider.fail(services, SESSION_FAILED);
        return;
    }
    if !allowed.restart_idle && !runner.provider.restart.started() {
        return;
    }
    let progress = {
        let mut live = live.lock().await;
        runner.provider
            .restart
            .advance(allowed.restart_idle, &mut live, services)
    };
    match progress {
        // Another restart may already have replaced the failed provider.
        Ok(true)
            if matches!(
                runner.provider.state,
                ProviderState::Restarting | ProviderState::Retiring
            ) =>
        {
            handlers::restart::restart_succeeded(&mut runner.provider, env, step);
        }
        Ok(false)
            if runner.provider.restart.started()
                && !runner.queue.commands.storage_unavailable() =>
        {
            runner.provider.begin_restart(services);
        }
        Ok(_) => {}
        Err(error) => handlers::restart::restart_failed(runner, env, step, error),
    }
}

/// Advance question input, editor output, reconnect and pending steering.
pub(super) async fn deliver_updates(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    let steering_status = scheduling::turn_status(runner);
    if !runner.queue.drained && !runner.queue.commands.storage_unavailable() {
        if let Err(error) = runner.questions.inputs.update(services) {
            tracing::warn!(session_id, step, %error, "question update failed");
        }
    }
    if let Err(error) = services.editor.drive(runner.reconnect_requests.is_empty()) {
        tracing::warn!(session_id, step, %error, "editor output failed");
    }
    runner.advance_reconnect(env, step).await;
    if runner.inputs.steering_ready.is_none()
        && !matches!(
            &runner.pending_wake,
            Some(Wake::InputSend(InputSendTarget::Steering(_), _))
        )
    {
        runner.inputs.steering_ready =
            next_steering(&mut runner.inputs.steering, steering_status).now_or_never();
    }
    // A cancelled restart cannot open the provider again. Mark it failed so shutdown can finish.
    if runner.queue.drained
        && runner.provider.restart.close_pending()
        && matches!(
            runner.provider.state,
            ProviderState::Restarting | ProviderState::Retiring
        )
    {
        runner.provider.fail(services, SESSION_FAILED);
    }
}

/// Drain a bounded batch unless an already selected wake needs to run first.
pub(super) async fn receive_events(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    continuing_ready_events: bool,
) -> bool {
    if continuing_ready_events || runner.pending_wake.is_some() {
        return false;
    }
    let mut received = false;
    for _ in 0..EVENT_BUDGET {
        match runner.queue.receiver.try_recv() {
            Ok(event) => {
                received = true;
                events::handle_event(runner, event, env, step).await;
            }
            Err(mpsc::error::TryRecvError::Empty) => break,
            Err(mpsc::error::TryRecvError::Disconnected) => {
                runner.queue.drained = true;
                break;
            }
        }
    }
    received
}

/// Publish session activity, start shutdown, and reconcile question waits.
pub(super) fn begin(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    if runner.queue.commands.storage_unavailable() && !runner.provider.failed() {
        runner.provider.fail(
            services,
            "Session state could not be committed. Select the session in /sessions and press Enter to reopen it.",
        );
    }
    editor_updates::publish_activity(runner, services);
    if runner.queue.drained {
        // Explicit Stop can still be saving the closing checkpoint after its reply.
        if runner.command.is_none()
            && runner.shutdown.is_none()
            && runner.cleanup.turns.is_empty()
            && !runner.provider.restart.active()
        {
            runner.shutdown = Some(crate::session::shutdown::SessionShutdown::start(services));
        }
        runner.questions.waits.close();
        let _ = runner.checks.runs.cancel_all();
    }
    if let Err(error) = runner.questions.waits.update(&services.view.questions)
        && error.error().requires_storage_fence()
    {
        runner.queue.commands.retention_failed(session_id, step);
        services.provider_slot.close();
    }
}
