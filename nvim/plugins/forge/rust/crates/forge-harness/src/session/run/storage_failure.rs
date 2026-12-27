//! Close session admission after a history write or editor send failure.

use super::{
    EVENT_BUDGET, ExchangeWake, InputEnd, RunningInput, SESSION_FAILED, SessionContext,
    SessionLoop, Wake, editor_updates::send_updates, finish_ended_input, handlers,
};
use crate::session::{
    ExchangeEvent, provider::ProviderError, question_tool::QuestionToolAdmission,
    turn_interrupt::TurnInterrupt,
};

/// Reject new work and retain outstanding operations for cleanup after storage fails.
pub(super) async fn handle(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let failed = runner.queue.commands.storage_unavailable() || history_write_failed(env, step);
    if failed {
        runner.queue.commands.retention_failed(&env.session_id, step);
        env.services.provider_slot.close();
        stop_after_storage_failure(runner, env, step).await;
    }
    if runner.queue.drained || failed {
        for _ in 0..EVENT_BUDGET {
            let Some(request) = runner.questions.tools.pop_front() else {
                break;
            };
            QuestionToolAdmission::Closed.apply(
                request,
                &env.services,
                &mut runner.questions.waits,
            );
        }
    }
}

async fn stop_after_storage_failure(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    if let Some(command) = runner.command.as_mut() {
        command
            .queued_mut()
            .fail_waiters(crate::session::command::ExecuteCommandError::OutcomeUncommitted);
    }
    if let Some(mut turn) = runner.running_input.take() {
        retain_failed_turn_wake(runner, env, step, &mut turn).await;
        runner.provider.begin_stop(services);
        let live = env.live.lock().await;
        let target = turn
            .request
            .as_ref()
            .and_then(|request| request.interrupt_target());
        let interrupt = TurnInterrupt::select(target, None, &live, services);
        drop(live);
        runner.cleanup.turns.spawn(finish_ended_input(
            Some(turn),
            crate::error::HarnessError::Rejected(
                "session state cannot be committed after storage failure".to_owned(),
            ),
            InputEnd::Unhandled(interrupt),
            services.view.approvals.clone(),
            session_id.clone(),
        ));
    }
    // Uncollected sends can still reach the provider. Leave an idle thread available for shutdown.
    if runner.provider.ready()
        && (runner.inputs.active()
            || !runner.cleanup.inputs.is_empty())
    {
        runner.provider.fail(services, SESSION_FAILED);
    }
    handlers::exchange::reject_queued_turn(
        runner,
        "request admission is unavailable after storage failure", env, step,
    );
}

/// Keep a selected wake with the failed turn, so it cannot reach a later invocation.
async fn retain_failed_turn_wake(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    turn: &mut RunningInput,
) {
    let Some(Wake::Exchange(input)) = runner
        .pending_wake
        .take_if(|wake| matches!(wake, Wake::Exchange(_)))
    else {
        return;
    };
    match input {
        ExchangeWake::Update(update) => {
            send_updates(&mut runner.queue.commands, [*update], &env.services, step).await;
        }
        ExchangeWake::Event(event) => match *event {
            ExchangeEvent::ToolCallback(request) => {
                request.reject(ProviderError::MutationUnconfirmed)
            }
            event => turn.keep_unapplied(event),
        },
    }
}

/// Check for output already shown to the editor that the history writer could not save.
fn history_write_failed(env: &SessionContext, step: u64) -> bool {
    let Some(failure) = env.services.history.failure(&env.session_id) else {
        return false;
    };
    tracing::error!(session_id = %env.session_id, step, ?failure, "session history write failed");
    true
}
