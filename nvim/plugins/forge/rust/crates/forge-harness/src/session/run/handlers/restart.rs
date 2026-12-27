//! Apply provider restart wakes, and own the transitions into and out of a restart.

use super::super::*;
use crate::session::provider_lifecycle::ProviderLifecycleError;

/// Apply one provider restart fact.
pub(in crate::session::run) async fn listener_recovered(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    wake: crate::session::provider::recovery::RecoveryEvent,
) {
    let SessionContext { live, services, .. } = env;
    if runner.queue.commands.storage_unavailable() {
        runner.provider
            .restart
            .block(ProviderLifecycleError::StateUnavailable);
        runner.provider.fail(services, SESSION_FAILED);
    }
    let result = {
        let mut live = live.lock().await;
        runner.provider.restart.apply(wake, &mut live, services)
    };
    match result {
        Ok(true) => {
            let catalog = { live.lock().await.provider_session_settings() };
            match catalog {
                Ok(catalog) => {
                    services.provider.publish(catalog).await;
                    restart_succeeded(&mut runner.provider, env, step);
                }
                Err(_) => restart_failed(
                    runner,
                    env,
                    step,
                    crate::session::provider_lifecycle::ProviderLifecycleError::StateUnavailable,
                ),
            }
        }
        Ok(false) => {}
        Err(error) => restart_failed(runner, env, step, error),
    }
}

/// Release collected work, block on storage loss, or replace an unsafe provider.
///
/// A failed turn or stop can leave native state the owner never observed, so the owner
/// replaces the provider generation before any later command or turn runs. The failed work
/// stays retained until that replacement succeeds. Queued turns fail now, because the
/// restart starts only once the owner is idle and they cannot start while it waits.
pub(in crate::session::run) fn recover_after_failure(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    failed: FailedWork,
    action: RecoveryAction,
) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    tracing::debug!(
        target: "forge::record", event_name = "provider.recovery.decision",
        session_id, step, recovery = ?action, state = ?runner.provider.state,
    );
    let block_reason = match action {
        RecoveryAction::Block(BlockReason::Storage) => {
            runner.queue.commands.retention_failed(session_id, step);
            Some(
                "Forge could not confirm the saved outcome. Work may have run. Check the workspace and reopen the session from /sessions.",
            )
        }
        RecoveryAction::Block(BlockReason::Host) => {
            let reason = "Forge could not verify host cleanup. Work may have run. Check the workspace, then reopen the session from /sessions.";
            let failure = runner.provider.failure_reason().unwrap_or(reason);
            runner.provider
                .restart
                .block(ProviderLifecycleError::SessionUnavailable(
                    failure.to_owned(),
                ));
            Some(reason)
        }
        RecoveryAction::Keep | RecoveryAction::Interrupt | RecoveryAction::ReplaceSession => None,
    };
    if block_reason.is_some()
        || runner.provider.failed()
        || runner.queue.commands.storage_unavailable()
    {
        runner.provider.retain_failed_work(failed);
        tracing::warn!(
            session_id,
            step,
            recovery = ?action,
            "provider recovery blocked by owner failure"
        );
        runner.provider
            .fail(services, block_reason.unwrap_or(SESSION_FAILED));
        return;
    }
    let RecoveryAction::ReplaceSession = action else {
        drop(failed);
        if runner.provider.state == ProviderState::Stopping && runner.cleanup.is_idle() {
            runner.provider.resume(services);
        }
        return;
    };
    if runner.provider.retain_failed_work(failed) && !services.binding_lost() {
        handlers::exchange::reject_queued_turn(runner, "the provider is restarting after a failure", env, step);
    }
    request_recovery(runner, env, step);
}

/// Reopen a session whose binding has been retired by the instance registry.
pub(in crate::session::run) fn recover_after_binding_loss(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
) {
    tracing::info!(session_id = %env.session_id, step, "native session binding lost");
    request_recovery(runner, env, step);
}

fn request_recovery(runner: &mut SessionLoop, env: &SessionContext, step: u64) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    if runner.provider.restart.is_closing() {
        return;
    }
    if let Some(first) = runner
        .provider
        .restart
        .request_after_failure(services.provider_events.current(), step)
    {
        tracing::debug!(
            target: "forge::record", event_name = "provider.recovery.joined",
            session_id, step, recovery_step = first,
        );
        return;
    }
    tracing::warn!(
        target: "forge::record", event_name = "provider.recovery.requested",
        session_id, step,
    );
    // An affected turn still owns its local settlement while the old instance is disposed.
    // The lost binding already prevents new provider work.
    if !services.provider_events.current().binding_lost() || runner.running_input.is_none() {
        runner.provider.begin_restart(services);
    } else {
        services.provider_slot.pause();
    }
}

/// Reopen execution after the provider restarted, and release the failed turn it replaced.
pub(in crate::session::run) fn restart_succeeded(provider: &mut ProviderConnection, env: &SessionContext, step: u64) {
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    tracing::info!(
        target: "forge::record", event_name = "provider.recovery.finished",
        session_id, step, recovery_step = provider.restart.failure_step(), succeeded = true,
    );
    if provider.restart.active() {
        provider.restart.finish(Ok(()));
    }
    if let Some(FailedWork::Turn(input)) = provider.failed_work.take() {
        tracing::debug!(session_id, step, work_id = %input.id, "retired failed turn after restart");
    }
    services.cancellation.arm();
    provider.resume(services);
}

/// Stop execution for the session's lifetime after a provider restart failed, and report it.
pub(in crate::session::run) fn restart_failed(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    error: crate::session::provider_lifecycle::ProviderLifecycleError,
) {
    tracing::error!(
        target: "forge::record", event_name = "provider.recovery.finished",
        session_id = %env.session_id, step, recovery_step = runner.provider.restart.failure_step(),
        succeeded = false, %error,
    );
    if matches!(
        error,
        crate::session::provider_lifecycle::ProviderLifecycleError::SessionClosed
    ) {
        handlers::exchange::reject_queued_turn(runner, "the session closed", env, step);
        runner.provider.restart.finish(Err(error));
        runner.provider.fail(&env.services, SESSION_FAILED);
        return;
    }
    let SessionContext {
        session_id,
        services,
        ..
    } = env;
    services.view.session_cache.mark_configuration_uncertain();
    // Prompts waiting on this recovery, and every later command and prompt, fail with this
    // cause rather than a generic one.
    let reason = format!(
        "The provider stopped and could not be restarted ({error}). Select the session in /sessions and press Enter to reopen it."
    );
    handlers::exchange::reject_queued_turn(runner, "the provider could not be restarted", env, step);
    runner.provider.restart.finish(Err(
        crate::session::provider_lifecycle::ProviderLifecycleError::SessionUnavailable(
            reason.clone(),
        ),
    ));
    let event = forge_protocol::message::SessionEvent::new(
        session_id.clone(),
        forge_protocol::contract::SessionEventName::ProviderEvent,
        crate::session::event::ProviderDiagnostic {
            code: Some("provider_restart_failed"),
            text: &reason,
            data: None,
        },
    )
    .expect("provider diagnostic is serializable");
    runner.provider.fail(services, reason);
    let _ = services.editor.send(event);
}
