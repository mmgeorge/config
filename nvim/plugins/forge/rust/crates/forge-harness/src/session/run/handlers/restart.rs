//! Apply provider restart wakes, and own the transitions into and out of a restart.

use super::super::*;
use crate::session::provider_lifecycle::ProviderLifecycleError;

impl SessionLoop {
    /// Apply one provider restart fact.
    pub(in crate::session::run) async fn listener_recovered(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: crate::session::provider::recovery::RecoveryEvent,
    ) {
        let SessionContext { live, services, .. } = env;
        if self.queue.commands.storage_unavailable() {
            self.provider
                .restart
                .block(ProviderLifecycleError::StateUnavailable);
            self.provider.fail(services, SESSION_FAILED);
        }
        let result = {
            let mut live = live.lock().await;
            self.provider.restart.apply(wake, &mut live, services)
        };
        match result {
            Ok(true) => {
                let catalog = { live.lock().await.provider_session_settings() };
                match catalog {
                    Ok(catalog) => {
                        services.provider.publish(catalog).await;
                        self.restart_succeeded(env, step);
                    }
                    Err(_) => self.restart_failed(
                        env,
                        step,
                        crate::session::provider_lifecycle::ProviderLifecycleError::StateUnavailable,
                    ),
                }
            }
            Ok(false) => {}
            Err(error) => self.restart_failed(env, step, error),
        }
    }

    /// Release collected work, block on storage loss, or replace an unsafe provider.
    ///
    /// A failed turn or stop can leave native state the owner never observed, so the owner
    /// replaces the provider generation before any later command or turn runs. The failed work
    /// stays retained until that replacement succeeds. Queued turns fail now, because the
    /// restart starts only once the owner is idle and they cannot start while it waits.
    pub(in crate::session::run) fn recover_after_failure(
        &mut self,
        env: &SessionContext,
        step: u64,
        failed: FailedWork,
        action: FailureAction,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        tracing::debug!(
            target: "forge::record", event_name = "provider.recovery.decision",
            session_id, step, recovery = ?action, state = ?self.provider.state,
        );
        let block_reason = match action {
            FailureAction::Block(BlockReason::Storage) => {
                self.queue.commands.retention_failed(session_id, step);
                Some(
                    "Forge could not confirm the saved outcome. Work may have run. Check the workspace and reopen the session from /sessions.",
                )
            }
            FailureAction::Block(BlockReason::Host) => {
                let reason = "Forge could not verify host cleanup. Work may have run. Check the workspace, then reopen the session from /sessions.";
                let failure = self.provider.failure_reason().unwrap_or(reason);
                self.provider
                    .restart
                    .block(ProviderLifecycleError::SessionUnavailable(
                        failure.to_owned(),
                    ));
                Some(reason)
            }
            FailureAction::Keep | FailureAction::Interrupt | FailureAction::ReplaceSession => None,
        };
        if block_reason.is_some()
            || self.provider.failed()
            || self.queue.commands.storage_unavailable()
        {
            self.provider.retain_failed_work(failed);
            tracing::warn!(
                session_id,
                step,
                recovery = ?action,
                "provider recovery blocked by owner failure"
            );
            self.provider
                .fail(services, block_reason.unwrap_or(SESSION_FAILED));
            return;
        }
        let FailureAction::ReplaceSession = action else {
            drop(failed);
            if self.provider.state == ProviderState::Stopping && self.cleanup.is_idle() {
                self.provider.resume(services);
            }
            return;
        };
        if self.provider.retain_failed_work(failed) && !services.binding_lost() {
            if let Some(input) = self.queued_input.take() {
                input.reject(
                    "the provider is restarting after a failure",
                    &env.session_id,
                    step,
                );
            }
        }
        self.request_recovery(env, step);
    }

    /// Reopen a session whose binding has been retired by the instance registry.
    pub(in crate::session::run) fn recover_after_binding_loss(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) {
        tracing::info!(session_id = %env.session_id, step, "native session binding lost");
        self.request_recovery(env, step);
    }

    fn request_recovery(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        if self.provider.restart.is_closing() {
            return;
        }
        if let Some(first) = self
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
        if !services.provider_events.current().binding_lost() || self.running_input.is_none() {
            self.provider.begin_restart(services);
        } else {
            services.provider_slot.pause();
        }
    }

    /// Reopen execution after the provider restarted, and release the failed turn it replaced.
    pub(in crate::session::run) fn restart_succeeded(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        tracing::info!(
            target: "forge::record", event_name = "provider.recovery.finished",
            session_id, step, recovery_step = self.provider.restart.failure_step(), succeeded = true,
        );
        if self.provider.restart.active() {
            self.provider.restart.finish(Ok(()));
        }
        if let Some(FailedWork::Turn(input)) = self.provider.failed_work.take() {
            tracing::debug!(session_id, step, work_id = %input.id, "retired failed turn after restart");
        }
        services.cancellation.arm();
        self.provider.resume(services);
    }

    /// Stop execution for the session's lifetime after a provider restart failed, and report it.
    pub(in crate::session::run) fn restart_failed(
        &mut self,
        env: &SessionContext,
        step: u64,
        error: crate::session::provider_lifecycle::ProviderLifecycleError,
    ) {
        tracing::error!(
            target: "forge::record", event_name = "provider.recovery.finished",
            session_id = %env.session_id, step, recovery_step = self.provider.restart.failure_step(),
            succeeded = false, %error,
        );
        if matches!(
            error,
            crate::session::provider_lifecycle::ProviderLifecycleError::SessionClosed
        ) {
            if let Some(input) = self.queued_input.take() {
                input.reject("the session closed", &env.session_id, step);
            }
            self.provider.restart.finish(Err(error));
            self.provider.fail(&env.services, SESSION_FAILED);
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
        if let Some(input) = self.queued_input.take() {
            input.reject("the provider could not be restarted", &env.session_id, step);
        }
        self.provider.restart.finish(Err(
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
        self.provider.fail(services, reason);
        let _ = services.editor.send(event);
    }
}
