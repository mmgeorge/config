//! Apply provider restart wakes, and own the transitions into and out of a restart.

use super::super::*;
use crate::exchange::provider_lifecycle::ProviderLifecycleFailure;

impl ExchangeDriver {
    /// Apply one provider restart fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn observation_recovery_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: crate::exchange::observation_recovery::RecoveryEvent,
    ) -> WakeEnd {
        let DriverEnv {
            broker, services, ..
        } = env;
        if self.commands.storage_unavailable() {
            self.observation_recovery
                .block(ProviderLifecycleFailure::StateUnavailable);
            self.execution_fail(services);
        }
        let result = {
            let mut broker = broker.lock().await;
            self.observation_recovery.apply(wake, &mut broker, services)
        };
        match result {
            Ok(true) => {
                let catalog = { broker.lock().await.provider_catalog_request() };
                match catalog {
                    Ok(catalog) => {
                        services.catalog_publish(catalog).await;
                        self.restart_succeeded(env, state, step);
                    }
                    Err(_) => self.restart_failed(
                        env,
                        state,
                        step,
                        crate::exchange::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable,
                    ),
                }
            }
            Ok(false) => {}
            Err(error) => self.restart_failed(env, state, step, error),
        }
        WakeEnd::Finished
    }

    /// Release collected work, block on storage loss, or replace an unsafe provider.
    ///
    /// A failed turn or stop can leave native state the owner never observed, so the owner
    /// replaces the provider generation before any later command or turn runs. The failed work
    /// stays retained until that replacement succeeds. Queued turns fail now, because the
    /// restart starts only once the owner is idle and they cannot start while it waits.
    pub(in crate::exchange::driver) fn recover_after_failure(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        failed: FailedWork,
        recovery: Recovery,
    ) {
        let DriverEnv {
            session_id,
            services,
            ..
        } = env;
        tracing::debug!(
            target: "forge::record", event_name = "provider.recovery.decision",
            session_id, step, ?recovery, state = ?self.execution_state,
        );
        if recovery == Recovery::Block(BlockReason::Storage) {
            self.failure_reason.get_or_insert_with(|| {
                "Forge could not confirm the saved outcome. Work may have run. Check the workspace and reopen the session from /sessions.".into()
            });
            self.commands.retention_failed(session_id, step);
        }
        if recovery == Recovery::Block(BlockReason::Host) {
            let reason = self.failure_reason.get_or_insert_with(|| {
                "Forge could not verify host cleanup. Work may have run. Check the workspace, then reopen the session from /sessions.".into()
            });
            self.observation_recovery
                .block(ProviderLifecycleFailure::SessionUnavailable(reason.clone()));
        }
        if recovery == Recovery::Block(BlockReason::Host)
            || self.execution_state == ExecutionState::Failed
            || self.commands.storage_unavailable()
        {
            state.retain_failed_work(failed);
            tracing::warn!(session_id, step, ?recovery, "provider recovery blocked by owner failure");
            self.execution_fail(services);
            return;
        }
        let Recovery::ReplaceSession = recovery else {
            drop(failed);
            if self.execution_state == ExecutionState::Stopping
                && state.tasks.stops.is_empty()
                && state.tasks.input_stops.is_empty()
                && state.tasks.rollbacks.is_empty()
                && state.tasks.failed_turns.is_empty()
            {
                self.execution_reopen(services);
            }
            return;
        };
        if state.retain_failed_work(failed) && !services.binding_lost() {
            queued_turns_reject(
                &mut state.pending,
                "the provider is restarting after a failure",
                env.context(step),
            );
        }
        self.request_recovery(env, state, step);
    }

    /// Reopen a session whose binding has been retired by the instance registry.
    pub(in crate::exchange::driver) fn recover_after_binding_loss(
        &mut self,
        env: &DriverEnv,
        state: &DriverState,
        step: u64,
    ) {
        tracing::info!(session_id = %env.session_id, step, "native session binding lost");
        self.request_recovery(env, state, step);
    }

    fn request_recovery(&mut self, env: &DriverEnv, state: &DriverState, step: u64) {
        let DriverEnv {
            session_id, services, ..
        } = env;
        if self.observation_recovery.is_closing() {
            return;
        }
        if let Some(first) = self.observation_recovery
            .request_after_failure(services.observer.session_events(), step)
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
        // Admission independently fences new work through the provider's lost binding state.
        if !services.observer.session_events().binding_lost() || state.foreground.is_none() {
            self.execution_restart_begin(services);
        } else {
            services.execution.fence_collection_pending();
        }
    }

    /// Reopen execution after the provider restarted, and release the failed turn it replaced.
    pub(in crate::exchange::driver) fn restart_succeeded(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
    ) {
        let DriverEnv {
            session_id,
            services,
            ..
        } = env;
        tracing::info!(
            target: "forge::record", event_name = "provider.recovery.finished",
            session_id, step, recovery_step = self.observation_recovery.failure_step(), succeeded = true,
        );
        if self.observation_recovery.active() {
            self.observation_recovery.finish(Ok(()));
        }
        if let Some(FailedWork::Turn(runtime)) = state.failed_work.take() {
            tracing::debug!(session_id, step, work_id = %runtime.id, "retired failed turn after restart");
        }
        services.cancellation.arm();
        self.execution_reopen(services);
    }

    /// Stop execution for the session's lifetime after a provider restart failed, and report it.
    pub(in crate::exchange::driver) fn restart_failed(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        error: crate::exchange::provider_lifecycle::ProviderLifecycleFailure,
    ) {
        tracing::error!(
            target: "forge::record", event_name = "provider.recovery.finished",
            session_id = %env.session_id, step, recovery_step = self.observation_recovery.failure_step(),
            succeeded = false, %error,
        );
        if matches!(
            error,
            crate::exchange::provider_lifecycle::ProviderLifecycleFailure::ControllerClosed
        ) {
            queued_turns_reject(
                &mut state.pending,
                "the session controller closed",
                env.context(step),
            );
            self.observation_recovery.finish(Err(error));
            self.execution_fail(&env.services);
            return;
        }
        let DriverEnv {
            session_id,
            services,
            ..
        } = env;
        services.tasks.mark_configuration_uncertain();
        // Prompts waiting on this recovery, and every later command and prompt, fail with this
        // cause rather than a generic one.
        let reason = format!(
            "The provider stopped and could not be restarted ({error}). Select the session in /sessions and press Enter to reopen it."
        );
        queued_turns_reject(
            &mut state.pending,
            "the provider could not be restarted",
            env.context(step),
        );
        self.observation_recovery.finish(Err(
            crate::exchange::provider_lifecycle::ProviderLifecycleFailure::SessionUnavailable(
                reason.clone(),
            ),
        ));
        self.failure_reason.get_or_insert_with(|| reason.clone());
        self.execution_fail(services);
        let event = forge_protocol::message::SessionEvent::new(
            session_id.clone(),
            forge_protocol::contract::SessionEventName::ProviderEvent,
            crate::exchange::notification::ProviderDiagnostic {
                code: Some("provider_restart_failed"),
                text: &reason,
                data: None,
            },
        )
        .expect("provider diagnostic is serializable");
        let _ = services.publications.publish(event, None);
    }
}
