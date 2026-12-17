//! Apply shutdown wakes for the exchange driver loop.

use super::super::*;

impl ExchangeDriver {
    /// Apply one shutdown fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn shutdown_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: crate::exchange::shutdown::ShutdownEvent,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            session_id,
            services,
            ..
        } = env;
        let DriverState { shutdown, .. } = state;
        let event = wake;
        let progress = shutdown
            .as_mut()
            .expect("shutdown evidence retains its collection owner")
            .update(
                event,
                foreground_status.clone(),
                &mut *broker.lock().await,
                services,
            );
        if let Some(input) = progress.input {
            publish_input_observation(input, None, services, session_id, step);
        }
        for event in progress.events {
            let _ = retain_publication(event, None, services, session_id, step);
        }
        let needs_retry = shutdown.as_ref().is_some_and(|owner| owner.needs_retry());
        if let Some(failure) = progress.failure {
            let reason = match failure {
                TransitionFailure::Domain(error) => {
                    crate::provider::lifecycle_error::display(&error)
                }
                failure => failure.to_string(),
            };
            if needs_retry {
                services.shutdown_failure.send_replace(Some(reason.clone()));
            } else if let Some(owner) = shutdown {
                owner.last_failure = Some(reason.clone());
            }
            let event = forge_protocol::message::SessionEvent::new(
                session_id.clone(),
                forge_protocol::contract::SessionEventName::ProviderEvent,
                crate::exchange::notification::ProviderDiagnostic {
                    code: Some("shutdown_failed"),
                    text: &reason,
                    data: None,
                },
            )
            .expect("provider diagnostic is serializable");
            let _ = retain_publication(event, None, services, session_id, step);
        } else if needs_retry {
            let cause = shutdown.as_mut().and_then(|owner| owner.last_failure.take())
                .unwrap_or_else(|| "Shutdown could not commit.".into());
            services.shutdown_failure.send_replace(Some(format!(
                "{cause} Session work was collected. Retry session termination."
            )));
        }
        WakeEnd::Finished
    }

    /// Retry shutdown collection after it reported progress.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn shutdown_retry_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        _update_step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
    ) -> WakeEnd {
        let DriverEnv { services, .. } = env;
        let DriverState { shutdown, .. } = state;
        {
            {
                if let Some(shutdown) = shutdown.as_mut() {
                    shutdown.retry(services);
                }
            }
        }
        WakeEnd::Finished
    }
}
