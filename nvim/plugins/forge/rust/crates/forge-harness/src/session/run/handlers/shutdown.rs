//! Apply shutdown wakes for the session loop.

use super::super::*;

impl SessionLoop {
    /// Apply one shutdown fact.
    pub(in crate::session::run) async fn shutdown_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        foreground_status: &TurnStatus,
        wake: crate::session::shutdown::ShutdownEvent,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let Self { shutdown, .. } = self;
        let progress = shutdown
            .as_mut()
            .expect("shutdown event requires a shutdown in progress")
            .update(
                wake,
                foreground_status.clone(),
                &mut *live.lock().await,
                services,
            );
        if let Some(input) = progress.input {
            publish_input_update(&input, services, session_id, step);
        }
        for event in progress.events {
            let _ = retain_publication(event, services, session_id, step);
        }
        let needs_retry = shutdown.as_ref().is_some_and(|shutdown| shutdown.needs_retry());
        if let Some(failure) = progress.failure {
            let reason = match failure {
                StopError::Domain(error) => {
                    format!("{error:#}")
                }
                failure => failure.to_string(),
            };
            if needs_retry {
                services.shutdown_failure.send_replace(Some(reason.clone()));
            } else if let Some(shutdown) = shutdown {
                shutdown.last_failure = Some(reason.clone());
            }
            let event = forge_protocol::message::SessionEvent::new(
                session_id.clone(),
                forge_protocol::contract::SessionEventName::ProviderEvent,
                crate::session::notification::ProviderDiagnostic {
                    code: Some("shutdown_failed"),
                    text: &reason,
                    data: None,
                },
            )
            .expect("provider diagnostic is serializable");
            let _ = retain_publication(event, services, session_id, step);
        } else if needs_retry {
            let cause = shutdown
                .as_mut()
                .and_then(|shutdown| shutdown.last_failure.take())
                .unwrap_or_else(|| "Shutdown could not commit.".into());
            services.shutdown_failure.send_replace(Some(format!(
                "{cause} Session work was collected. Retry closing the session."
            )));
        }
        WakeEnd::Finished
    }

    /// Retry shutdown collection after it reported progress.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn shutdown_retry_wake(
        &mut self,
        env: &SessionContext,
    ) -> WakeEnd {
        let SessionContext { services, .. } = env;
        if let Some(shutdown) = self.shutdown.as_mut() {
            shutdown.retry(services);
        }
        WakeEnd::Finished
    }
}
