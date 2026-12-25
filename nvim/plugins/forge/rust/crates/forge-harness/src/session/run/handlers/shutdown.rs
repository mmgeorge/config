//! Apply shutdown wakes for the session loop.

use super::super::*;

impl SessionLoop {
    /// Apply one shutdown fact.
    pub(in crate::session::run) async fn shutdown_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        input_status: &TurnStatus,
        wake: crate::session::shutdown::ShutdownEvent,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let Self { shutdown, scheduled_input, .. } = self;
        let progress = shutdown
            .as_mut()
            .expect("shutdown event requires a shutdown in progress")
            .update(
                wake,
                input_status.clone(),
                &mut *live.lock().await,
                services,
            );
        let mut stop_events = progress.stop_events.into_iter();
        drain_stop_events(scheduled_input.as_mut(), || stop_events.next());
        if let Some(input) = progress.input {
            if let Err(error) = services.editor.send_input_update(&input) {
                tracing::warn!(session_id, step, %error, "could not send input queue change");
            }
        }
        for event in progress.events {
            let _ = services.editor.send(event);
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
                crate::session::event::ProviderDiagnostic {
                    code: Some("shutdown_failed"),
                    text: &reason,
                    data: None,
                },
            )
            .expect("provider diagnostic is serializable");
            let _ = services.editor.send(event);
        } else if needs_retry {
            let cause = shutdown
                .as_mut()
                .and_then(|shutdown| shutdown.last_failure.take())
                .unwrap_or_else(|| "Shutdown could not commit.".into());
            services.shutdown_failure.send_replace(Some(format!(
                "{cause} Session work was collected. Retry closing the session."
            )));
        }
    }

    /// Retry shutdown collection after it reported progress.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn shutdown_retry_wake(
        &mut self,
        env: &SessionContext,
    ) {
        let SessionContext { services, .. } = env;
        if let Some(shutdown) = self.shutdown.as_mut() {
            shutdown.retry(services);
        }
    }
}
