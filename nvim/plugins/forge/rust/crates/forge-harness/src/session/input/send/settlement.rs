//! Events published when a send ends.

use {
  crate::session::{
    OutputUpdate, SessionRuntime, event::ProviderDiagnostic, provider::ProviderError,
    context::SessionContext,
  },
  forge_protocol::{contract::SessionEventName, message::SessionEvent},
};

/// Tell the editor that a steer never reached the provider.
pub(super) fn steering_failed(services: &SessionContext, error: &ProviderError) -> OutputUpdate {
  SessionEvent::new(
    services.view.session_id().into(),
    SessionEventName::ProviderEvent,
    ProviderDiagnostic {
      code: Some("input_steering_failed"),
      text: &error.to_string(),
      data: None,
    },
  )
  .expect("provider diagnostic is serializable")
  .into()
}

/// Publish the task state after the provider accepts its input.
pub(super) fn task_accepted(session: &SessionRuntime, services: &SessionContext) -> Option<OutputUpdate> {
  let snapshot = match session.live_snapshot() {
    Ok(snapshot) => snapshot,
    Err(error) => {
      tracing::warn!(%error, "failed to publish accepted task input");
      return None;
    },
  };
  Some(
    SessionEvent::new(
      services.view.session_id().into(),
      SessionEventName::SessionChanged,
      crate::session::event::EventDetails::Session {
        snapshot: &snapshot,
      },
    )
    .expect("session event is serializable")
    .into(),
  )
}
