//! Own scheduling and shared state for the lifetime of the session loop.

use std::sync::Arc;

/// Bind one running loop to its live state and operation handles.
pub(crate) struct SessionContext {
  pub(crate) live: Arc<tokio::sync::Mutex<super::Session>>,
  pub(super) session_id: String,
  /// Report a shutdown failure that requires an explicit retry.
  pub(crate) shutdown_failure: tokio::sync::watch::Sender<Option<String>>,
  /// Send ordered session events through the editor connection.
  pub(crate) output: Arc<super::SessionOutput>,
  pub(crate) view: Arc<super::SessionView>,
  /// Single provider turn slot.
  pub(crate) provider_slot: Arc<crate::session::provider_slot::ProviderSlot>,
  /// Serialize commands that require exclusive access.
  pub(crate) command_lock: Arc<tokio::sync::Semaphore>,
  /// Cancellation signal for the current turn.
  pub(crate) cancellation: Arc<crate::session::TurnCancellation>,
}

impl SessionContext {
  /// Prepare the loop before the host publishes its handle.
  pub(crate) fn new(session: super::Session) -> Self {
    let view = session.view();
    Self {
      session_id: view.session_id().to_owned(),
      view,
      output: session.output.clone(),
      cancellation: session.turn_cancellation(),
      provider_slot: Arc::new(super::provider_slot::ProviderSlot::new()),
      command_lock: Arc::new(tokio::sync::Semaphore::new(1)),
      shutdown_failure: tokio::sync::watch::Sender::new(None),
      live: Arc::new(tokio::sync::Mutex::new(session)),
    }
  }

  pub(crate) fn get<T: super::service::Service>(&self) -> &Arc<T> {
    self.view.get::<T>()
  }
}

impl Drop for SessionContext {
  fn drop(&mut self) {
    // Host handles can outlive the loop, including after a task abort.
    self.output.close();
  }
}
