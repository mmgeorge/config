//! Admit commands and deliver control requests to the session loop.

use {
  super::*,
  crate::session::{
    provider_lifecycle::{ProviderInitialization, ProviderLifecycleError},
    provider::threads::EventQueue,
  },
  tokio::sync::oneshot,
};
#[cfg(test)]
use crate::session::{
  command::{Command, CommandId},
  command_records::CommandRecord,
};

impl Session {
  /// Release the next RPC before waiting for the receipt or committed result.
  pub(in crate::harness::sessions) async fn submit_command(
    &self,
    request: Arc<CommandRequest>,
    messages: Option<outbound::Sender>,
    turn: crate::session::RequestTurn,
  ) -> Result<CommandResult, ExecuteCommandError> {
    let (reply, response) = oneshot::channel();
    let receipt =
      self.state.enqueue_command(&self.inbox, request, messages.is_some(), Some(reply))?;
    drop(turn);
    if let (Some(output), Some(receipt)) = (messages, receipt) {
      let _ = output.send(receipt).await;
    }
    response.await.map_err(|_| ExecuteCommandError::ReplyLost)?
  }

  /// Close intake and let admitted work settle before the driver ends.
  pub(crate) async fn close_intake(&self) {
    self.shutdown_retry.notify_one();
    let _ = self.inbox.send(InboxEvent::Close).await;
  }

  /// Get a non-owning handle for scoped question callbacks.
  pub(crate) fn question_events(&self) -> crate::session::QuestionEvents {
    self.question_events.clone()
  }

  /// Settle initialization through the owner and attach output for either
  /// outcome.
  pub(crate) async fn initialize_provider(
    &self,
    initialized: Result<ProviderInitialization, ProviderLifecycleError>,
  ) -> Result<(), ProviderLifecycleError> {
    let (reply, response) = oneshot::channel();
    self
      .inbox
      .send(InboxEvent::ProviderInitialized { initialized, reply })
      .await
      .map_err(|_| ProviderLifecycleError::SessionClosed)?;
    response.await.map_err(|_| ProviderLifecycleError::SessionClosed)?
  }

  /// Enqueue a recovery of the selected observation generation and return its
  /// pending result.
  ///
  /// The session has queued the request when this returns, ahead of any event
  /// the caller sends afterwards, so a caller that must not wait for the
  /// recovery can still order its own command behind it.
  pub(super) async fn recover_provider_events(
    &self,
    queue: Arc<EventQueue>,
  ) -> Result<
    impl std::future::Future<Output = Result<(), ProviderLifecycleError>> + Send + 'static,
    ProviderLifecycleError,
  > {
    let (reply, response) = oneshot::channel();
    self
      .inbox
      .send(InboxEvent::RecoverListener { queue, reply })
      .await
      .map_err(|_| ProviderLifecycleError::SessionClosed)?;
    Ok(async move {
      response
        .await
        .map_err(|_| ProviderLifecycleError::ListenerUnavailable)?
    })
  }

  /// Queue a typed command and wait for its committed result.
  /// Dropping the caller's wait does not cancel an admitted command.
  #[cfg(test)]
  pub(crate) async fn execute_unidentified(
    &self,
    command: Command,
  ) -> Result<CommandResult, ExecuteCommandError> {
    let id =
      CommandId::new(uuid::Uuid::new_v4().to_string()).expect("generated command UUID is nonempty");
    self
      .submit_command(Arc::new(CommandRequest { id, command }), None, None)
      .await
  }

  /// Queue an output command with its original ID so retries reuse the recorded
  /// result.
  #[cfg(test)]
  pub(crate) async fn execute_identified(
    &self,
    request: impl Into<Arc<CommandRequest>>,
    messages: outbound::Sender,
  ) -> Result<CommandResult, ExecuteCommandError> {
    self.submit_command(request.into(), Some(messages), None).await
  }

  /// Read a command after the session loop has handled every earlier event.
  #[cfg(test)]
  pub(crate) async fn command_status(
    &self,
    id: CommandId,
  ) -> Result<Option<CommandRecord>, ExecuteCommandError> {
    let (reply, response) = oneshot::channel();
    self
      .inbox
      .try_send(InboxEvent::Status { id, reply })
      .map_err(crate::session::session_queue::inbox_error)?;
    response.await.map_err(|_| ExecuteCommandError::ReplyLost)?
  }
}
