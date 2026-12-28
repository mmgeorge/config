//! Register commands and deliver typed replies to their originating requests.

use {
  crate::{message::{ProtocolError, Response}, outbound},
  serde::Serialize,
  std::{pin::Pin, sync::Arc},
};

/// Let generated dispatch use the handler's result types through local aliases.
pub trait CommandResult {
  type Error;
}

impl<T, E> CommandResult for Result<T, E> {
  type Error = E;
}

/// Hold a command result until the caller supplies its request ID.
#[derive(Debug)]
pub struct CommandOutput(Result<Box<serde_json::value::RawValue>, ProtocolError>);

impl CommandOutput {
  pub fn encode(value: impl Serialize) -> Result<Self, DeliveryError> {
    Ok(Self(Ok(serde_json::value::to_raw_value(&value)?)))
  }

  pub fn failure(code: impl Into<String>, message: impl Into<String>) -> Self {
    Self(Err(ProtocolError::new(code, message)))
  }

  pub fn failure_with_details(
    code: impl Into<String>,
    message: impl Into<String>,
    details: impl Serialize,
  ) -> Result<Self, DeliveryError> {
    Ok(Self(Err(ProtocolError::new(code, message).with_details(details)?)))
  }

  /// Bind the result to the originating request once, at delivery.
  pub async fn send(self, id: u64, sender: &outbound::Sender) -> Result<(), DeliveryError> {
    sender.send(Response::from_outcome(id, self.0)).await?;
    Ok(())
  }
}

/// Work that the connection can spawn after decoding and any ordered setup.
pub type CommandTask<E> = Pin<Box<dyn Future<Output = Result<(), E>> + Send>>;

/// Decode and reserve work synchronously in the order the editor sent requests.
pub type Handler<E> = Box<
  dyn Fn(RequestContext, crate::message::Request) -> Result<CommandTask<E>, E>
    + Send
    + Sync,
>;

/// Register a service's commands once while the host builds its router.
pub trait Commands<E> {
  fn register(self: Arc<Self>, add: impl FnMut(&'static str, Handler<E>));
}

/// Borrow request metadata and progress delivery until the command replies.
pub struct RequestContext {
  id: u64,
  session_id: Option<String>,
  sender: outbound::Sender,
}

#[derive(Debug, thiserror::Error)]
pub enum DeliveryError {
  #[error(transparent)]
  Encode(#[from] serde_json::Error),
  #[error(transparent)]
  Send(#[from] std::io::Error),
}

impl RequestContext {
  pub fn new(id: u64, session_id: Option<String>, sender: outbound::Sender) -> Self {
    Self { id, session_id, sender }
  }

  /// Consume the context to send the command's typed result once.
  pub async fn reply(self, value: impl Serialize) -> Result<(), DeliveryError> {
    CommandOutput::encode(value)?.send(self.id, &self.sender).await
  }

  pub fn into_parts(self) -> (u64, Option<String>, outbound::Sender) {
    (self.id, self.session_id, self.sender)
  }

  pub fn id(&self) -> u64 {
    self.id
  }

  pub fn session_id(&self) -> Option<&str> {
    self.session_id.as_deref()
  }

  pub fn sender(&self) -> &outbound::Sender {
    &self.sender
  }
}
