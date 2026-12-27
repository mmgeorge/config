//! Register commands and deliver typed replies to their originating requests.

use {
  crate::{message::{ProtocolError, Response}, outbound::MessageSender},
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

type Payload = Result<Box<serde_json::value::RawValue>, ProtocolError>;

/// Control responses reserve capacity to unblock a waiting session.
#[derive(Debug)]
pub enum CommandOutput {
  Standard(Payload),
  Control(Payload),
}

impl CommandOutput {
  pub fn encode(value: impl Serialize) -> Result<Self, DeliveryError> {
    Ok(Self::Standard(Ok(serde_json::value::to_raw_value(&value)?)))
  }

  pub fn control(value: impl Serialize) -> Result<Self, DeliveryError> {
    Ok(Self::Control(Ok(serde_json::value::to_raw_value(&value)?)))
  }

  pub fn failure(code: impl Into<String>, message: impl Into<String>) -> Self {
    Self::Standard(Err(ProtocolError::new(code, message)))
  }

  pub fn control_failure(code: impl Into<String>, message: impl Into<String>) -> Self {
    Self::Control(Err(ProtocolError::new(code, message)))
  }

  pub fn control_failure_with_details(
    code: impl Into<String>,
    message: impl Into<String>,
    details: impl Serialize,
  ) -> Result<Self, DeliveryError> {
    Ok(Self::Control(Err(ProtocolError::new(code, message).with_details(details)?)))
  }

  /// Bind the result to the originating request once, at delivery.
  pub async fn send(self, id: u64, sender: &MessageSender) -> Result<(), DeliveryError> {
    match self {
      Self::Standard(payload) => sender.send_response(Response::from_outcome(id, payload)).await?,
      Self::Control(payload) => sender.send_control_response(Response::from_outcome(id, payload)).await?,
    }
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
  sender: MessageSender,
}

#[derive(Debug, thiserror::Error)]
pub enum DeliveryError {
  #[error(transparent)]
  Encode(#[from] serde_json::Error),
  #[error(transparent)]
  Send(#[from] std::io::Error),
}

impl RequestContext {
  pub fn new(id: u64, session_id: Option<String>, sender: MessageSender) -> Self {
    Self { id, session_id, sender }
  }

  /// Consume the context to send the command's typed result once.
  pub async fn reply(self, value: impl Serialize) -> Result<(), DeliveryError> {
    CommandOutput::encode(value)?.send(self.id, &self.sender).await
  }

  pub fn into_parts(self) -> (u64, Option<String>, MessageSender) {
    (self.id, self.session_id, self.sender)
  }

  pub fn id(&self) -> u64 {
    self.id
  }

  pub fn session_id(&self) -> Option<&str> {
    self.session_id.as_deref()
  }

  pub fn sender(&self) -> &MessageSender {
    &self.sender
  }
}
