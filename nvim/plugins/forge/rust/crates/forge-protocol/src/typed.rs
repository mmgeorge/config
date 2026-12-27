//! Bind an incoming request to its single reply destination.

use {
  crate::{RpcRequest, message::Response, outbound::MessageSender},
  serde::Serialize,
  std::{marker::PhantomData, pin::Pin, sync::Arc},
};

/// Let generated dispatch use the handler's result types through local aliases.
pub trait CommandResult {
  type Response;
  type Error;
}

impl<T, E> CommandResult for Result<T, E> {
  type Response = T;
  type Error = E;
}

/// Work that the connection can spawn after decoding and any ordered setup.
pub type CommandTask<E> = Pin<Box<dyn Future<Output = Result<(), E>> + Send>>;

/// Decode and reserve work synchronously in the order the editor sent requests.
pub type Handler<E> = Box<
  dyn Fn(Option<String>, crate::message::Request, MessageSender) -> Result<CommandTask<E>, E>
    + Send
    + Sync,
>;

/// Register a service's commands once while the host builds its router.
pub trait Commands<E> {
  fn register(self: Arc<Self>, add: impl FnMut(&'static str, Handler<E>));
}

/// An owned request paired with its declared success type.
pub struct Message<R, T = <R as RpcRequest>::Response> {
  request: R,
  reply: Responder<T>,
}

/// Consume the destination when sending a result, even if delivery fails.
pub struct Responder<T> {
  context: RequestContext,
  response: PhantomData<fn(T)>,
}

/// Access progress delivery and request metadata without consuming the final reply.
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

impl<R, T> Message<R, T> {
  pub fn new(id: u64, session_id: Option<String>, request: R, sender: MessageSender) -> Self {
    Self { request, reply: Responder::new(id, session_id, sender) }
  }

  pub fn request(&self) -> &R {
    &self.request
  }

  /// Move parameters into a service without cloning them.
  pub fn into_parts(self) -> (R, Responder<T>) {
    (self.request, self.reply)
  }

  pub async fn reply(self, result: T) -> Result<(), DeliveryError>
  where
    T: Serialize,
  {
    self.reply.send(result).await
  }
}

impl<T> Responder<T> {
  /// Bind an already decoded operation to its originating editor.
  pub fn new(id: u64, session_id: Option<String>, sender: MessageSender) -> Self {
    Self { context: RequestContext { id, session_id, sender }, response: PhantomData }
  }

  pub fn context(&self) -> &RequestContext {
    &self.context
  }

  pub fn id(&self) -> u64 {
    self.context.id
  }

  pub fn session_id(&self) -> Option<&str> {
    self.context.session_id.as_deref()
  }

  pub fn sender(&self) -> &MessageSender {
    &self.context.sender
  }

  pub async fn fail(self, code: impl Into<String>, message: impl Into<String>) -> Result<(), DeliveryError> {
    self.context.sender.send_response(Response::failure(self.context.id, code, message)).await?;
    Ok(())
  }

  pub async fn fail_control(self, code: impl Into<String>, message: impl Into<String>) -> Result<(), DeliveryError> {
    self.context.sender.send_control_response(Response::failure(self.context.id, code, message)).await?;
    Ok(())
  }

  pub async fn fail_control_with_details(
    self,
    code: impl Into<String>,
    message: impl Into<String>,
    details: impl Serialize,
  ) -> Result<(), DeliveryError> {
    let response = Response::failure_with_details(self.context.id, code, message, details)?;
    self.context.sender.send_control_response(response).await?;
    Ok(())
  }

  /// Use reserved capacity for replies that unblock an active session.
  pub async fn send_control(self, result: T) -> Result<(), DeliveryError>
  where
    T: Serialize,
  {
    let response = Response::success(self.context.id, result)?;
    self.context.sender.send_control_response(response).await?;
    Ok(())
  }

  pub async fn send(self, result: T) -> Result<(), DeliveryError>
  where
    T: Serialize,
  {
    let response = Response::success(self.context.id, result)?;
    self.context.sender.send_response(response).await?;
    Ok(())
  }
}

impl RequestContext {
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
