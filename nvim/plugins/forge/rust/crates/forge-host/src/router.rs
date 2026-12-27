//! Map wire methods to the handlers installed for one editor.

use {
  crate::{
    HostError,
    error::{Context, Result},
    rpc::{IncomingRequest, record_failure},
  },
  forge_protocol::{Commands, Handler, RequestContext, outbound::MessageSender},
  std::{collections::HashMap, sync::Arc},
};

#[derive(Default)]
pub(crate) struct Router {
  handlers: HashMap<&'static str, Handler<HostError>>,
}

impl Router {
  pub(crate) fn install(&mut self, service: Arc<impl Commands<HostError>>) {
    service.register(|method, handler| self.register(method, handler));
  }

  pub(crate) fn register(&mut self, method: &'static str, handler: Handler<HostError>) {
    assert!(
      self.handlers.insert(method, handler).is_none(),
      "duplicate Forge command: {method}"
    );
  }

  /// Reserve work in wire order before the connection spawns the returned task.
  pub(crate) fn dispatch(
    &self,
    incoming: IncomingRequest,
    sender: &MessageSender,
  ) -> Result<impl Future<Output = ()> + Send + use<>> {
    let IncomingRequest {
      session_id,
      request,
    } = incoming;
    if request.method == "host.initialize" {
      return Err(HostError::Rejected("Forge host is already initialized".into()));
    }
    let handler = self
      .handlers
      .get(request.method.as_str())
      .context("unknown Forge method")?;
    let id = request.id;
    let context = RequestContext::new(id, session_id, sender.clone());
    let task = handler(context, request)?;
    let sender = sender.clone();
    Ok(async move {
      let Err(error) = task.await else { return };
      // A failed send must never produce a second response.
      if error.delivery_failed() {
        return Self::log_delivery_failure(id, error);
      }
      let response = error.failure_response(id);
      record_failure(&response, "ipc.request.failed");
      if let Err(error) = sender.send_response(response).await {
        Self::log_delivery_failure(id, error);
      }
    })
  }

  fn log_delivery_failure(id: u64, error: impl std::fmt::Display) {
    tracing::warn!(
      target: "forge::record",
      event_name = "ipc.response.delivery_failed",
      request_id = id,
      direction = "outgoing",
      %error,
    );
  }
}
