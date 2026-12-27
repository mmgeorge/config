//! Map wire methods to the handlers installed for one editor.

use {
  crate::{
    HostError,
    error::{Context, Result},
    rpc::IncomingRequest,
  },
  forge_protocol::{CommandTask, Commands, Handler, outbound::MessageSender},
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
  ) -> Result<CommandTask<HostError>> {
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
    handler(session_id, request, sender)
  }
}
