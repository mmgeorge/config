use {
  forge_diagram::{DiagramError, DiagramRenderer, RenderRequest},
  forge_protocol::{
    CommandTask, Commands, Handler, RequestContext, RpcRequest, message::Request, outbound,
  },
  serde::Serialize,
  serde_json::json,
  std::{collections::HashMap, sync::Arc, time::Duration},
};

const SHUTDOWN_TIMEOUT: Duration = Duration::from_secs(2);
type Error = Box<dyn std::error::Error + Send + Sync>;
type Result<T> = std::result::Result<T, Error>;

#[tokio::test]
async fn cancellation_reaches_admitted_render_before_worker_starts() -> Result<()> {
  let renderer = Arc::new(DiagramRenderer::default());
  let commands = CommandsFixture::new(Arc::clone(&renderer));
  let render = commands.render()?;
  commands.dispatch(2, "plan.diagram.cancel", json!({ "id": 7 }))?.await?;

  let failure = render.await.expect_err("expected cooperative cancellation");
  let Some(DiagramError::External { source, .. }) = failure.downcast_ref::<DiagramError>() else {
    panic!("Expected cooperative cancellation, got {failure}");
  };
  assert!(source.is::<merman::OperationCancelled>());
  renderer.shutdown(SHUTDOWN_TIMEOUT).await?;
  Ok(())
}

#[tokio::test(start_paused = true)]
async fn shutdown_reports_a_render_that_never_releases_its_job() -> Result<()> {
  let renderer = Arc::new(DiagramRenderer::default());
  let commands = CommandsFixture::new(Arc::clone(&renderer));
  let render = commands.render()?;
  let error = renderer.shutdown(SHUTDOWN_TIMEOUT).await.unwrap_err();
  assert!(matches!(error, DiagramError::ShutdownTimeout(_)));
  drop(render);
  renderer.shutdown(SHUTDOWN_TIMEOUT).await?;
  Ok(())
}

struct CommandsFixture {
  handlers: HashMap<&'static str, Handler<Error>>,
  sender: outbound::Sender,
  _output: outbound::Receiver,
}

impl CommandsFixture {
  fn new(renderer: Arc<DiagramRenderer>) -> Self {
    let (sender, output) = outbound::channel();
    let mut handlers = HashMap::new();
    renderer.register(|method, handler| {
      handlers.insert(method, handler);
    });
    Self { handlers, sender, _output: output }
  }

  fn render(&self) -> Result<CommandTask<Error>> {
    self.dispatch(1, RenderRequest::METHOD, RenderRequest {
      id: 7,
      source: "invalid diagram".into(),
      grid: None,
    })
  }

  fn dispatch(
    &self,
    id: u64,
    method: &'static str,
    params: impl Serialize,
  ) -> Result<CommandTask<Error>> {
    let request = Request::new(id, method, params)?;
    let context = RequestContext::new(id, None, self.sender.clone());
    self.handlers[method](context, request)
  }
}
