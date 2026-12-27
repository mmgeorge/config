use {
  crate::{
    error::{Context, Result},
    services::Services,
  },
  forge_protocol::{
    credit::ReceiveCredit,
    outbound::{MessageSender, RequestTrace},
  },
  reader::RequestReader,
  requests::{RejectionQueue, RequestHandler, RequestTasks},
  status::StatusSubscription,
  std::sync::Arc,
  tokio::{io::AsyncWrite, sync::oneshot, task::JoinHandle},
};

mod handshake;
mod reader;
mod requests;
mod shutdown;
mod status;
mod writer;

/// Serve one editor with the process's runtime services.
pub struct Server {
  services: Arc<Services>,
  requests: RequestTasks,
  status: StatusSubscription,
  reader: RequestReader,
  credit: Arc<ReceiveCredit>,
  /// Retain rejections so shutdown can answer them after output capacity
  /// returns.
  rejections: RejectionQueue,
  sink: Option<MessageSender>,
  writer: Option<JoinHandle<Result<()>>>,
  writer_stop: Option<oneshot::Sender<()>>,
}

impl Server {
  /// Serve one editor over standard input and output.
  pub async fn serve() -> Result<()> {
    let reader = RequestReader::stdin()?;
    Self::new(reader)?.run(tokio::io::stdout()).await
  }

  fn new(reader: RequestReader) -> Result<Self> {
    Ok(Self {
      services: Arc::new(Services::new()?),
      reader,
      credit: Arc::new(ReceiveCredit::default()),
      rejections: RejectionQueue::default(),
      sink: None,
      writer: None,
      writer_stop: None,
      requests: RequestTasks::default(),
      status: StatusSubscription::Idle { send_timing: false },
    })
  }

  #[tracing::instrument(
    target = "forge::result",
    level = "info",
    skip_all,
    fields(event_name = "ipc.connection.closed"),
    ret,
    err(level = "error")
  )]
  async fn run<Output>(&mut self, mut output: Output) -> Result<()>
  where
    Output: AsyncWrite + Unpin + Send + 'static,
  {
    let handshake = match handshake::initialize(self, &mut output).await {
      Ok(Some(handshake)) => handshake,
      Ok(None) => return self.abort_startup(None).await,
      Err(error) => return self.abort_startup(Some(error)).await,
    };
    let (sink, writer) = self.start_writer(output, handshake.bytes, handshake.trace);
    let ending = self.process_requests(sink, writer).await;
    self.shutdown(handshake.exit_log, ending).await
  }

  async fn process_requests(
    &mut self,
    sink: MessageSender,
    mut writer: JoinHandle<Result<()>>,
  ) -> Result<Option<Arc<RequestTrace>>> {
    let ending = tokio::select! {
        result = &mut writer => result.context("Forge writer task failed")
            .and_then(|result| result)
            .and_then(|_| crate::error::bail!("Forge writer ended before connection shutdown")),
        ending = RequestHandler::new(self, &sink).process() => {
            self.writer = Some(writer);
            ending
        }
    };
    self.sink = Some(sink);
    ending
  }
}

#[cfg(test)]
mod tests;
