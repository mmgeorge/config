//! Flush queued frames to stdout while respecting the client's receive window.

use {
  super::logging,
  crate::error::{Context, Result, ensure},
  forge_protocol::{
    MAX_PENDING_FRAMES,
    message::Response,
    outbound::{self, EncodedFrame, MessageReceiver, MessageSender},
  },
  std::sync::Arc,
  tokio::{
    io::{AsyncWrite, AsyncWriteExt},
    sync::{Semaphore, mpsc},
  },
  tokio_util::task::AbortOnDropHandle,
  tracing::{Instrument, Span},
};

pub(super) struct Writer {
  pub(super) sender: MessageSender,
  window: Arc<Semaphore>,
  rejections: Option<mpsc::UnboundedSender<(Response, Span)>>,
  task: AbortOnDropHandle<Result<()>>,
}

impl Writer {
  pub(super) fn new(output: impl AsyncWrite + Unpin + Send + 'static) -> Self {
    let (sender, stream) = outbound::channel();
    let window = Arc::new(Semaphore::new(MAX_PENDING_FRAMES));
    // The only reader must be able to reach acknowledgements behind malformed requests.
    let (rejections, mut pending) = mpsc::unbounded_channel::<(Response, Span)>();
    let control = sender.clone();
    let forward = async move {
      while let Some((response, span)) = pending.recv().await {
        control.send_control_response(response).instrument(span).await?;
      }
      Ok(())
    };
    let task = tokio::spawn(Self::run(output, stream, window.clone(), forward));
    Self { sender, window, rejections: Some(rejections), task: AbortOnDropHandle::new(task) }
  }

  pub(super) fn reject(&self, response: Response) -> Result<()> {
    self.rejections.as_ref().context("Forge output closed")?
      .send((response, Span::current())).map_err(|_| std::io::Error::from(std::io::ErrorKind::BrokenPipe).into())
  }

  pub(super) fn acknowledge(&self, frames: usize) -> Result<()> {
    let outstanding = MAX_PENDING_FRAMES - self.window.available_permits();
    ensure!(frames > 0 && frames <= outstanding, "invalid Forge output acknowledgement");
    self.window.add_permits(frames);
    Ok(())
  }

  /// Wait for the startup error to reach a client still waiting on its handshake.
  pub(super) async fn flush_rejection(&mut self) -> Result<()> {
    self.rejections.take();
    (&mut self.task).await.context("Forge writer task failed")?
  }

  async fn run(
    mut output: impl AsyncWrite + Unpin,
    mut stream: MessageReceiver,
    window: Arc<Semaphore>,
    forward: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    tokio::pin!(forward);
    let mut first = true;
    let mut draining = false;
    loop {
      let frame = tokio::select! {
        biased;
        result = &mut forward, if !draining => {
          result?;
          stream.close();
          draining = true;
          continue;
        }
        frame = stream.recv() => frame?,
      };
      let Some(frame) = frame else { return Ok(()) };
      Self::write(&mut output, &frame, &window, first).await?;
      first = false;
    }
  }

  async fn write(output: &mut (impl AsyncWrite + Unpin), frame: &EncodedFrame, window: &Semaphore, first: bool) -> Result<()> {
    window.acquire().await.expect("the writer never closes its semaphore").forget();
    let written = async {
      output.write_all(frame.bytes()).await?;
      output.flush().await.context("flush Forge output")
    }.await;
    logging::record_write(frame.trace(), frame.bytes().len(), first, written.is_ok());
    written
  }
}
