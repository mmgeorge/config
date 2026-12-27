//! Flush queued frames to a single output stream.

use {
  super::logging,
  crate::{HostError, error::{Context, Result, ensure}},
  forge_protocol::{MAX_PENDING_FRAMES, outbound::{self, MessageReceiver, MessageSender}},
  std::{sync::Arc, time::Duration},
  tokio::{
    io::{AsyncWrite, AsyncWriteExt},
    sync::{Semaphore, oneshot},
    task::JoinHandle,
    time::{Instant, timeout, timeout_at},
  },
};

pub(super) struct Writer {
  window: Arc<Semaphore>,
  close: Option<oneshot::Sender<()>>,
  task: Option<JoinHandle<Result<()>>>,
}

impl Writer {
  pub(super) fn start(
    output: impl AsyncWrite + Unpin + Send + 'static,
  ) -> (MessageSender, Self) {
    let (sender, stream) = outbound::channel();
    let window = Arc::new(Semaphore::new(MAX_PENDING_FRAMES));
    let (close, closing) = oneshot::channel();
    let task = tokio::spawn(Self::run(output, stream, window.clone(), closing));
    (sender, Self { window, close: Some(close), task: Some(task) })
  }

  pub(super) fn acknowledge(&self, frames: usize) -> Result<()> {
    let outstanding = MAX_PENDING_FRAMES - self.window.available_permits();
    ensure!(frames > 0 && frames <= outstanding, "invalid Forge output acknowledgement");
    self.window.add_permits(frames);
    Ok(())
  }

  /// Stop accepting output even if services still hold sender clones.
  pub(super) fn close(&mut self) {
    self.close.take();
  }

  pub(super) async fn wait(&mut self) -> Result<()> {
    let Some(task) = &mut self.task else { return Ok(()) };
    let result = task.await;
    self.task.take();
    result.context("Forge writer task failed")?
  }

  pub(super) async fn wait_until(&mut self, deadline: Instant, connected: bool) -> Result<()> {
    if Instant::now() < deadline && let Ok(result) = timeout_at(deadline, self.wait()).await {
      return result;
    }
    let error = if connected {
      HostError::Rejected("Forge output deadline expired".into())
    } else {
      HostError::Deadline { operation: "Forge connection shutdown before output drained after input EOF" }
    };
    Err(error)
  }

  pub(super) async fn abort(&mut self) -> Result<()> {
    let Some(task) = self.task.take() else { return Ok(()) };
    task.abort();
    match timeout(Duration::from_millis(100), task).await
      .context("Forge writer did not stop within its cancellation deadline")?
    {
      Err(error) if error.is_cancelled() => Ok(()),
      result => result.context("Forge writer task failed")?,
    }
  }

  async fn run(
    mut output: impl AsyncWrite + Unpin,
    mut stream: MessageReceiver,
    window: Arc<Semaphore>,
    mut closing: oneshot::Receiver<()>,
  ) -> Result<()> {
    let mut first = true;
    let mut draining = false;
    loop {
      let frame = tokio::select! {
        biased;
        _ = &mut closing, if !draining => {
          stream.close();
          draining = true;
          continue;
        }
        frame = stream.recv() => frame?,
      };
      let Some(frame) = frame else { return Ok(()) };
      window.acquire().await.expect("the writer never closes its semaphore").forget();
      let written = Self::write(&mut output, frame.bytes()).await;
      logging::record_write(frame.trace(), frame.bytes().len(), first, written.is_ok());
      written?;
      first = false;
    }
  }

  async fn write(output: &mut (impl AsyncWrite + Unpin), bytes: &[u8]) -> Result<()> {
    output.write_all(bytes).await?;
    output.flush().await.context("flush Forge output")
  }
}
