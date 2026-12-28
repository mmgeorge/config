//! Flush queued frames to stdout as client capacity becomes available.

use {
  super::logging,
  crate::error::{Context, Result},
  forge_protocol::outbound::{EncodedFrame, MessageReceiver},
  std::sync::Arc,
  tokio::{
    io::{AsyncWrite, AsyncWriteExt},
    sync::Semaphore,
  },
};

pub(super) struct Writer<Output> {
  output: Output,
  receiver: MessageReceiver,
  /// Each write consumes one permit. The client restores it by acknowledging the frame.
  capacity: Arc<Semaphore>,
}

impl<Output: AsyncWrite + Unpin> Writer<Output> {
  pub(super) fn new(output: Output, receiver: MessageReceiver, capacity: Arc<Semaphore>) -> Self {
    Self { output, receiver, capacity }
  }

  pub(super) async fn run(mut self) -> Result<()> {
    while let Some(frame) = self.receiver.recv().await? {
      self.write(&frame).await?;
    }
    Ok(())
  }

  async fn write(&mut self, frame: &EncodedFrame) -> Result<()> {
    self.capacity.acquire().await.expect("the capacity semaphore stays open").forget();
    let written = async {
      self.output.write_all(frame.bytes()).await?;
      self.output.flush().await.context("flush Forge output")
    }.await;
    logging::record_write(frame.trace(), frame.bytes().len(), written.is_ok());
    written
  }
}
