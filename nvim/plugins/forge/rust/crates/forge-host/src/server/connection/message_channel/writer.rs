//! Write framed output for one channel.

use {
  crate::error::{Context, Result},
  tokio::io::{AsyncWrite, AsyncWriteExt},
};

/// Write complete frames to a single output stream.
pub(super) struct Writer<Output> {
  output: Output,
}

impl<Output: AsyncWrite + Unpin> Writer<Output> {
  pub(super) fn new(output: Output) -> Self {
    Self { output }
  }

  pub(super) async fn send(&mut self, frame: &[u8]) -> Result<()> {
    self.output.write_all(frame).await?;
    self.output.flush().await.context("flush Forge output")
  }
}
