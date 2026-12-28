//! Write one JSON line per message to stdout as client capacity becomes available.

use {
  super::logging,
  crate::error::{Context, Result},
  forge_protocol::{
    codec,
    message::{OutboundMessage, ProtocolError, Response},
    outbound,
  },
  std::{sync::Arc, time::Instant},
  tokio::{
    io::{AsyncWrite, AsyncWriteExt},
    sync::Semaphore,
  },
  tracing::Instrument,
};

pub(super) struct Writer<Output> {
  output: Output,
  receiver: outbound::Receiver,
  /// Each write consumes one permit. The client restores it by acknowledging the frame.
  capacity: Arc<Semaphore>,
}

impl<Output: AsyncWrite + Unpin> Writer<Output> {
  pub(super) fn new(output: Output, receiver: outbound::Receiver, capacity: Arc<Semaphore>) -> Self {
    Self { output, receiver, capacity }
  }

  pub(super) async fn run(mut self) -> Result<()> {
    while let Some((message, span)) = self.receiver.recv().await {
      self.write(message).instrument(span).await?;
    }
    Ok(())
  }

  async fn write(&mut self, mut message: OutboundMessage) -> Result<()> {
    self.capacity.acquire().await.expect("the capacity semaphore stays open").forget();
    let started = Instant::now();
    let mut bytes = match codec::to_vec(&message) {
      Ok(bytes) => bytes,
      Err(error) => {
        let OutboundMessage::Response(response) = message else { return Err(error.into()) };
        let failure = ProtocolError::new("result_encoding_failed", error.to_string());
        message = Response::failure(response.id, failure).into();
        codec::to_vec(&message)?
      }
    };
    // Raw JSON payloads can preserve whitespace between fields. Escaped newlines stay intact.
    if bytes.contains(&b'\n') {
      bytes.retain(|byte| *byte != b'\n');
    }
    bytes.push(b'\n');
    let encode_us = started.elapsed().as_micros();
    let written = async {
      self.output.write_all(&bytes).await?;
      self.output.flush().await.context("flush Forge output")
    }.await;
    logging::record_write(&message, bytes.len(), encode_us, written.is_ok());
    written
  }
}
