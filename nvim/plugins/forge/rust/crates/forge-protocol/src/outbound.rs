//! Encode outbound messages into a bounded Tokio queue.

use {
  crate::{
    MAX_FRAME_BYTES, MAX_PENDING_FRAMES,
    message::{DocumentEvent, OutboundMessage, ProtocolError, Response, SessionEvent},
    transfer::{self, DocumentSend},
  },
  serde::Serialize,
  std::{
    io::{self, Write},
    sync::{
      Arc,
      atomic::{AtomicU64, Ordering},
    },
    time::Instant,
  },
  tokio::sync::{Semaphore, mpsc, watch},
};

/// Aggregate framing and capacity waits across the frames of one logical
/// message.
#[derive(Default, Serialize)]
pub struct SendTiming {
  wire_bytes: usize,
  frames: usize,
  frame_encode_us: u128,
  capacity_wait_us: u128,
}

/// Outcome of attempting to send a message as one bounded frame.
pub enum InlineSend {
  /// Bytes published to the queue, including the terminating newline.
  Sent { bytes: usize },
  /// No bytes published. The caller can send the message as a multipart
  /// transfer.
  NeedsTransfer { probe_us: u128 },
}

/// Describe safe correlation fields for one encoded IPC message.
#[derive(Clone, Default)]
pub enum FrameTrace {
  /// The frame carries a response to a Lua request.
  Response {
    request_id: u64,
    span: tracing::Span,
    error_code: Option<Arc<str>>,
    part: bool,
  },
  /// The frame carries a session event to Lua.
  Notification { session_id: String, event: String },
  /// The frame carries another IPC message.
  #[default]
  Other,
}

impl FrameTrace {
  pub(crate) fn response(response: &Response, part: bool) -> Self {
    Self::Response {
      request_id: response.id,
      span: tracing::Span::current(),
      error_code: response.error().map(|error| Arc::from(error.code.as_str())),
      part,
    }
  }
}

/// Enqueue frames in FIFO order.
#[derive(Clone)]
pub struct MessageSender {
  sender: mpsc::Sender<EncodedFrame>,
  failure: watch::Sender<Option<Arc<io::Error>>>,
  transfer: Arc<Semaphore>,
  event_sequence: Arc<AtomicU64>,
}

impl MessageSender {
  /// Send a reply or event, splitting large payloads into frames as needed.
  pub async fn send(&self, message: impl Into<OutboundMessage>) -> io::Result<()> {
    match message.into() {
      OutboundMessage::Response(response) => self.send_reply(response).await,
      OutboundMessage::Event(event) => self.send_session_event(event).await,
      OutboundMessage::RequestEvent(event) => self.send_traced(event, FrameTrace::Other, None).await,
      OutboundMessage::DocumentEvent(event) => self.send_document(event, None).await.map(|_| ()),
    }
  }

  /// Offer a single frame without waiting for space.
  pub fn try_send(&self, message: impl Serialize) -> io::Result<()> {
    let permit = self.try_reserve()?;
    let frame = EncodedFrame::encode(&message, FrameTrace::Other)
      .map_err(|error| self.record_failure(error))?;
    permit.send(frame);
    Ok(())
  }

  /// Send advisory progress when there is space in the queue.
  pub fn send_progress(&self, message: impl Serialize) -> io::Result<()> {
    match self.try_send(message) {
      Err(error) if error.kind() == io::ErrorKind::WouldBlock => Ok(()),
      result => result,
    }
  }

  /// Offer one inline event, leaving retry and transfer decisions to its owner.
  pub fn try_send_event(&self, event: &SessionEvent) -> io::Result<()> {
    let permit = self.try_reserve()?;
    permit.send(EncodedFrame::encode(event, event_trace(event))?);
    Ok(())
  }

  /// Send a document update and split it into parts when necessary.
  pub async fn send_document(
    &self,
    event: DocumentEvent,
    timing: Option<&mut SendTiming>,
  ) -> io::Result<DocumentSend> {
    transfer::document(self, event, timing).await
  }

  /// Send one frame if it fits, preserving the source for an oversized transfer.
  pub async fn send_inline(
    &self,
    message: &impl Serialize,
    timing: Option<&mut SendTiming>,
  ) -> io::Result<InlineSend> {
    let waiting = Instant::now();
    let permit = self.reserve().await?;
    let capacity_wait = waiting.elapsed();
    let encoding = Instant::now();
    let frame = EncodedFrame::encode(message, FrameTrace::Other);
    let elapsed = encoding.elapsed();
    if let Some(timing) = timing {
      timing.capacity_wait_us += capacity_wait.as_micros();
      if let Ok(frame) = &frame {
        timing.frame_encode_us += elapsed.as_micros();
        timing.frames += 1;
        timing.wire_bytes += frame.bytes.len();
      }
    }
    match frame {
      Ok(frame) => {
        let bytes = frame.bytes.len();
        permit.send(frame);
        Ok(InlineSend::Sent { bytes })
      }
      Err(error) if error.kind() == io::ErrorKind::FileTooLarge => {
        Ok(InlineSend::NeedsTransfer { probe_us: elapsed.as_micros() })
      }
      Err(error) => Err(error),
    }
  }

  /// Get whether the output queue has stopped accepting frames.
  pub fn is_closed(&self) -> bool {
    self.sender.is_closed() || self.failure.borrow().is_some()
  }

  /// Wait for the first terminal producer failure.
  pub async fn failed(&self) -> io::Error {
    wait_failure(&mut self.failure.subscribe()).await
  }

  /// Forward one encoded part, retaining its trace and optional send timings.
  pub(crate) async fn send_traced(
    &self,
    message: impl Serialize,
    trace: FrameTrace,
    timing: Option<&mut SendTiming>,
  ) -> io::Result<()> {
    let waiting = timing.as_ref().map(|_| Instant::now());
    let permit = self.reserve().await?;
    let capacity_wait = waiting.map(|waiting| waiting.elapsed());
    let encoding = timing.as_ref().map(|_| Instant::now());
    let frame = EncodedFrame::encode(&message, trace).map_err(|error| self.record_failure(error))?;
    if let (Some(timing), Some(capacity_wait), Some(encoding)) = (timing, capacity_wait, encoding) {
      timing.capacity_wait_us += capacity_wait.as_micros();
      timing.frame_encode_us += encoding.elapsed().as_micros();
      timing.frames += 1;
      timing.wire_bytes += frame.bytes.len();
    }
    permit.send(frame);
    Ok(())
  }

  /// Reserve one of the peer's two concurrent multipart transfers.
  pub(crate) async fn begin_transfer(&self) -> io::Result<tokio::sync::SemaphorePermit<'_>> {
    tokio::select! {
      biased;
      error = self.failed() => Err(error),
      _ = self.sender.closed() => Err(output_closed()),
      permit = self.transfer.acquire() => permit.map_err(io::Error::other),
    }
  }

  /// Allocate the next per-connection session event transfer identity.
  pub(crate) fn event_sequence(&self) -> u64 {
    self.event_sequence.fetch_add(1, Ordering::Relaxed)
  }

  async fn send_reply(&self, response: Response) -> io::Result<()> {
    let permit = self.reserve().await?;
    let encoded = match encode_line(&response) {
      Ok(encoded) => encoded,
      Err(error) => {
        drop(permit);
        let failure = Response::failure(
          response.id,
          ProtocolError::new(
            "result_encoding_failed",
            format!("Forge operation completed, but its result cannot be transferred: {error}"),
          ),
        );
        let trace = FrameTrace::response(&failure, false);
        return self.send_traced(failure, trace, None).await;
      }
    };
    if encoded.len() <= MAX_FRAME_BYTES {
      permit.send(EncodedFrame {
        bytes: encoded.into_bytes(),
        trace: FrameTrace::response(&response, false),
      });
      return Ok(());
    }
    drop(permit);
    transfer::response(self, response, encoded).await
  }

  async fn send_session_event(&self, event: SessionEvent) -> io::Result<()> {
    let permit = self.reserve().await?;
    let encoded = encode_line(&event)?;
    if encoded.len() <= MAX_FRAME_BYTES {
      permit.send(EncodedFrame { bytes: encoded.into_bytes(), trace: event_trace(&event) });
      return Ok(());
    }
    drop(permit);
    transfer::event(self, &event, encoded).await
  }

  async fn reserve(&self) -> io::Result<mpsc::Permit<'_, EncodedFrame>> {
    tokio::select! {
      biased;
      error = self.failed() => Err(error),
      permit = self.sender.reserve() => permit.map_err(|_| output_closed()),
    }
  }

  fn try_reserve(&self) -> io::Result<mpsc::Permit<'_, EncodedFrame>> {
    if let Some(error) = self.failure.borrow().clone() {
      return Err(shared_failure(error));
    }
    self.sender.try_reserve().map_err(queue_error)
  }

  fn record_failure(&self, error: io::Error) -> io::Error {
    let failure = Arc::new(error);
    self.failure.send_if_modified(|current| {
      if current.is_some() {
        return false;
      }
      *current = Some(failure.clone());
      true
    });
    shared_failure(failure)
  }
}

/// Read frames in the order they were queued.
pub struct MessageReceiver {
  receiver: mpsc::Receiver<EncodedFrame>,
  failure: watch::Receiver<Option<Arc<io::Error>>>,
}

impl MessageReceiver {
  /// Read the next frame without blocking.
  pub fn try_recv(&mut self) -> io::Result<EncodedFrame> {
    self.check()?;
    self.receiver.try_recv().map_err(|error| {
      let kind = match error {
        mpsc::error::TryRecvError::Disconnected => io::ErrorKind::UnexpectedEof,
        mpsc::error::TryRecvError::Empty => io::ErrorKind::WouldBlock,
      };
      io::Error::new(kind, error)
    })
  }

  /// Wait for a frame, producer failure or queue closure.
  pub async fn recv(&mut self) -> io::Result<Option<EncodedFrame>> {
    let frame = tokio::select! {
      biased;
      error = wait_failure(&mut self.failure) => return Err(error),
      frame = self.receiver.recv() => frame,
    };
    self.check()?;
    Ok(frame)
  }

  fn check(&self) -> io::Result<()> {
    match self.failure.borrow().clone() {
      Some(failure) => Err(shared_failure(failure)),
      None => Ok(()),
    }
  }
}

/// A serialized frame with its request or event tracing context.
pub struct EncodedFrame {
  bytes: Vec<u8>,
  trace: FrameTrace,
}

impl EncodedFrame {
  /// Get the safe correlation metadata attached to this frame.
  pub fn trace(&self) -> &FrameTrace {
    &self.trace
  }

  /// Decode the frame for an in-process receiver.
  pub fn decode<T: serde::de::DeserializeOwned>(&self) -> serde_json::Result<T> {
    crate::codec::from_slice(self.bytes())
  }

  /// Borrow the serialized frame, including its newline.
  pub fn bytes(&self) -> &[u8] {
    &self.bytes
  }

  fn encode(message: &impl Serialize, trace: FrameTrace) -> io::Result<Self> {
    Ok(Self { bytes: encode(message, MAX_FRAME_BYTES)?, trace })
  }
}

struct LimitedWriter {
  bytes: Vec<u8>,
  limit: usize,
}

#[derive(Debug)]
struct SharedIoError(Arc<io::Error>);

impl std::fmt::Display for SharedIoError {
  fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    self.0.fmt(formatter)
  }
}

impl std::error::Error for SharedIoError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    Some(self.0.as_ref())
  }
}

fn shared_failure(failure: Arc<io::Error>) -> io::Error {
  io::Error::new(failure.kind(), SharedIoError(failure))
}

/// Create the bounded output queue for one connection.
pub fn channel() -> (MessageSender, MessageReceiver) {
  let (sender, receiver) = mpsc::channel(MAX_PENDING_FRAMES);
  let (failure, failed) = watch::channel(None);
  (
    MessageSender {
      sender,
      failure,
      transfer: Arc::new(Semaphore::new(2)),
      event_sequence: Arc::new(AtomicU64::new(0)),
    },
    MessageReceiver { receiver, failure: failed },
  )
}

/// Encode exactly one newline-delimited message within the frame limit.
pub fn encode(message: &impl Serialize, limit: usize) -> io::Result<Vec<u8>> {
  let mut output = LimitedWriter {
    bytes: Vec::new(),
    limit,
  };
  serde_json::to_writer(&mut output, message).map_err(io::Error::from)?;
  output.write_all(b"\n")?;
  Ok(output.bytes)
}

fn encode_line(message: &impl Serialize) -> io::Result<String> {
  let mut encoded = serde_json::to_string(message).map_err(io::Error::other)?;
  encoded.push('\n');
  Ok(encoded)
}

fn event_trace(event: &SessionEvent) -> FrameTrace {
  FrameTrace::Notification { session_id: event.session_id.clone(), event: event.event.clone() }
}

async fn wait_failure(receiver: &mut watch::Receiver<Option<Arc<io::Error>>>) -> io::Error {
  loop {
    if let Some(error) = receiver.borrow_and_update().clone() {
      return shared_failure(error);
    }
    if receiver.changed().await.is_err() {
      return std::future::pending().await;
    }
  }
}

fn queue_error(error: mpsc::error::TrySendError<()>) -> io::Error {
  match error {
    mpsc::error::TrySendError::Full(()) => io::Error::new(io::ErrorKind::WouldBlock, "output queue full"),
    mpsc::error::TrySendError::Closed(()) => output_closed(),
  }
}

fn output_closed() -> io::Error {
  io::Error::new(io::ErrorKind::BrokenPipe, "output receiver closed")
}

impl Write for LimitedWriter {
  fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
    if bytes.len() > self.limit - self.bytes.len() {
      return Err(io::Error::new(
        io::ErrorKind::FileTooLarge,
        format!(
          "protocol frame encoding requires at least {} bytes, frame budget is {} bytes",
          self.bytes.len() + bytes.len(),
          self.limit
        ),
      ));
    }
    self.bytes.extend_from_slice(bytes);
    Ok(bytes.len())
  }

  fn flush(&mut self) -> io::Result<()> {
    Ok(())
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[derive(Debug, thiserror::Error)]
  #[error("typed output cause")]
  struct OutputSourceError;

  #[test]
  fn failure_latch_preserves_the_original_io_error_source() {
    let (sender, receiver) = channel();
    let returned = sender.record_failure(io::Error::other(OutputSourceError));
    let received = receiver.check().unwrap_err();

    for error in [&returned, &received] {
      let mut source = std::error::Error::source(error);
      let mut found = false;
      while let Some(cause) = source {
        found |= cause.is::<OutputSourceError>()
          || cause
            .downcast_ref::<io::Error>()
            .and_then(io::Error::get_ref)
            .is_some_and(|inner| inner.is::<OutputSourceError>());
        source = cause.source();
      }
      assert!(found, "the original output error source must remain inspectable");
    }
  }

  #[tokio::test]
  async fn a_full_queue_accepts_another_frame_after_one_read() {
    let (sender, mut receiver) = channel();
    for id in 0..MAX_PENDING_FRAMES {
      sender.try_send(id).unwrap();
    }
    let error = sender.try_send("overflow").unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::WouldBlock);
    let first = receiver.recv().await.unwrap().unwrap();
    sender.try_send("available").unwrap();
    assert_eq!(first.decode::<usize>().unwrap(), 0);
  }
}
