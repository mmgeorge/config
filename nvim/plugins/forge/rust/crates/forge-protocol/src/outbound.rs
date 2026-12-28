//! Queue typed replies and events for one connection.

use {
  crate::{MAX_PENDING_FRAMES, message::{OutboundMessage, SessionEvent}},
  std::io,
  tokio::sync::mpsc::{self, error::TrySendError},
  tracing::Span,
};

/// Share one FIFO across all producers on this connection.
#[derive(Clone)]
pub struct Sender {
  sender: mpsc::Sender<(OutboundMessage, Span)>,
}

pub type Receiver = mpsc::Receiver<(OutboundMessage, Span)>;

impl Sender {
  /// Wait for capacity and preserve the request span until the writer flushes its reply.
  pub async fn send(&self, message: impl Into<OutboundMessage>) -> io::Result<()> {
    let message = message.into();
    let span = match &message {
      OutboundMessage::Response(_) => Span::current(),
      _ => Span::none(),
    };
    self.sender.send((message, span)).await.map_err(|_| io::ErrorKind::BrokenPipe.into())
  }

  /// Give an unsent event back to its owner for retention or retry.
  pub fn try_send(&self, event: SessionEvent) -> Result<(), TrySendError<SessionEvent>> {
    match self.sender.try_reserve() {
      Ok(permit) => {
        permit.send((event.into(), Span::none()));
        Ok(())
      }
      Err(TrySendError::Full(())) => Err(TrySendError::Full(event)),
      Err(TrySendError::Closed(())) => Err(TrySendError::Closed(event)),
    }
  }

  /// Drop advisory progress when the queue is full.
  pub fn send_progress(&self, message: impl Into<OutboundMessage>) -> io::Result<()> {
    match self.sender.try_send((message.into(), Span::none())) {
      Ok(()) | Err(TrySendError::Full(_)) => Ok(()),
      Err(TrySendError::Closed(_)) => Err(io::ErrorKind::BrokenPipe.into()),
    }
  }

  pub fn is_closed(&self) -> bool {
    self.sender.is_closed()
  }
}

/// Create the bounded output queue for one connection.
pub fn channel() -> (Sender, Receiver) {
  let (sender, receiver) = mpsc::channel(MAX_PENDING_FRAMES);
  (Sender { sender }, receiver)
}
