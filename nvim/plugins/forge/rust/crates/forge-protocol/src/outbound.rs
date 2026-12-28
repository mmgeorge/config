//! Queue typed replies and events for one connection.

use {
  crate::{
    MAX_PENDING_FRAMES,
    message::{DocumentEvent, ProtocolError, RequestEvent, Response, SessionEvent},
  },
  serde::{Deserialize, Deserializer, Serialize, de},
  serde_json::value::RawValue,
  std::io,
  tokio::sync::mpsc::{self, error::TrySendError},
  tracing::Span,
};

/// Represent one reply or event on the connection.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum Message {
  Response(Response),
  SessionEvent(SessionEvent),
  RequestEvent(RequestEvent),
  DocumentEvent(DocumentEvent),
}

/// Share one FIFO across all producers on this connection.
#[derive(Clone)]
pub struct Sender {
  sender: mpsc::Sender<(Message, Span)>,
}

pub type Receiver = mpsc::Receiver<(Message, Span)>;

impl From<Response> for Message {
  fn from(message: Response) -> Self {
    Self::Response(message)
  }
}

impl From<SessionEvent> for Message {
  fn from(message: SessionEvent) -> Self {
    Self::SessionEvent(message)
  }
}

impl From<RequestEvent> for Message {
  fn from(message: RequestEvent) -> Self {
    Self::RequestEvent(message)
  }
}

impl From<DocumentEvent> for Message {
  fn from(message: DocumentEvent) -> Self {
    Self::DocumentEvent(message)
  }
}

impl<'de> Deserialize<'de> for Message {
  fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
    // Serde's untagged enum buffer discards the JSON slices needed by RawValue.
    let frame = MessageFields::deserialize(input)?;
    match (frame.id, frame.session_id, frame.request_id, frame.document) {
      (Some(id), None, None, None) if frame.event.is_none() && frame.payload.is_none() => {
        let outcome = match (frame.result, frame.error) {
          (Some(result), None) => Ok(result),
          (None, Some(error)) => Err(error),
          _ => return Err(de::Error::custom("expected exactly one response outcome")),
        };
        Ok(Self::Response(Response::from_outcome(id, outcome)))
      },
      route if frame.result.is_none() && frame.error.is_none() => {
        let event = frame
          .event
          .ok_or_else(|| de::Error::missing_field("event"))?;
        let payload = frame
          .payload
          .ok_or_else(|| de::Error::missing_field("payload"))?;
        match route {
          (None, Some(session_id), None, None) => Ok(Self::SessionEvent(SessionEvent {
            session_id,
            event,
            payload,
          })),
          (None, None, Some(request_id), None) => Ok(Self::RequestEvent(RequestEvent {
            request_id,
            event,
            payload,
          })),
          (None, None, None, Some(document)) => Ok(Self::DocumentEvent(DocumentEvent {
            document,
            event,
            payload,
          })),
          _ => Err(de::Error::custom("expected exactly one event owner")),
        }
      },
      _ => Err(de::Error::custom("invalid message fields")),
    }
  }
}

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct MessageFields {
  #[serde(deserialize_with = "present")]
  id: Option<u64>,
  #[serde(deserialize_with = "present")]
  result: Option<Box<RawValue>>,
  #[serde(deserialize_with = "present")]
  error: Option<ProtocolError>,
  #[serde(deserialize_with = "present")]
  session_id: Option<String>,
  #[serde(deserialize_with = "present")]
  request_id: Option<u64>,
  #[serde(deserialize_with = "present")]
  document: Option<String>,
  #[serde(deserialize_with = "present")]
  event: Option<String>,
  #[serde(deserialize_with = "present")]
  payload: Option<Box<RawValue>>,
}

// A JSON null is a valid result or payload, distinct from a missing field.
fn present<'de, D: Deserializer<'de>, T: Deserialize<'de>>(
  input: D,
) -> Result<Option<T>, D::Error> {
  T::deserialize(input).map(Some)
}

impl Sender {
  /// Wait for capacity and preserve the request span until the writer flushes its reply.
  pub async fn send(&self, message: impl Into<Message>) -> io::Result<()> {
    let message = message.into();
    let span = match &message {
      Message::Response(_) => Span::current(),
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
  pub fn send_progress(&self, message: impl Into<Message>) -> io::Result<()> {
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
