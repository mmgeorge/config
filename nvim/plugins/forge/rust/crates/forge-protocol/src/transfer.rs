//! JSON encodings split into bounded UTF-8 parts and produced one part at a
//! time.

use {
  crate::{
    MAX_SNAPSHOT_PART_BYTES,
    contract::{DocumentEventName, RequestEventName, SessionEventName},
    message::{DocumentEvent, RequestEvent, Response, SessionEvent},
    outbound::{FrameTrace, InlineSend, MessageSender, SendTiming},
  },
  serde::{Deserialize, Serialize},
  serde_json::value::to_raw_value,
  std::{io, time::Instant},
};

const PAYLOAD_BYTES: usize = MAX_SNAPSHOT_PART_BYTES;

#[derive(Serialize)]
#[serde(untagged)]
enum TransferRecord {
  Part(JsonPart),
  Complete(TransferComplete),
}

/// Account for encoding and admission of a document update.
pub struct DocumentSend {
  /// Size of the complete encoded message, including its newline.
  pub bytes: usize,
  /// Time spent probing an oversized inline frame.
  pub size_probe_us: u128,
  /// Time spent waiting for a multipart transfer slot.
  pub transfer_wait_us: u128,
  /// Time spent preparing the multipart encoding.
  pub transfer_encode_us: u128,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct JsonPart {
  pub sequence: usize,
  pub part_count: usize,
  pub total_bytes: usize,
  pub payload: String,
}

pub struct JsonTransfer {
  encoded: String,
  offset: usize,
  part_count: usize,
  sequence: usize,
}

impl JsonTransfer {
  pub fn new(value: &impl Serialize) -> io::Result<Self> {
    let mut encoded = serde_json::to_string(value).map_err(io::Error::other)?;
    encoded.push('\n');
    Ok(Self::from_encoded(encoded))
  }

  pub(crate) fn from_encoded(encoded: String) -> Self {
    let mut part_count = 0;
    let mut start = 0;
    while start < encoded.len() {
      let mut end = (start + PAYLOAD_BYTES).min(encoded.len());
      while !encoded.is_char_boundary(end) {
        end -= 1;
      }
      part_count += 1;
      start = end;
    }
    Self {
      encoded,
      offset: 0,
      part_count,
      sequence: 0,
    }
  }

  pub fn total_bytes(&self) -> usize {
    self.encoded.len()
  }

  pub fn part_count(&self) -> usize {
    self.part_count
  }
}

impl Iterator for JsonTransfer {
  type Item = JsonPart;

  fn next(&mut self) -> Option<Self::Item> {
    if self.offset == self.encoded.len() {
      return None;
    }
    let start = self.offset;
    let mut end = (start + PAYLOAD_BYTES).min(self.encoded.len());
    while !self.encoded.is_char_boundary(end) {
      end -= 1;
    }
    let part = JsonPart {
      sequence: self.sequence,
      part_count: self.part_count(),
      total_bytes: self.total_bytes(),
      payload: self.encoded[start..end].to_owned(),
    };
    self.sequence += 1;
    self.offset = end;
    Some(part)
  }
}

#[derive(Serialize)]
struct TransferComplete {
  part_count: usize,
  total_bytes: usize,
}

#[derive(Serialize)]
struct EventPart<'a, Part> {
  transfer_id: &'a str,
  part: Part,
}

/// Split an oversized response into records with the original request ID.
pub(crate) async fn response(
  sender: &MessageSender,
  response: Response,
  encoded: String,
) -> io::Result<()> {
  let _permit = sender.begin_transfer().await?;
  send_parts(
    sender,
    JsonTransfer::from_encoded(encoded),
    |record| {
      let name = match &record {
        TransferRecord::Part(_) => RequestEventName::ResultPart,
        TransferRecord::Complete(_) => RequestEventName::ResultComplete,
      };
      RequestEvent::new(response.id, name, record).map_err(io::Error::other)
    },
    FrameTrace::response(&response, false),
    None,
  ).await
}

/// Split an oversized session event and assign it a transfer ID.
pub(crate) async fn event(
  sender: &MessageSender,
  event: &SessionEvent,
  encoded: String,
) -> io::Result<()> {
  let _permit = sender.begin_transfer().await?;
  let transfer_id = sender.event_sequence().to_string();
  send_parts(
    sender,
    JsonTransfer::from_encoded(encoded),
    |record| Ok(SessionEvent {
      session_id: event.session_id.clone(),
      event: match &record {
        TransferRecord::Part(_) => SessionEventName::EventPart,
        TransferRecord::Complete(_) => SessionEventName::EventComplete,
      }.as_str().into(),
      payload: to_raw_value(&EventPart { transfer_id: &transfer_id, part: record })
        .map_err(io::Error::other)?,
    }),
    FrameTrace::Notification { session_id: event.session_id.clone(), event: event.event.clone() },
    None,
  ).await
}

/// Deliver a document update inline or in parts under the shared transfer limit.
pub(crate) async fn document(
  sender: &MessageSender,
  event: DocumentEvent,
  mut timing: Option<&mut SendTiming>,
) -> io::Result<DocumentSend> {
  let size_probe_us = match sender.send_inline(&event, timing.as_deref_mut()).await? {
    InlineSend::Sent { bytes } => return Ok(DocumentSend {
      bytes, size_probe_us: 0, transfer_wait_us: 0, transfer_encode_us: 0,
    }),
    InlineSend::NeedsTransfer { probe_us } => probe_us,
  };
  let waiting = Instant::now();
  let _permit = sender.begin_transfer().await?;
  let transfer_wait_us = waiting.elapsed().as_micros();
  let encoding = Instant::now();
  let transfer = JsonTransfer::new(&event)?;
  let transfer_encode_us = encoding.elapsed().as_micros();
  let bytes = transfer.total_bytes();
  send_parts(
    sender,
    transfer,
    |record| {
      let name = match &record {
        TransferRecord::Part(_) => DocumentEventName::DocumentPart,
        TransferRecord::Complete(_) => DocumentEventName::DocumentComplete,
      };
      DocumentEvent::new(event.document.clone(), name, record).map_err(io::Error::other)
    },
    FrameTrace::default(),
    timing,
  ).await?;
  Ok(DocumentSend { bytes, size_probe_us, transfer_wait_us, transfer_encode_us })
}

async fn send_parts<T: Serialize>(
  sender: &MessageSender,
  transfer: JsonTransfer,
  frame: impl Fn(TransferRecord) -> io::Result<T>,
  trace: FrameTrace,
  mut timing: Option<&mut SendTiming>,
) -> io::Result<()> {
  let complete = TransferComplete { part_count: transfer.part_count(), total_bytes: transfer.total_bytes() };
  let mut part_trace = trace.clone();
  if let FrameTrace::Response { part, .. } = &mut part_trace {
    *part = true;
  }
  for part in transfer {
    let message = frame(TransferRecord::Part(part))?;
    sender.send_traced(message, part_trace.clone(), timing.as_deref_mut()).await?;
    tokio::task::yield_now().await;
  }
  sender.send_traced(frame(TransferRecord::Complete(complete))?, trace, timing).await
}
