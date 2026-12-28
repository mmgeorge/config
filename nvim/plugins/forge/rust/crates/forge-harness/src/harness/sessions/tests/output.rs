//! Record outbound service messages while the fixture drives requests.

use {
  crate::error::{Context, Result},
  forge_protocol::{
    message::{OutboundMessage, Response, SessionEvent},
    outbound,
  },
  serde::Deserialize,
  std::sync::{Arc, Mutex},
  tokio::task::JoinHandle,
};

/// Keep every message in receive order and let each fixture control reader
/// shutdown.
pub(super) struct Output {
  /// Inspect the messages recorded so far.
  pub(super) frames: Arc<Mutex<Vec<OutboundMessage>>>,
  /// Join the reader after the fixture closes its output.
  pub(super) reader: JoinHandle<()>,
}

impl Output {
  /// Drain the channel concurrently so events never wait on a full output.
  pub(super) fn start(mut output: outbound::Receiver) -> Self {
    let frames = Arc::new(Mutex::new(Vec::new()));
    let received = frames.clone();
    let reader = tokio::spawn(async move {
      while let Some((message, _)) = output.recv().await {
        received.lock().unwrap().push(message);
      }
    });
    Self { frames, reader }
  }
}

/// Only provider failures carry these fields. Other event families share the
/// same stream.
#[derive(Debug, Deserialize)]
pub(in crate::harness::sessions) struct Diagnostic {
  pub(in crate::harness::sessions) text: String,
  pub(in crate::harness::sessions) code: Option<String>,
  pub(in crate::harness::sessions) data: Option<DiagnosticData>,
}

#[derive(Debug, Deserialize)]
pub(in crate::harness::sessions) struct DiagnosticData {
  pub(in crate::harness::sessions) kind: String,
}

pub(in crate::harness::sessions) fn diagnostic(event: &SessionEvent) -> Option<Diagnostic> {
  #[derive(Deserialize)]
  #[serde(tag = "kind", rename_all = "snake_case")]
  enum Notice {
    Error(Diagnostic),
    #[serde(other)]
    Other,
  }
  if event.event != "provider_event" {
    return None;
  }
  match event.decode_payload::<Notice>().ok()? {
    Notice::Error(diagnostic) => Some(diagnostic),
    Notice::Other => None,
  }
}

/// Read the matching response, skipping interleaved session events.
pub(super) async fn response_for(output: &mut outbound::Receiver, id: u64) -> Result<Response> {
  loop {
    let (message, _) = output.recv().await.context("response stream closed")?;
    if let OutboundMessage::Response(response) = message
      && response.id == id
    {
      return Ok(response);
    }
  }
}
