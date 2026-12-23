//! Record outbound service frames while the fixture drives requests.

use crate::error::{Context, Result};
use forge_protocol::message::{Message, Response, SessionEvent};
use forge_protocol::outbound::MessageReceiver;
use serde::Deserialize;
use std::sync::{Arc, Mutex};
use tokio::task::JoinHandle;

/// Keep every JSON frame in receive order and let each fixture control reader shutdown.
pub(super) struct Output {
    /// Inspect the frames recorded so far.
    pub(super) frames: Arc<Mutex<Vec<Message>>>,
    /// Join the reader to surface transport and decoding failures.
    pub(super) reader: JoinHandle<Result<()>>,
}

impl Output {
    /// Drain the channel concurrently so publications never wait on a full output.
    pub(super) fn start(mut output: MessageReceiver) -> Self {
        let frames = Arc::new(Mutex::new(Vec::new()));
        let received = frames.clone();
        let reader = tokio::spawn(async move {
            while let Some(frame) = output.recv().await? {
                received.lock().unwrap().push(frame.decode()?);
            }
            Ok(())
        });
        Self { frames, reader }
    }
}

/// Only provider failures carry these fields. Other event families share the same stream.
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

/// Read the matching response, skipping interleaved publication events.
pub(super) async fn response_for(output: &mut MessageReceiver, id: u64) -> Result<Response> {
    loop {
        let frame = output.recv().await?.context("response stream closed")?;
        if let Message::Response(response) = frame.decode()?
            && response.id == id
        {
            return Ok(response);
        }
    }
}
