//! Record outbound service frames while the fixture drives requests.

use anyhow::Result;
use forge_protocol::outbound::MessageReceiver;
use serde_json::Value;
use std::sync::{Arc, Mutex};
use tokio::task::JoinHandle;

/// Keep every JSON frame in receive order and let each fixture control reader shutdown.
pub(super) struct Output {
    /// Inspect the frames recorded so far.
    pub(super) frames: Arc<Mutex<Vec<Value>>>,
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
                received
                    .lock()
                    .unwrap()
                    .push(serde_json::from_slice(frame.bytes())?);
            }
            Ok(())
        });
        Self { frames, reader }
    }
}
