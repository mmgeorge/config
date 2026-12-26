use futures_util::{SinkExt, StreamExt};
use serde_json::Value;
use std::sync::Arc;
use tokio::net::TcpStream;
use tokio::sync::{mpsc, oneshot, watch};
use tokio::task::JoinHandle;
use tokio_tungstenite::tungstenite::Message;
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream, connect_async_with_config};

/// Distinguish native transport failure from malformed data and bounded observation loss.
#[derive(Clone, Debug, thiserror::Error)]
pub(crate) enum CodexConnectionError {
    /// A WebSocket operation failed.
    #[error("{operation}: {source}")]
    Transport {
        operation: &'static str,
        #[source]
        source: Arc<tokio_tungstenite::tungstenite::Error>,
    },
    /// The provider closed its connection before returning a result.
    #[error("{0}")]
    Closed(String),
    /// This side closed or dropped the connection; the provider reported no failure.
    #[error("Codex connection was closed by Forge")]
    Released,
    /// A binary frame did not contain UTF-8 JSON text.
    #[error("decode shared Codex app-server binary frame: {0}")]
    Encoding(#[source] Arc<std::string::FromUtf8Error>),
    /// Required incoming frames could not fit in the retained session queue.
    #[error("Codex session observation queue overflowed")]
    Overflow,
}

/// Retain transport size alongside decoded JSON or its precise parse failure.
pub(crate) struct ReceivedMessage {
    pub(crate) value: Result<Value, serde_json::Error>,
}

/// Keep the socket reader alive independently of any RPC or turn.
pub(crate) struct CodexConnection {
    pub(crate) models: Arc<crate::transport::rpc::ModelCatalog>,
    pub(crate) runtime_id: Arc<()>,
    commands: mpsc::Sender<Command>,
    received: tokio::sync::Mutex<mpsc::UnboundedReceiver<ReceivedMessage>>,
    failure: watch::Receiver<Option<CodexConnectionError>>,
    task: tokio::sync::Mutex<Option<JoinHandle<()>>>,
    abort: tokio::task::AbortHandle,
}

enum Command {
    Write {
        encoded: String,
        reply: oneshot::Sender<Result<(), CodexConnectionError>>,
    },
    Close,
}

impl CodexConnection {
    /// Connect once and immediately start the owner of the native socket.
    pub(crate) async fn connect(endpoint: &str) -> Result<Self, CodexConnectionError> {
        // Native snapshots may contain a complete large tool result in a single frame.
        let config = tokio_tungstenite::tungstenite::protocol::WebSocketConfig::default()
            .max_frame_size(None)
            .max_message_size(None);
        let (socket, _) = connect_async_with_config(endpoint, Some(config), false)
            .await
            .map_err(|source| CodexConnectionError::Transport {
                operation: "connect shared Codex app-server",
                source: Arc::new(source),
            })?;
        let (commands, receive_commands) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
        let (publish, received) = mpsc::unbounded_channel();
        let (failure, failures) = watch::channel(None);
        let task = tokio::spawn(async move {
            // The failure is recorded before the data queue closes, so a reader that sees the
            // queue end never mistakes a provider loss for a local release.
            if let Err(error) = run_socket(socket, receive_commands, &publish).await {
                failure.send_replace(Some(error));
            }
            drop(publish);
        });
        Ok(Self {
            models: Default::default(),
            runtime_id: Arc::new(()),
            commands,
            received: tokio::sync::Mutex::new(received),
            failure: failures,
            abort: task.abort_handle(),
            task: tokio::sync::Mutex::new(Some(task)),
        })
    }

    /// Await only the socket write; cancelling the waiter does not retract a queued write.
    pub(crate) async fn send(&self, encoded: String) -> Result<(), CodexConnectionError> {
        self.enqueue(encoded)?.await.map_err(|_| self.stopped())?
    }

    /// Queue a frame in wire order. Drop the receipt for best-effort writes.
    pub(crate) fn enqueue(
        &self,
        encoded: String,
    ) -> Result<oneshot::Receiver<Result<(), CodexConnectionError>>, CodexConnectionError> {
        if let Some(error) = self.failure.borrow().clone() {
            return Err(error);
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .try_send(Command::Write { encoded, reply })
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => CodexConnectionError::Overflow,
                mpsc::error::TrySendError::Closed(_) => self.stopped(),
            })?;
        Ok(response)
    }

    /// Drain retained frames in order before exposing sticky observation failure.
    pub(crate) async fn receive(&self) -> Result<ReceivedMessage, CodexConnectionError> {
        self.received
            .lock()
            .await
            .recv()
            .await
            .ok_or_else(|| self.stopped())
    }

    /// Close and collect the socket owner after the adapter has drained required native work.
    pub(crate) async fn close(&self) -> Result<(), tokio::task::JoinError> {
        let mut task = self.task.lock().await;
        let Some(running) = task.as_mut() else {
            return Ok(());
        };
        let _ = self.commands.send(Command::Close).await;
        let collected = running.await;
        task.take();
        collected
    }

    /// Revoke the native socket even while an orderly close is waiting for it.
    pub(super) async fn disconnect(&self) -> Result<(), tokio::task::JoinError> {
        self.abort.abort();
        match self.close().await {
            Err(error) if error.is_cancelled() => Ok(()),
            result => result,
        }
    }

    /// Get the sticky loss reason even when the ordinary data queue has no spare capacity.
    ///
    /// The socket owner records a failure for every remote close or failed socket operation,
    /// so an owner that ended without one stopped because this side closed or dropped it.
    fn stopped(&self) -> CodexConnectionError {
        self.failure
            .borrow()
            .clone()
            .unwrap_or(CodexConnectionError::Released)
    }
}

impl Drop for CodexConnection {
    /// Prevent a cancelled initialization from leaving an unowned socket task behind.
    fn drop(&mut self) {
        if let Some(task) = self.task.get_mut().as_ref() {
            task.abort();
        }
    }
}

/// Read and write protocol frames without awaiting application callbacks or event consumers.
async fn run_socket(
    mut socket: WebSocketStream<MaybeTlsStream<TcpStream>>,
    mut commands: mpsc::Receiver<Command>,
    publish: &mpsc::UnboundedSender<ReceivedMessage>,
) -> Result<(), CodexConnectionError> {
    loop {
        tokio::select! {
            command = commands.recv() => match command {
                Some(Command::Write { encoded, reply }) => {
                    let bytes = encoded.len();
                    let result = socket.send(Message::Text(encoded.into())).await.map_err(|source| CodexConnectionError::Transport {
                        operation: "write shared Codex app-server JSON-RPC request", source: Arc::new(source),
                    });
                    tracing::trace!(
                        target: "forge::record",
                        event_name = "provider.request",
                        provider = "codex",
                        direction = "outgoing",
                        bytes,
                        succeeded = result.is_ok(),
                    );
                    let failure = result.as_ref().err().cloned();
                    let _ = reply.send(result);
                    if let Some(error) = failure { return Err(error); }
                },
                Some(Command::Close) => {
                    // The worker owns the socket. Its join proves collection even if
                    // the peer already shut down and cannot receive a close frame.
                    let _ = socket.close(None).await;
                    return Ok(());
                },
                None => return Ok(()),
            },
            frame = socket.next() => {
                let frame = frame.ok_or_else(|| CodexConnectionError::Closed("shared Codex app-server closed before completing the request".into()))?
                    .map_err(|source| CodexConnectionError::Transport { operation: "read Codex response", source: Arc::new(source) })?;
                let encoded = match frame {
                    Message::Text(text) => text.to_string(),
                    Message::Binary(bytes) => String::from_utf8(bytes.to_vec()).map_err(|error| CodexConnectionError::Encoding(Arc::new(error)))?,
                    Message::Ping(payload) => {
                        socket.send(Message::Pong(payload)).await.map_err(|source| CodexConnectionError::Transport {
                            operation: "answer Codex ping", source: Arc::new(source),
                        })?;
                        continue;
                    },
                    Message::Pong(_) | Message::Frame(_) => continue,
                    Message::Close(close) => return Err(CodexConnectionError::Closed(format!("shared Codex app-server closed the session channel: {close:?}"))),
                };
                let message = ReceivedMessage { value: serde_json::from_str(&encoded) };
                if tracing::enabled!(target: "forge::record", tracing::Level::TRACE) {
                    let frame = message.value.as_ref().ok();
                    let method = frame.and_then(|value| value.get("method")?.as_str());
                    let id = frame.and_then(|value| value.get("id"));
                    let event_name = match (method, id) {
                        (Some(_), Some(_)) => "provider.request",
                        (Some(_), None) => "provider.notification",
                        (None, Some(_)) => "provider.response",
                        (None, None) => "provider.message",
                    };
                    tracing::trace!(
                        target: "forge::record",
                        event_name,
                        provider = "codex",
                        direction = "incoming",
                        bytes = encoded.len(),
                        method,
                        request_id = id.and_then(|value| match value {
                            serde_json::Value::Number(number) => Some(number.to_string()),
                            serde_json::Value::String(id) => Some(id.clone()),
                            _ => None,
                        }).as_deref(),
                    );
                }
                if publish.send(message).is_err() { return Ok(()); }
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::net::TcpListener;
    use tokio_tungstenite::accept_async;

    /// A socket owner that ended because this side closed the connection reports a release,
    /// not the provider loss that a remote close or a failed read reports.
    #[tokio::test]
    async fn a_locally_closed_connection_reports_its_release() {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = listener.local_addr().unwrap();
        let server = tokio::spawn(async move {
            let (stream, _) = listener.accept().await.unwrap();
            let mut socket = accept_async(stream).await.unwrap();
            while let Some(Ok(_)) = socket.next().await {}
        });
        let connection = CodexConnection::connect(&format!("ws://{address}"))
            .await
            .unwrap();
        connection.close().await.unwrap();
        assert!(matches!(
            connection.receive().await,
            Err(CodexConnectionError::Released)
        ));
        assert!(matches!(
            connection.send("{}".to_owned()).await,
            Err(CodexConnectionError::Released)
        ));
        server.await.unwrap();
    }
}
