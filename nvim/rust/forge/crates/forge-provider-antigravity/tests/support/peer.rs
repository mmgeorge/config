//! Serve one independent JSON-RPC conversation per connection.

use crate::AcpStreams;
use forge_provider_runtime::error::LockUnpoisoned;
use serde_json::{Value, json};
use std::path::Path;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};

/// Reply to one native message with zero or more messages for the client.
pub(crate) type PeerHandler = Box<dyn FnMut(&Value) -> Vec<Value> + Send>;

/// Create the handler state for one connection, so each launch starts a fresh native session.
pub(crate) type PeerHandlerFactory = Box<dyn Fn() -> PeerHandler + Send + Sync>;

struct PeerDefinition {
    requests: Mutex<Vec<Value>>,
    request_received: tokio::sync::Notify,
    handler_factory: PeerHandlerFactory,
}

/// Keep the resolved command and request log for all sessions of a provider.
pub(crate) struct InMemoryPeer {
    program: String,
    definition: Arc<PeerDefinition>,
}

impl InMemoryPeer {
    /// Register a peer behind a placeholder executable inside `directory`.
    ///
    /// The placeholder lets `forge_process::process::executable` resolve the program exactly as it
    /// resolves a real adapter. It is never executed.
    pub(crate) fn register(directory: &Path, handler_factory: PeerHandlerFactory) -> Self {
        let program = directory.join("acp-peer.exe");
        std::fs::write(&program, b"").expect("write placeholder peer executable");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&program, std::fs::Permissions::from_mode(0o755))
                .expect("mark placeholder peer executable");
        }
        let definition = Arc::new(PeerDefinition {
            requests: Mutex::default(),
            request_received: tokio::sync::Notify::new(),
            handler_factory,
        });
        Self {
            program: program.to_string_lossy().into_owned(),
            definition,
        }
    }

    /// Get the command program that selects this peer.
    pub(crate) fn program(&self) -> String {
        self.program.clone()
    }

    /// Get every native message the client has sent, across all connections, in arrival order.
    pub(crate) fn requests(&self) -> Vec<Value> {
        self.definition.requests.lock_unpoisoned().clone()
    }

    /// Wait until the wire peer receives a named method without polling the clock.
    pub(crate) async fn wait_for_request(&self, method: &str) {
        loop {
            let received = self.definition.request_received.notified();
            if self
                .definition
                .requests
                .lock_unpoisoned()
                .iter()
                .any(|request| request["method"] == method)
            {
                return;
            }
            received.await;
        }
    }

    /// Create a fresh message handler and a new pair of pipes on each connection.
    pub(crate) fn connector(
        &self,
    ) -> impl Fn() -> std::io::Result<AcpStreams> + Send + Sync + use<> {
        let definition = self.definition.clone();
        move || {
            let definition = definition.clone();
            let (client_writer, peer_reader) = tokio::io::duplex(64 * 1024);
            let (mut peer_writer, client_reader) = tokio::io::duplex(64 * 1024);
            let mut handler = (definition.handler_factory)();
            tokio::spawn(async move {
                let mut lines = BufReader::new(peer_reader).lines();
                while let Ok(Some(line)) = lines.next_line().await {
                    let request: Value =
                        serde_json::from_str(&line).expect("client sends JSON lines");
                    definition.requests.lock_unpoisoned().push(request.clone());
                    definition.request_received.notify_waiters();
                    for mut message in handler(&request) {
                        message["jsonrpc"] = json!("2.0");
                        let mut encoded =
                            serde_json::to_vec(&message).expect("peer message serializes");
                        encoded.push(b'\n');
                        if peer_writer.write_all(&encoded).await.is_err() {
                            return;
                        }
                    }
                }
            });
            Ok(AcpStreams::new(client_writer, client_reader))
        }
    }
}
