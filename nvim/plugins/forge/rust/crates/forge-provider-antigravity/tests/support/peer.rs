//! Serve one independent JSON-RPC request stream per connection.

use crate::AcpStreams;
use forge_provider_runtime::error::LockUnpoisoned;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::path::Path;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
use tokio_util::sync::CancellationToken;

/// Reply to one native message with zero or more messages for the client.
pub(crate) type PeerHandler = Box<dyn FnMut(&Request) -> Vec<Message> + Send>;

/// Create the handler state for one connection, so each launch starts a fresh native session.
pub(crate) type PeerHandlerFactory = Box<dyn Fn() -> PeerHandler + Send + Sync>;

/// Correlate peer messages while distinguishing notifications from numeric IDs.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(untagged)]
pub(crate) enum RequestId {
    Number(serde_json::Number),
    Text(String),
    #[default]
    Notification,
}

/// The peer can send replies, notifications and independent requests.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Message {
    Reply {
        id: RequestId,
        result: Value,
    },
    Failure {
        id: RequestId,
        error: Failure,
    },
    Call {
        #[serde(skip_serializing_if = "Option::is_none")]
        id: Option<&'static str>,
        method: &'static str,
        params: Value,
    },
}

/// Capture the fields the tests observe on outbound requests and responses.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Request {
    pub method: String,
    pub id: RequestId,
    pub params: Parameters,
    pub(crate) result: Option<agent_client_protocol::v1::schema::RequestPermissionResponse>,
    pub(crate) error: Option<agent_client_protocol::Error>,
}

/// Inspect native requests independently of the adapter's request constructors.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Parameters {
    pub(crate) session_id: String,
    pub(crate) title: String,
    pub(crate) config_id: String,
    pub(crate) value: String,
    pub(crate) prompt: Vec<agent_client_protocol::v1::schema::ContentBlock>,
    pub(crate) system_prompt: Option<serde::de::IgnoredAny>,
    #[serde(rename = "_meta")]
    pub(crate) meta: Option<Metadata>,
}

/// Read appended instructions only at their native extension path.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub(crate) struct Metadata<T = String> {
    pub(crate) antigravity: Agent<T>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Agent<T> {
    pub(crate) system_prompt: Instructions<T>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub(crate) struct Instructions<T> {
    pub(crate) append: T,
}

#[derive(Serialize)]
pub(crate) struct Failure {
    code: i32,
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    data: Option<PrivateData>,
}

#[derive(Serialize)]
pub(crate) struct Empty {}

#[derive(Serialize)]
struct PrivateData {
    token: &'static str,
}

#[derive(Serialize)]
struct Frame {
    jsonrpc: &'static str,
    #[serde(flatten)]
    message: Message,
}

struct PeerDefinition {
    requests: Mutex<Vec<Request>>,
    request_received: tokio::sync::Notify,
    handler_factory: PeerHandlerFactory,
}

/// Keep the resolved command and request log for all sessions of a provider.
pub(crate) struct InMemoryPeer {
    program: String,
    definition: Arc<PeerDefinition>,
    /// Ends every connected agent process without a final message.
    pub(crate) exit: CancellationToken,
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
            exit: CancellationToken::new(),
        }
    }

    /// Get the command program that selects this peer.
    pub(crate) fn program(&self) -> String {
        self.program.clone()
    }

    /// Get every native message the client has sent, across all connections, in arrival order.
    pub(crate) fn requests(&self) -> Vec<Request> {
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
                .any(|request| request.method == method)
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
        let exit = self.exit.clone();
        move || {
            let definition = definition.clone();
            let exit = exit.clone();
            let (client_writer, peer_reader) = tokio::io::duplex(64 * 1024);
            let (mut peer_writer, client_reader) = tokio::io::duplex(64 * 1024);
            let mut handler = (definition.handler_factory)();
            tokio::spawn(async move {
                let mut lines = BufReader::new(peer_reader).lines();
                while let Some(Ok(Some(line))) = exit.run_until_cancelled(lines.next_line()).await {
                    let request: Request =
                        serde_json::from_str(&line).expect("client sends JSON lines");
                    definition.requests.lock_unpoisoned().push(request.clone());
                    definition.request_received.notify_waiters();
                    for message in handler(&request) {
                        let mut encoded = serde_json::to_vec(&Frame {
                            jsonrpc: "2.0",
                            message,
                        })
                        .expect("peer message serializes");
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

/// Send a serialized result for a single request.
pub(crate) fn reply(id: &RequestId, result: impl Serialize) -> Message {
    Message::Reply {
        id: id.clone(),
        result: serde_json::to_value(result).unwrap(),
    }
}

/// Send an error with optional sensitive diagnostics.
pub(super) fn failure(
    id: &RequestId,
    code: i32,
    message: impl Into<String>,
    sensitive: bool,
) -> Message {
    Message::Failure {
        id: id.clone(),
        error: Failure {
            code,
            message: message.into(),
            data: sensitive.then_some(PrivateData {
                token: "fixture-private",
            }),
        },
    }
}

/// Send a notification or callback independent of the current request.
pub(crate) fn call(
    id: Option<&'static str>,
    method: &'static str,
    params: impl Serialize,
) -> Message {
    Message::Call {
        id,
        method,
        params: serde_json::to_value(params).unwrap(),
    }
}
