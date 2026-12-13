//! Drive adapter regressions through actual SDK framing without starting a native executable.

use serde::Serialize;
use serde_json::Value;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncReadExt, AsyncWriteExt, DuplexStream};

/// Capture SDK framing once and decode each method's own parameters on demand.
#[derive(Clone, Debug, serde::Deserialize)]
pub(crate) struct Request {
    #[serde(default)]
    id: Value,
    pub(crate) method: String,
    #[serde(default)]
    params: Value,
}

impl Request {
    /// Read the method-specific projection asserted by the peer.
    pub(crate) fn params<'a, T: serde::Deserialize<'a>>(&'a self) -> T {
        T::deserialize(&self.params)
            .unwrap_or_else(|error| panic!("invalid {} parameters: {error}", self.method))
    }

    /// Identify the native session of a session-scoped call.
    pub(crate) fn session_id(&self) -> &str {
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Session<'a> {
            session_id: &'a str,
        }
        self.params::<Session>().session_id
    }
}

/// Retain the real peer and every request until client collection closes its transport.
pub(super) struct SdkPeer {
    requests: Arc<Mutex<Vec<Request>>>,
    task: tokio::task::JoinHandle<()>,
    writer: Arc<tokio::sync::Mutex<DuplexStream>>,
}

impl SdkPeer {
    /// Join peer exit and inspect the complete native request sequence.
    pub(super) async fn collected(mut self) -> Vec<Request> {
        (&mut self.task)
            .await
            .expect("SDK peer task completed without panic");
        self.requests()
    }

    /// Inspect the native requests received so far without collecting the peer.
    pub(super) fn requests(&self) -> Vec<Request> {
        self.requests
            .lock()
            .expect("fixture request lock is not poisoned")
            .clone()
    }

    /// Publish a native notification that no request of the adapter prompts, as Copilot does
    /// when it starts a turn it accepted earlier.
    pub(super) async fn notify(&self, notification: &Value) {
        write_frame(&mut *self.writer.lock().await, notification).await;
    }
}

/// Connect a native peer to the SDK transport.
pub(super) fn streams(
    mut handler: impl FnMut(&Request) -> Vec<Value> + Send + 'static,
) -> (DuplexStream, DuplexStream, SdkPeer) {
    let (client_writer, mut peer_reader) = tokio::io::duplex(64 * 1024);
    let (peer_writer, client_reader) = tokio::io::duplex(64 * 1024);
    let writer = Arc::new(tokio::sync::Mutex::new(peer_writer));
    let peer_writer = writer.clone();
    let requests = Arc::new(Mutex::new(Vec::new()));
    let captured = requests.clone();
    let task = tokio::spawn(async move {
        while let Some(request) = frame(&mut peer_reader).await {
            captured
                .lock()
                .expect("fixture request lock is not poisoned")
                .push(request.clone());
            for response in handler(&request) {
                write_frame(&mut *peer_writer.lock().await, &response).await;
            }
        }
    });
    (
        client_reader,
        client_writer,
        SdkPeer {
            requests,
            task,
            writer,
        },
    )
}

/// Write one complete native frame atomically across scripted replies and delayed notifications.
async fn write_frame(writer: &mut DuplexStream, value: &Value) {
    let body = serde_json::to_vec(value).expect("fixture native value serializes");
    writer
        .write_all(format!("Content-Length: {}\r\n\r\n", body.len()).as_bytes())
        .await
        .expect("fixture peer writes header");
    writer
        .write_all(&body)
        .await
        .expect("fixture peer writes value");
    writer.flush().await.expect("fixture peer flushes value");
}

/// Preserve the real SDK request identity when acknowledging its native operation.
pub(super) fn response(request: &Request, result: Value) -> Value {
    #[derive(Serialize)]
    struct Response<'a> {
        jsonrpc: &'static str,
        id: &'a Value,
        result: Value,
    }
    encode(Response {
        jsonrpc: "2.0",
        id: &request.id,
        result,
    })
}

/// Encode the peer's native messages at the SDK framing boundary.
pub(crate) fn encode(message: impl Serialize) -> Value {
    serde_json::to_value(message).expect("native fixture serializes")
}

/// Answer a request with a native JSON-RPC failure.
pub(crate) fn failure(request: &Request, code: i32, message: &str, token: Option<&str>) -> Value {
    #[derive(Serialize)]
    struct ErrorData<'a> {
        token: &'a str,
    }
    #[derive(Serialize)]
    struct RpcError<'a> {
        code: i32,
        message: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        data: Option<ErrorData<'a>>,
    }
    #[derive(Serialize)]
    struct Failure<'a> {
        jsonrpc: &'static str,
        id: &'a Value,
        error: RpcError<'a>,
    }
    encode(Failure {
        jsonrpc: "2.0",
        id: &request.id,
        error: RpcError {
            code,
            message,
            data: token.map(|token| ErrorData { token }),
        },
    })
}

/// Deliver one session event on the same binding as the SDK request.
pub(crate) fn notification(
    session_id: &str,
    id: &str,
    parent: Value,
    kind: &str,
    data: Value,
) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Params<'a> {
        session_id: &'a str,
        event: github_copilot_sdk::SessionEvent,
    }
    #[derive(Serialize)]
    struct Notification<'a> {
        jsonrpc: &'static str,
        method: &'static str,
        params: Params<'a>,
    }
    let event = event(
        id,
        parent.as_str(),
        None,
        kind,
        "2026-11-02T00:00:00Z",
        data,
    );
    encode(Notification {
        jsonrpc: "2.0",
        method: "session.event",
        params: Params { session_id, event },
    })
}

/// Preserve native ancestry when replaying persisted and live events.
pub(crate) fn event(
    id: &str,
    parent_id: Option<&str>,
    agent_id: Option<&str>,
    kind: &str,
    timestamp: &str,
    data: Value,
) -> github_copilot_sdk::SessionEvent {
    github_copilot_sdk::SessionEvent {
        id: id.into(),
        timestamp: timestamp.into(),
        parent_id: parent_id.map(str::to_owned),
        agent_id: agent_id.map(str::to_owned),
        ephemeral: None,
        debug_cli_received_at_ms: None,
        debug_ws_forwarded_at_ms: None,
        event_type: kind.into(),
        data,
    }
}

/// Encode a successful native setup operation.
pub(crate) fn success() -> Value {
    #[derive(Serialize)]
    struct Success {
        success: bool,
    }
    encode(Success { success: true })
}

/// Identify the session that the peer created or resumed.
pub(crate) fn opened(request: &Request, workspace_path: Option<std::path::PathBuf>) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session<'a> {
        session_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        workspace_path: Option<std::path::PathBuf>,
    }
    encode(Session {
        session_id: request.session_id(),
        workspace_path,
    })
}

/// Identify a native turn in the session event chain.
pub(crate) fn turn(turn_id: &str) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Turn<'a> {
        turn_id: &'a str,
    }
    encode(Turn { turn_id })
}

/// Capture a native message acknowledgement or its user event.
pub(crate) fn message(message_id: &str, turn_id: Option<&str>) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Message<'a> {
        message_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        turn_id: Option<&'a str>,
    }
    encode(Message {
        message_id,
        turn_id,
    })
}

/// Capture the model's final message.
pub(crate) fn answer(message_id: &str, content: &str) -> Value {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Answer<'a> {
        message_id: &'a str,
        content: &'a str,
        phase: &'static str,
    }
    encode(Answer {
        message_id,
        content,
        phase: "final_answer",
    })
}

/// Report Copilot's token counts before compaction.
pub(crate) fn compaction_start() -> Value {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct CompactionStart {
        conversation_tokens: u64,
        system_tokens: u64,
        tool_definitions_tokens: u64,
    }
    encode(CompactionStart {
        conversation_tokens: 649,
        system_tokens: 9196,
        tool_definitions_tokens: 42201,
    })
}

/// Report token counts after a successful compaction.
pub(crate) fn compaction_complete() -> Value {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct CompactionComplete {
        success: bool,
        pre_compaction_tokens: u64,
        post_compaction_tokens: u64,
    }
    encode(CompactionComplete {
        success: true,
        pre_compaction_tokens: 52049,
        post_compaction_tokens: 52024,
    })
}

/// Report a supported native version.
pub(crate) fn status() -> Value {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Status<'a> {
        version: &'a str,
    }
    encode(Status { version: "1.0.103" })
}

/// Advertise one model without negotiated capabilities.
pub(crate) fn models() -> Value {
    use github_copilot_sdk::rpc;
    let auto = rpc::Model {
        id: "auto".into(),
        name: "Auto".into(),
        ..Default::default()
    };
    encode(rpc::ModelsListResult {
        models: vec![auto],
        ..Default::default()
    })
}

/// Supply the automatic model and an alternative for a session model change.
pub(crate) fn selection() -> Value {
    use github_copilot_sdk::rpc;
    let auto = rpc::Model {
        id: "auto".into(),
        name: "Auto".into(),
        capabilities: rpc::ModelCapabilities {
            limits: Some(rpc::ModelCapabilitiesLimits {
                max_context_window_tokens: Some(128_000),
                ..Default::default()
            }),
            supports: Some(rpc::ModelCapabilitiesSupports {
                vision: Some(false),
                ..Default::default()
            }),
        },
        ..Default::default()
    };
    let alternate = rpc::Model {
        id: "alternate".into(),
        name: "Alternate".into(),
        ..Default::default()
    };
    encode(rpc::ModelsListResult {
        models: vec![auto, alternate],
        ..Default::default()
    })
}

/// Confirm the identifier of a newly forked session.
pub(crate) fn fork(session_id: &str) -> Value {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session<'a> {
        session_id: &'a str,
    }
    encode(Session { session_id })
}

/// Read one framed SDK request and distinguish collection from a truncated frame.
async fn frame(reader: &mut DuplexStream) -> Option<Request> {
    let mut header = Vec::new();
    loop {
        match reader.read_u8().await {
            Ok(byte) => header.push(byte),
            Err(error)
                if header.is_empty() && error.kind() == std::io::ErrorKind::UnexpectedEof =>
            {
                return None;
            }
            Err(error) => panic!("fixture SDK frame header failed: {error}"),
        }
        if header.ends_with(b"\r\n\r\n") {
            break;
        }
        assert!(header.len() < 1024, "fixture SDK frame header is unbounded");
    }
    let count = std::str::from_utf8(&header)
        .unwrap()
        .trim()
        .strip_prefix("Content-Length: ")
        .unwrap()
        .parse::<usize>()
        .unwrap();
    assert!(count < 64 * 1024);
    let mut body = vec![0; count];
    reader
        .read_exact(&mut body)
        .await
        .expect("fixture peer reads complete request");
    Some(serde_json::from_slice(&body).expect("fixture SDK request is JSON"))
}
