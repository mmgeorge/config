//! Drive adapter regressions through actual SDK framing without starting a native executable.

use serde::Serialize;
use serde_json::Value;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncReadExt, AsyncWriteExt, DuplexStream};

#[derive(Clone, Debug, serde::Deserialize, Serialize)]
#[serde(untagged)]
enum RequestId {
    Number(serde_json::Number),
    Text(String),
}

#[derive(Serialize)]
pub(crate) struct Empty {}

/// A complete serialized payload ready for Content-Length framing.
pub(crate) struct Outbound(Vec<u8>);

fn outbound(message: impl Serialize) -> Outbound {
    Outbound(serde_json::to_vec(&message).expect("fixture native message serializes"))
}

/// Capture SDK framing once and decode each method's own parameters on demand.
#[derive(Clone, Debug, serde::Deserialize)]
pub(crate) struct Request {
    #[serde(default)]
    id: Option<RequestId>,
    pub method: String,
    #[serde(default)]
    params: Value,
}

impl Request {
    /// Read the request fields the peer asserts for this method.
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
    pub(super) async fn notify(&self, notification: &Outbound) {
        write_frame(&mut *self.writer.lock().await, notification).await;
    }
}

/// Connect a native peer to the SDK transport.
pub(super) fn streams(
    mut handler: impl FnMut(&Request) -> Vec<Outbound> + Send + 'static,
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
async fn write_frame(writer: &mut DuplexStream, frame: &Outbound) {
    let body = &frame.0;
    writer
        .write_all(format!("Content-Length: {}\r\n\r\n", body.len()).as_bytes())
        .await
        .expect("fixture peer writes header");
    writer
        .write_all(body)
        .await
        .expect("fixture peer writes value");
    writer.flush().await.expect("fixture peer flushes value");
}

/// Preserve the real SDK request identity when acknowledging its native operation.
pub(super) fn response(request: &Request, result: impl Serialize) -> Outbound {
    #[derive(Serialize)]
    struct Response<'a, T> {
        jsonrpc: &'static str,
        id: &'a Option<RequestId>,
        result: T,
    }
    outbound(Response {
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
pub(crate) fn failure(
    request: &Request,
    code: i32,
    message: &str,
    token: Option<&str>,
) -> Outbound {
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
        id: &'a Option<RequestId>,
        error: RpcError<'a>,
    }
    outbound(Failure {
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
    parent: Option<&str>,
    kind: &str,
    data: impl Serialize,
) -> Outbound {
    session_event(
        session_id,
        event(id, parent, None, kind, "2026-11-02T00:00:00Z", data),
    )
}

/// Deliver an event that already names its agent and ancestry.
pub(crate) fn session_event(session_id: &str, event: copilot_sdk::SessionEvent) -> Outbound {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Params<'a> {
        session_id: &'a str,
        event: copilot_sdk::SessionEvent,
    }
    #[derive(Serialize)]
    struct Notification<'a> {
        jsonrpc: &'static str,
        method: &'static str,
        params: Params<'a>,
    }
    outbound(Notification {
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
    data: impl Serialize,
) -> copilot_sdk::SessionEvent {
    copilot_sdk::SessionEvent {
        id: id.into(),
        timestamp: timestamp.into(),
        parent_id: parent_id.map(str::to_owned),
        agent_id: agent_id.map(str::to_owned),
        ephemeral: None,
        debug_cli_received_at_ms: None,
        debug_ws_forwarded_at_ms: None,
        event_type: kind.into(),
        data: encode(data),
    }
}

/// Encode a successful native setup operation.
pub(crate) fn success() -> impl Serialize {
    #[derive(Serialize)]
    struct Success {
        success: bool,
    }
    Success { success: true }
}

/// Identify the session that the peer created or resumed.
pub(crate) fn opened(
    request: &Request,
    workspace_path: Option<std::path::PathBuf>,
) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session<'a> {
        session_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        workspace_path: Option<std::path::PathBuf>,
    }
    Session {
        session_id: request.session_id(),
        workspace_path,
    }
}

/// Identify a native turn in the session event chain.
pub(crate) fn turn(turn_id: &str) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Turn<'a> {
        turn_id: &'a str,
    }
    Turn { turn_id }
}

/// Capture a native message acknowledgement or its user event.
pub(crate) fn message<'input>(
    message_id: &'input str,
    turn_id: Option<&'input str>,
) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Message<'a> {
        message_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        turn_id: Option<&'a str>,
    }
    Message {
        message_id,
        turn_id,
    }
}

/// Capture the model's final message.
pub(crate) fn answer<'input>(message_id: &'input str, content: &'input str) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Answer<'a> {
        message_id: &'a str,
        content: &'a str,
        phase: &'static str,
    }
    Answer {
        message_id,
        content,
        phase: "final_answer",
    }
}

/// Report Copilot's token counts before compaction.
pub(crate) fn compaction_start() -> impl Serialize {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct CompactionStart {
        conversation_tokens: u64,
        system_tokens: u64,
        tool_definitions_tokens: u64,
    }
    CompactionStart {
        conversation_tokens: 649,
        system_tokens: 9196,
        tool_definitions_tokens: 42201,
    }
}

/// Report token counts after a successful compaction.
pub(crate) fn compaction_complete() -> impl Serialize {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct CompactionComplete {
        success: bool,
        pre_compaction_tokens: u64,
        post_compaction_tokens: u64,
    }
    CompactionComplete {
        success: true,
        pre_compaction_tokens: 52049,
        post_compaction_tokens: 52024,
    }
}

/// Report a supported native version.
pub(crate) fn status() -> impl Serialize {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Status<'a> {
        version: &'a str,
    }
    Status { version: "1.0.129" }
}

/// Advertise one model without negotiated capabilities.
pub(crate) fn models() -> impl Serialize {
    use copilot_sdk::rpc;
    let auto = rpc::Model {
        id: "auto".into(),
        name: "Auto".into(),
        ..Default::default()
    };
    rpc::ModelsListResult {
        models: vec![auto],
        ..Default::default()
    }
}

/// Supply the automatic model and an alternative for a session model change.
pub(crate) fn selection() -> impl Serialize {
    use copilot_sdk::rpc;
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
    rpc::ModelsListResult {
        models: vec![auto, alternate],
        ..Default::default()
    }
}

/// Confirm the identifier of a newly forked session.
pub(crate) fn fork(session_id: &str) -> impl Serialize {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session<'a> {
        session_id: &'a str,
    }
    Session { session_id }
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
