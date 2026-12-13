use super::ControlToolDefinition;
use super::control_session::{ControlEndpoint, ControlReply};
use crate::tools::mcp::{CallResult, Empty, Initialization, RequestId, Response};
use crate::error::{Context, Result, ensure};
use forge_provider_api::control::{ToolCall, ToolCallId, ToolOutcome};
use forge_tools::ToolRequest;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::sync::OnceCell;
use tokio_util::sync::CancellationToken;

const ACCEPT_RETRY_DELAY: Duration = Duration::from_millis(250);
const SOCKET_IO_TIMEOUT: Duration = Duration::from_secs(10);

type SessionRegistry = Mutex<HashMap<uuid::Uuid, Arc<McpSession>>>;

enum HttpCommand {
    Post(HttpPayload),
    Delete,
    Unsupported,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum HttpPayload {
    Batch(Vec<Member>),
    Single(Member),
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Member {
    Request {
        #[serde(flatten)]
        request: Request,
    },
    Invalid(serde::de::IgnoredAny),
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Request {
    #[serde(deserialize_with = "supplied")]
    id: Option<RequestId>,
    #[serde(deserialize_with = "optional_field")]
    method: Option<String>,
    params: CallParams,
}

/// An absent ID denotes a notification. Preserve explicit null for validation.
fn supplied<'de, D, T>(field: D) -> Result<Option<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    T::deserialize(field).map(Some)
}

fn optional_field<'de, D, T>(field: D) -> Result<Option<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    Ok(T::deserialize(field).ok())
}

#[derive(Default, Deserialize)]
#[serde(untagged)]
enum CallParams {
    Named {
        #[serde(flatten)]
        call: ToolRequest,
    },
    // ToolRequest accepts every supplied instance, including an explicit null.
    // Only a missing arguments field receives MCP's default empty object.
    WithoutArguments {
        #[serde(flatten)]
        tool: ToolName,
    },
    #[serde(skip)]
    #[default]
    Missing,
    Invalid(serde::de::IgnoredAny),
}

#[derive(Deserialize)]
struct ToolName {
    name: String,
    // Duplicate or malformed fields must not fall back to the argument-free call.
    #[serde(default, deserialize_with = "supplied")]
    arguments: Option<serde::de::IgnoredAny>,
}

/// Keep MCP envelopes typed around the open payload supplied by a control tool.
#[derive(Serialize)]
#[serde(untagged)]
enum Payload {
    Initialization(Initialization),
    Empty(Empty),
    Tools(ToolList),
    Call(CallResult),
}

#[derive(Serialize)]
struct ToolList {
    tools: Vec<ControlToolDefinition>,
}

struct HttpRequest {
    command: HttpCommand,
    session_id: Option<String>,
}

struct HttpResponse {
    status: &'static str,
    body: Vec<u8>,
    opened_session: Option<uuid::Uuid>,
}

impl HttpResponse {
    /// Create a reply without a JSON-RPC response body.
    fn empty(status: &'static str) -> Self {
        Self {
            status,
            body: Vec::new(),
            opened_session: None,
        }
    }
}

#[derive(Default)]
struct McpSession {
    calls: Mutex<HashMap<ToolCallId, Arc<McpCall>>>,
}

struct McpCall {
    request: ToolCall,
    reply: OnceCell<ControlReply>,
}

impl McpSession {
    /// Preserve the first dispatch and its result while this protocol session owns the ID.
    async fn call(&self, handler: &dyn ControlEndpoint, call: ToolCall) -> Result<ControlReply> {
        let record = self
            .calls
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("MCP call registry poisoned")))?
            .entry(call.id.clone())
            .or_insert_with(|| {
                Arc::new(McpCall {
                    request: call.clone(),
                    reply: OnceCell::new(),
                })
            })
            .clone();
        ensure!(
            record.request.same_input(&call),
            "MCP request identity was reused with different tool input"
        );
        Ok(record
            .reply
            .get_or_init(|| async {
                match handler.call(call).await {
                    Ok(reply) => reply,
                    Err(error) => ControlReply {
                        message: format!("{error:#}"),
                        outcome: ToolOutcome::Failed,
                    },
                }
            })
            .await
            .clone())
    }
}

/// Owns the loopback control endpoint for one provider binding.
pub(crate) struct ControlServer {
    /// Retains the unguessable endpoint advertised to the provider for this binding.
    pub(crate) url: String,
    stop: CancellationToken,
    driver: tokio::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
}

impl ControlServer {
    /// Bind before provider startup so required Harness tools cannot race session creation.
    pub(crate) async fn start(handler: Arc<dyn ControlEndpoint>) -> Result<Self> {
        let listener = tokio::net::TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0)).await?;
        let path = format!("/{}", uuid::Uuid::new_v4());
        let url = format!("http://{}{}", listener.local_addr()?, path);
        let stop = CancellationToken::new();
        let stopping = stop.clone();
        let driver = tokio::spawn(async move {
            let admission = Arc::new(tokio::sync::Semaphore::new(16));
            let sessions = Arc::new(SessionRegistry::default());
            let mut connection = tokio::task::JoinSet::new();
            let mut retry_at = None;
            loop {
                tokio::select! {
                    biased;
                    _ = stopping.cancelled() => break,
                    _ = connection.join_next(), if !connection.is_empty() => {}
                    accepted = async {
                        if let Some(retry_at) = retry_at {
                            tokio::time::sleep_until(retry_at).await;
                        }
                        let permit = admission.clone().acquire_owned().await.ok()?;
                        Some(listener.accept().await.map(|(socket, _)| (socket, permit)))
                    } => {
                        let Some(accepted) = accepted else { break };
                        let (socket, permit) = match accepted {
                            Ok(accepted) => accepted,
                            Err(_) => {
                                // Keep the provider's advertised URL live through transient accept errors.
                                retry_at = Some(tokio::time::Instant::now() + ACCEPT_RETRY_DELAY);
                                continue;
                            }
                        };
                        retry_at = None;
                        let handler = handler.clone();
                        let path = path.clone();
                        let sessions = sessions.clone();
                        let stopping = stopping.clone();
                        connection.spawn(async move {
                            let _permit = permit;
                            let _ = serve(socket, &path, handler, sessions, stopping).await;
                        });
                    }
                }
            }
            // Close TCP admission before waiting for already dispatched tools to finish.
            drop(listener);
            while connection.join_next().await.is_some() {}
        });
        Ok(Self {
            url,
            stop,
            driver: tokio::sync::Mutex::new(Some(driver)),
        })
    }

    /// Stop admission and collect every connection already accepted by this endpoint.
    pub(crate) async fn close(&self) -> std::result::Result<(), tokio::task::JoinError> {
        self.stop.cancel();
        let mut driver = self.driver.lock().await;
        if let Some(task) = driver.as_mut() {
            let result = task.await;
            driver.take();
            result?;
        }
        Ok(())
    }
}

impl Drop for ControlServer {
    fn drop(&mut self) {
        self.stop.cancel();
        if let Some(driver) = self.driver.get_mut().take() {
            driver.abort();
        }
    }
}

/// Finish admitted tool effects even if shutdown interrupts reading or writing their HTTP exchange.
async fn serve(
    socket: tokio::net::TcpStream,
    path: &str,
    handler: Arc<dyn ControlEndpoint>,
    sessions: Arc<SessionRegistry>,
    stopping: CancellationToken,
) -> Result<()> {
    let mut reader = BufReader::new(socket);
    let request = tokio::select! {
        biased;
        _ = stopping.cancelled() => return Ok(()),
        request = tokio::time::timeout(SOCKET_IO_TIMEOUT, read_request(&mut reader, path)) => {
            request.context("control request input timed out")?
        }
    };
    let response = match request {
        Ok(request) => respond(request, handler.as_ref(), &sessions, &stopping).await?,
        Err(_) => HttpResponse::empty("400 Bad Request"),
    };
    if let Some(identity) = response.opened_session {
        sessions
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("MCP session registry poisoned")))?
            .insert(identity, Arc::new(McpSession::default()));
        if let Err(error) = write_response(reader.get_mut(), &response, &stopping).await {
            sessions
                .lock()
                .map_err(|_| crate::error::HarnessError::Rejected(format!("MCP session registry poisoned")))?
                .remove(&identity);
            return Err(error);
        }
        return Ok(());
    }
    write_response(reader.get_mut(), &response, &stopping).await
}

/// Parse the endpoint's single HTTP request without allocating from an untrusted declared length.
async fn read_request(
    reader: &mut (impl AsyncBufReadExt + Unpin),
    path: &str,
) -> Result<HttpRequest> {
    let mut line = read_header_line(reader, 8192).await?;
    ensure!(
        line.split_whitespace().nth(1) == Some(path),
        "control endpoint mismatch"
    );
    let method = line
        .split_whitespace()
        .next()
        .unwrap_or_default()
        .to_owned();
    let mut length = None;
    let mut chunked = false;
    let mut session_id = None;
    let mut header_bytes = line.len();
    loop {
        line = read_header_line(reader, 8192 - header_bytes).await?;
        let bytes = line.len();
        ensure!(bytes > 0, "control request ended before headers");
        header_bytes += bytes;
        ensure!(header_bytes <= 8192, "control headers exceed 8192 bytes");
        if line == "\r\n" || line == "\n" {
            break;
        }
        if let Some((name, value)) = line.split_once(':') {
            if name.eq_ignore_ascii_case("content-length") {
                ensure!(length.is_none(), "duplicate HTTP content length");
                length = Some(value.trim().parse::<u64>()?);
            } else if name.eq_ignore_ascii_case("transfer-encoding") {
                ensure!(
                    !chunked && value.trim().eq_ignore_ascii_case("chunked"),
                    "unsupported HTTP transfer encoding"
                );
                chunked = true;
            } else if name.eq_ignore_ascii_case("mcp-session-id") {
                ensure!(session_id.is_none(), "duplicate MCP session identity");
                session_id = Some(value.trim().to_owned());
            }
        }
    }
    ensure!(
        !chunked || length.is_none(),
        "conflicting HTTP body framing"
    );
    let command = match method.as_str() {
        "POST" => {
            let mut body = Vec::new();
            if chunked {
                read_chunked(reader, &mut body).await?;
            } else {
                read_body_bytes(
                    reader,
                    &mut body,
                    length.context("control request requires body framing")?,
                )
                .await?;
            }
            HttpCommand::Post(crate::codec::from_slice(&body)?)
        }
        "DELETE" => HttpCommand::Delete,
        _ => HttpCommand::Unsupported,
    };
    Ok(HttpRequest {
        command,
        session_id,
    })
}

/// Append only bytes the client sent, and verify it fulfilled this part of the HTTP framing.
async fn read_body_bytes(
    reader: &mut (impl AsyncBufReadExt + Unpin),
    body: &mut Vec<u8>,
    length: u64,
) -> Result<()> {
    let mut framed = reader.take(length);
    framed.read_to_end(body).await?;
    ensure!(framed.limit() == 0, "control request ended before its body");
    Ok(())
}

/// Decode HTTP/1.1 chunked framing while keeping trailers outside the request's authority headers.
async fn read_chunked(
    reader: &mut (impl AsyncBufReadExt + Unpin),
    body: &mut Vec<u8>,
) -> Result<()> {
    let mut line = String::new();
    loop {
        line.clear();
        reader.read_line(&mut line).await?;
        let header = line
            .strip_suffix("\r\n")
            .context("invalid HTTP chunk header")?;
        let length = header.split(';').next().unwrap_or_default().trim_end();
        ensure!(
            !length.is_empty() && length.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "invalid HTTP chunk length"
        );
        let length = u64::from_str_radix(length, 16)?;
        if length == 0 {
            break;
        }
        read_body_bytes(reader, body, length).await?;
        let mut end = [0; 2];
        reader.read_exact(&mut end).await?;
        ensure!(&end == b"\r\n", "invalid HTTP chunk terminator");
    }
    loop {
        line.clear();
        reader.read_line(&mut line).await?;
        ensure!(line.ends_with("\r\n"), "invalid HTTP trailer");
        if line == "\r\n" {
            return Ok(());
        }
    }
}

/// Read one metadata line within the remaining header budget.
async fn read_header_line(
    reader: &mut (impl AsyncBufReadExt + Unpin),
    remaining: usize,
) -> Result<String> {
    let mut bytes = Vec::new();
    (&mut *reader)
        .take((remaining + 1) as u64)
        .read_until(b'\n', &mut bytes)
        .await?;
    ensure!(
        bytes.len() <= remaining,
        "control headers exceed 8192 bytes"
    );
    Ok(String::from_utf8(bytes)?)
}

/// Resolve the HTTP session and run only requests that belong to that session.
async fn respond(
    request: HttpRequest,
    handler: &dyn ControlEndpoint,
    sessions: &SessionRegistry,
    stopping: &CancellationToken,
) -> Result<HttpResponse> {
    let HttpRequest {
        command,
        session_id,
    } = request;
    let session = if let Some(session_id) = session_id {
        let Ok(identity) = uuid::Uuid::parse_str(&session_id) else {
            return Ok(HttpResponse::empty("404 Not Found"));
        };
        let mut known = sessions
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("MCP session registry poisoned")))?;
        if matches!(command, HttpCommand::Delete) {
            return Ok(HttpResponse::empty(if known.remove(&identity).is_some() {
                "200 OK"
            } else {
                "404 Not Found"
            }));
        }
        let Some(session) = known.get(&identity) else {
            return Ok(HttpResponse::empty("404 Not Found"));
        };
        Some((identity, session.clone()))
    } else {
        None
    };
    let mut payload = match command {
        HttpCommand::Post(payload) => payload,
        HttpCommand::Delete => return Ok(HttpResponse::empty("400 Bad Request")),
        HttpCommand::Unsupported => return Ok(HttpResponse::empty("405 Method Not Allowed")),
    };
    if let HttpPayload::Single(Member::Request { request }) = &mut payload
        && request.method.as_deref() == Some("initialize")
    {
        let Some(id) = request.id.take().filter(RequestId::valid) else {
            return Ok(HttpResponse::empty("400 Bad Request"));
        };
        if session.is_some() {
            return Ok(HttpResponse::empty("400 Bad Request"));
        }
        return Ok(HttpResponse {
            status: "200 OK",
            body: crate::codec::to_vec(&Response::success(
                id,
                Payload::Initialization(Initialization::new("1")),
            ))?,
            opened_session: Some(uuid::Uuid::new_v4()),
        });
    }
    let Some((identity, session)) = session else {
        return Ok(HttpResponse::empty("400 Bad Request"));
    };
    let body = match payload {
        HttpPayload::Batch(batch) => {
            if batch.is_empty() {
                crate::codec::to_vec(&Response::<Payload>::failure(
                    RequestId::Null,
                    -32600,
                    "Empty MCP request batch".into(),
                ))?
            } else {
                let mut responses = Vec::new();
                for message in batch {
                    ensure!(!stopping.is_cancelled(), "control endpoint retired");
                    if let Some(response) = dispatch(message, handler, identity, &session).await? {
                        responses.push(response);
                    }
                }
                if responses.is_empty() {
                    return Ok(HttpResponse::empty("202 Accepted"));
                }
                crate::codec::to_vec(&responses)?
            }
        }
        HttpPayload::Single(message) => {
            ensure!(!stopping.is_cancelled(), "control endpoint retired");
            let Some(response) = dispatch(message, handler, identity, &session).await? else {
                return Ok(HttpResponse::empty("202 Accepted"));
            };
            crate::codec::to_vec(&response)?
        }
    };
    Ok(HttpResponse {
        status: "200 OK",
        body,
        opened_session: None,
    })
}

/// Dispatch one message from an established MCP session and encode its JSON-RPC response.
async fn dispatch(
    message: Member,
    handler: &dyn ControlEndpoint,
    identity: uuid::Uuid,
    session: &McpSession,
) -> Result<Option<Response<Payload>>> {
    let Member::Request { request } = message else {
        return Ok(Some(Response::failure(
            RequestId::Null,
            -32600,
            "Invalid MCP request".into(),
        )));
    };
    let Some(id) = request.id else {
        return Ok(None);
    };
    if !id.valid() {
        return Ok(Some(Response::failure(
            RequestId::Null,
            -32600,
            "Invalid MCP request identity".into(),
        )));
    }
    let result = match request.method.as_deref().unwrap_or_default() {
        "ping" => Payload::Empty(Empty {}),
        "tools/list" => Payload::Tools(ToolList {
            tools: handler.definitions().await,
        }),
        "tools/call" => {
            Payload::Call(tool_result(request.params, &id, handler, identity, session).await?)
        }
        _ => {
            return Ok(Some(Response::failure(
                id,
                -32601,
                "Unsupported MCP control method".into(),
            )));
        }
    };
    Ok(Some(Response::success(id, result)))
}

/// Keep the existing success payload and expose host tool failure as MCP `isError`.
async fn tool_result(
    params: CallParams,
    id: &RequestId,
    handler: &dyn ControlEndpoint,
    identity: uuid::Uuid,
    session: &McpSession,
) -> Result<CallResult> {
    let id = ToolCallId::new(format!("mcp:{identity}:{}", crate::codec::to_string(id)?))?;
    let call = match params {
        CallParams::Named { call } => call.into_call(id),
        CallParams::WithoutArguments { tool } if tool.arguments.is_none() => {
            ToolCall::new(id, tool.name, Empty {})?
        }
        CallParams::WithoutArguments { .. } | CallParams::Missing | CallParams::Invalid(_) => {
            return Ok(CallResult::failure("Control tool name missing".into()));
        }
    };
    let reply = session.call(handler, call).await;
    match reply {
        Ok(reply) if reply.outcome == ToolOutcome::Succeeded => {
            Ok(CallResult::text(crate::codec::to_string(&reply)?))
        }
        Ok(reply) => Ok(CallResult::failure(reply.message)),
        Err(error) => Ok(CallResult::failure(error.to_string())),
    }
}

/// Bound socket output independently of the admitted effects that produced it.
async fn write_response(
    socket: &mut (impl AsyncWriteExt + Unpin),
    response: &HttpResponse,
    stopping: &CancellationToken,
) -> Result<()> {
    let session_header = response
        .opened_session
        .map(|id| format!("Mcp-Session-Id: {id}\r\n"))
        .unwrap_or_default();
    let header = format!(
        "HTTP/1.1 {}\r\nContent-Type: application/json\r\n{session_header}Content-Length: {}\r\nConnection: close\r\n\r\n",
        response.status,
        response.body.len(),
    );
    tokio::select! {
        biased;
        _ = stopping.cancelled() => crate::error::bail!("control endpoint retired"),
        result = tokio::time::timeout(SOCKET_IO_TIMEOUT, async {
            socket.write_all(header.as_bytes()).await?;
            socket.write_all(&response.body).await
        }) => {
            result.context("control response output timed out")??;
            Ok(())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tools::ToolResult;
    use std::pin::Pin;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::task::{Context, Poll};

    struct FailingTool(AtomicUsize);

    #[async_trait::async_trait]
    impl ControlEndpoint for FailingTool {
        async fn definitions(&self) -> Vec<ControlToolDefinition> {
            Vec::new()
        }

        async fn call(&self, _: ToolCall) -> ToolResult<ControlReply> {
            self.0.fetch_add(1, Ordering::Relaxed);
            Ok(ControlReply {
                message: "refused by tool".into(),
                outcome: ToolOutcome::Failed,
            })
        }
    }

    struct StalledWriter;

    impl tokio::io::AsyncWrite for StalledWriter {
        fn poll_write(
            self: Pin<&mut Self>,
            _: &mut Context<'_>,
            _: &[u8],
        ) -> Poll<std::io::Result<usize>> {
            Poll::Pending
        }

        fn poll_flush(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<std::io::Result<()>> {
            Poll::Pending
        }

        fn poll_shutdown(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<std::io::Result<()>> {
            Poll::Pending
        }
    }

    /// Retire an already stalled response without waiting for the socket deadline.
    #[tokio::test(start_paused = true)]
    async fn stalled_output_ends_at_retirement_or_the_deadline() {
        for retire in [true, false] {
            let stop = CancellationToken::new();
            let response = HttpResponse::empty("200 OK");
            let mut socket = StalledWriter;
            let mut write = Box::pin(write_response(&mut socket, &response, &stop));
            assert!(futures_util::poll!(&mut write).is_pending());
            let expected = if retire {
                stop.cancel();
                "control endpoint retired"
            } else {
                tokio::time::advance(SOCKET_IO_TIMEOUT).await;
                "control response output timed out"
            };
            assert_eq!(write.await.unwrap_err().to_string(), expected);
        }
    }

    /// Confirm a batch replays an exact failed tool request and deletes its session's replay state.
    #[tokio::test]
    async fn tool_replay_and_termination_follow_the_protocol_session() -> Result<()> {
        let handler = FailingTool(AtomicUsize::new(0));
        let stop = CancellationToken::new();
        let identity = uuid::Uuid::new_v4();
        let sessions =
            SessionRegistry::new(HashMap::from([(identity, Arc::new(McpSession::default()))]));
        let request = |command| HttpRequest {
            command,
            session_id: Some(identity.to_string()),
        };
        #[derive(serde::Serialize)]
        struct Call {
            jsonrpc: &'static str,
            method: &'static str,
            id: u32,
            params: CallParameters,
        }
        #[derive(serde::Serialize)]
        struct CallParameters {
            name: &'static str,
            #[serde(skip_serializing_if = "Option::is_none")]
            arguments: Option<Arguments>,
        }
        #[derive(serde::Serialize)]
        struct Arguments {
            change: bool,
        }
        #[derive(serde::Serialize)]
        struct Initialized {
            jsonrpc: &'static str,
            method: &'static str,
        }
        let request_call = |arguments| Call {
            jsonrpc: "2.0",
            method: "tools/call",
            id: 2,
            params: CallParameters {
                name: "fixture",
                arguments,
            },
        };
        let call = request_call(None);
        let changed = request_call(Some(Arguments { change: true }));
        let initialized = Initialized {
            jsonrpc: "2.0",
            method: "notifications/initialized",
        };
        let body = crate::codec::to_string(&(&call, &call, changed, initialized))?;
        let (first, rest) = body.split_at(1);
        let wire = format!(
            "POST /fixture HTTP/1.1\r\nMcp-Session-Id: {identity}\r\nTransfer-Encoding: chunked\r\n\r\n1\r\n{first}\r\n{:x}\r\n{rest}\r\n0\r\nMcp-Session-Id: trailer\r\n\r\n",
            rest.len()
        );
        let mut reader = BufReader::new(wire.as_bytes());
        let result = respond(
            read_request(&mut reader, "/fixture").await?,
            &handler,
            &sessions,
            &stop,
        )
        .await?;
        #[derive(Debug, Deserialize, PartialEq)]
        struct Reply {
            id: u32,
            jsonrpc: String,
            result: CallOutcome,
        }
        #[derive(Debug, Deserialize, PartialEq)]
        #[serde(rename_all = "camelCase")]
        struct CallOutcome {
            is_error: bool,
            content: Vec<TextContent>,
        }
        #[derive(Debug, Deserialize, PartialEq)]
        struct TextContent {
            text: String,
            r#type: String,
        }
        let replies: Vec<Reply> = crate::codec::from_slice(&result.body)?;
        assert_eq!(replies.len(), 3);
        assert_eq!(replies[0], replies[1]);
        assert!(replies[0].result.is_error);
        assert_eq!(replies[0].result.content[0].text, "refused by tool");
        assert!(replies[2].result.is_error);
        assert_eq!(handler.0.load(Ordering::Relaxed), 1);

        let deleted = respond(request(HttpCommand::Delete), &handler, &sessions, &stop).await?;
        assert_eq!(deleted.status, "200 OK");
        assert!(sessions.lock().unwrap().is_empty());
        let old = respond(
            read_request(&mut BufReader::new(wire.as_bytes()), "/fixture").await?,
            &handler,
            &sessions,
            &stop,
        )
        .await?;
        assert_eq!(old.status, "404 Not Found");
        Ok(())
    }
}
