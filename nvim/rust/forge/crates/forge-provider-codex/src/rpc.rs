use super::{CodexConnection, ReceivedMessage};
use forge_provider_api::{
    ProviderError, ProviderFailure,
    error::{ProviderFailureKind, ProviderOperation},
};
use forge_provider_runtime::request_trace::RequestTrace;
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
};
use tokio::sync::{Mutex, OnceCell, mpsc, oneshot, watch};
use tokio::task::JoinHandle;

/// Distinguish a runtime that lacks a request method from every answered reply.
pub(super) enum MethodReply {
    /// The runtime answered the request; the value is its decoded `result`.
    Answered(Value),
    /// The runtime predates the method and rejected its name before reading the request.
    UnknownMethod,
    /// An older rate-limit method requires an account-wide request without parameters.
    LegacyUsageParameters,
    /// The rate-limit method parsed and rejected an invalid thread selector.
    InvalidUsageThread,
    /// The provider explicitly has no quota for the requested account or thread.
    UsageUnavailable,
}

/// Share native RPC methods without serializing their independent send and receive paths.
#[derive(Clone)]
pub(super) struct RpcHandle {
    current: Arc<tokio::sync::RwLock<Arc<NativeRpc>>>,
    replacements: tokio::sync::watch::Sender<()>,
}

pub(super) struct RpcGuard(Arc<NativeRpc>);

impl RpcHandle {
    #[cfg(test)]
    pub(super) fn new(rpc: NativeRpc) -> Self {
        Self::from_shared(Arc::new(rpc))
    }
    /// Retain an already shared native dispatcher through binding replacement.
    pub(super) fn from_shared(rpc: Arc<NativeRpc>) -> Self {
        Self {
            current: Arc::new(tokio::sync::RwLock::new(rpc)),
            replacements: tokio::sync::watch::channel(()).0,
        }
    }
    pub(super) async fn lock(&self) -> RpcGuard {
        RpcGuard(self.current.read().await.clone())
    }
    /// Queue a title on the current socket without waiting for a write or reply.
    /// The dispatcher discards replies without a registered waiter.
    pub(super) fn rename(&self, thread: &str, name: &str) {
        if name.is_empty() {
            return;
        }
        let Ok(rpc) = self.current.try_read() else {
            return;
        };
        let Ok((_, encoded)) =
            rpc.encode_request("thread/name/set", json!({"threadId": thread, "name": name}))
        else {
            return;
        };
        if let Err(error) = rpc.connection.enqueue(encoded) {
            tracing::warn!(target: "forge::provider", event_name = "provider.thread_rename",
                provider = "codex", error = %error);
        }
    }

    pub(super) async fn replace_shared(&self, rpc: Arc<NativeRpc>) -> Arc<NativeRpc> {
        let previous = std::mem::replace(&mut *self.current.write().await, rpc);
        self.replacements.send_replace(());
        previous
    }
    /// Observe dispatcher replacements without querying its current identity repeatedly.
    pub(super) fn replacements(&self) -> tokio::sync::watch::Receiver<()> {
        self.replacements.subscribe()
    }
}

impl RpcGuard {
    /// Clone the dispatcher without exposing the replacement lock.
    pub(super) fn shared(&self) -> Arc<NativeRpc> {
        self.0.clone()
    }
}

impl std::ops::Deref for RpcGuard {
    type Target = NativeRpc;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

type RpcWaiters = Arc<Mutex<HashMap<u64, oneshot::Sender<Result<Value, ProviderError>>>>>;

/// Share one successful model catalog among sockets attached to the same app-server.
#[derive(Clone)]
pub(super) struct ModelCatalog(
    watch::Sender<Arc<OnceCell<Vec<forge_provider_api::ProviderModel>>>>,
);

impl Default for ModelCatalog {
    fn default() -> Self {
        Self(watch::channel(Arc::new(OnceCell::new())).0)
    }
}

impl ModelCatalog {
    pub(super) fn same_runtime(&self, other: &Self) -> bool {
        self.0.same_channel(&other.0)
    }
}

/// Keep startup observations scoped to their thread and the dispatcher that received them.
pub(super) type McpStatuses = HashMap<
    String,
    (
        forge_provider_api::catalog::McpStatus,
        Option<forge_provider_api::SanitizedMessage>,
    ),
>;

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct McpStartup {
    thread_id: Option<String>,
    name: String,
    status: StartupState,
    error: Option<String>,
    failure_reason: Option<String>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "lowercase")]
enum StartupState {
    Starting,
    Ready,
    Failed,
    Cancelled,
    #[serde(other)]
    Unknown,
}

impl McpStartup {
    fn apply(self, threads: &mut HashMap<String, Arc<McpStatuses>>) {
        use forge_provider_api::catalog::McpStatus;
        // A server-wide notice with no thread identity cannot establish binding readiness.
        let Some(thread) = self.thread_id else { return };
        let status = match self.status {
            StartupState::Starting => McpStatus::Loading,
            StartupState::Ready => McpStatus::Connected,
            StartupState::Failed
                if self.failure_reason.as_deref() == Some("reauthenticationRequired") =>
            {
                McpStatus::NeedsAuthentication
            }
            StartupState::Failed => McpStatus::Failed,
            StartupState::Cancelled | StartupState::Unknown => McpStatus::Unavailable,
        };
        Arc::make_mut(threads.entry(thread).or_default()).insert(
            self.name,
            (
                status,
                self.error
                    .as_deref()
                    .and_then(forge_provider_api::SanitizedMessage::mcp_detail),
            ),
        );
    }
}

/// Carry the write's trace until the caller observes or abandons its reply.
pub(super) struct PendingRequest {
    /// Native correlation ID used to retire an unobserved reply.
    pub(super) id: u64,
    trace: RequestTrace,
}

/// Own request correlation and continuously dispatch replies away from session notifications.
pub(super) struct NativeRpc {
    mcp: Arc<Mutex<HashMap<String, Arc<McpStatuses>>>>,
    models: ModelCatalog,
    connection: Arc<CodexConnection>,
    next_id: AtomicU64,
    waiters: RpcWaiters,
    responses: Mutex<HashMap<u64, oneshot::Receiver<Result<Value, ProviderError>>>>,
    methods: Mutex<HashMap<u64, String>>,
    notifications: Mutex<mpsc::UnboundedReceiver<Result<ReceivedMessage, ProviderError>>>,
    reader: Mutex<Option<JoinHandle<()>>>,
    terminal_changes: tokio::sync::watch::Sender<()>,
    closed_threads: tokio::sync::watch::Sender<
        std::collections::HashMap<forge_provider_api::ProviderSessionId, uuid::Uuid>,
    >,
}

impl NativeRpc {
    pub(super) fn model_catalog(&self) -> &ModelCatalog {
        &self.models
    }

    /// Create a response dispatcher that keeps native request waiters independent of its reader.
    pub(super) fn new(connection: CodexConnection) -> Self {
        let models = connection.models.clone();
        let connection = Arc::new(connection);
        let waiters = Arc::new(Mutex::new(HashMap::<
            u64,
            oneshot::Sender<Result<Value, ProviderError>>,
        >::new()));
        let (notification_tx, notifications) = mpsc::unbounded_channel();
        let reader_connection = connection.clone();
        let reader_waiters = waiters.clone();
        let (terminal_changes, _) = tokio::sync::watch::channel(());
        let terminal_updates = terminal_changes.clone();
        let (closed_threads, _) = tokio::sync::watch::channel(std::collections::HashMap::new());
        let thread_updates = closed_threads.clone();
        let mcp = Arc::new(Mutex::new(HashMap::new()));
        let mcp_updates = mcp.clone();
        let model_updates = models.clone();
        let reader = tokio::spawn(async move {
            loop {
                let received = match reader_connection.receive().await {
                    Ok(received) => received,
                    Err(error) => {
                        let error = crate::native_error::codex(error, ProviderOperation::TurnStart);
                        let pending = std::mem::take(&mut *reader_waiters.lock().await);
                        for (_, waiter) in pending {
                            let _ = waiter.send(Err(error.clone()));
                        }
                        let _ = notification_tx.send(Err(error));
                        break;
                    }
                };
                let value = match &received.value {
                    Ok(value) => value,
                    Err(_) => {
                        let error =
                            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
                        let pending = std::mem::take(&mut *reader_waiters.lock().await);
                        for (_, waiter) in pending {
                            let _ = waiter.send(Err(error.clone()));
                        }
                        let _ = notification_tx.send(Err(error));
                        break;
                    }
                };
                if let Some(id) = response_id(value) {
                    if let Some(waiter) = reader_waiters.lock().await.remove(&id) {
                        let _ = waiter.send(decode_frame(received));
                    }
                    continue;
                }
                if uncorrelated_error(value) {
                    // Codex rejects an unparseable request, such as an unknown method, before it
                    // reads the request id. Only a sole waiter can own that rejection; with
                    // several in flight the owner is unknowable, so every waiter fails.
                    let mut waiters = reader_waiters.lock().await;
                    if waiters.len() == 1 {
                        let (_, waiter) = waiters.drain().next().expect("one waiter is pending");
                        let _ = waiter.send(decode_frame(received));
                    } else {
                        let error =
                            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
                        for (_, waiter) in waiters.drain() {
                            let _ = waiter.send(Err(error.clone()));
                        }
                    }
                    continue;
                }
                if terminal_inventory_changed(value) {
                    terminal_updates.send_replace(());
                }
                if value["method"] == "account/updated" {
                    model_updates.0.send_replace(Arc::new(OnceCell::new()));
                }
                if value["method"] == "mcpServer/startupStatus/updated" {
                    if let Ok(update) =
                        serde_json::from_value::<McpStartup>(value["params"].clone())
                    {
                        update.apply(&mut *mcp_updates.lock().await);
                    }
                    continue;
                }
                if value.get("method").and_then(Value::as_str) == Some("thread/closed")
                    && let Some(id) = value.pointer("/params/threadId").and_then(Value::as_str)
                    && let Ok(id) = forge_provider_api::ProviderSessionId::try_from(id.to_owned())
                {
                    mcp_updates.lock().await.remove(id.as_str());
                    thread_updates.send_modify(|closed| {
                        closed.insert(id, uuid::Uuid::new_v4());
                    });
                }
                // RPC responses stay dispatchable while notification consumption is paused.
                if notification_tx.send(Ok(received)).is_err() {
                    break;
                }
            }
        });
        Self {
            mcp,
            models,
            connection,
            next_id: AtomicU64::new(0),
            waiters,
            responses: Mutex::new(HashMap::new()),
            methods: Mutex::new(HashMap::new()),
            notifications: Mutex::new(notifications),
            reader: Mutex::new(Some(reader)),
            terminal_changes,
            closed_threads,
        }
    }

    /// Share a successful catalog read until the app-server or authenticated account changes.
    pub(super) async fn models(
        &self,
        operation: ProviderOperation,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        loop {
            let catalog = self.models.0.borrow().clone();
            let models = catalog
                .get_or_try_init(|| async {
                    let response = self.request("model/list", json!({}), operation).await?;
                    Ok::<_, ProviderError>(super::catalog::parse_model_catalog(&response))
                })
                .await?;
            if Arc::ptr_eq(&catalog, &self.models.0.borrow()) {
                return Ok(models.clone());
            }
        }
    }

    /// Get observations from this thread's native connection, even before its first turn.
    pub(super) async fn mcp_status(&self, thread: &str) -> Arc<McpStatuses> {
        self.mcp
            .lock()
            .await
            .entry(thread.to_owned())
            .or_default()
            .clone()
    }

    /// Reconcile a detail reply only if no newer event or thread close superseded its read.
    pub(super) async fn reconcile_mcp(
        &self,
        thread: &str,
        before: &Arc<McpStatuses>,
        row: &forge_provider_api::catalog::McpDefinition,
    ) {
        if let Some(current) = self.mcp.lock().await.get_mut(thread)
            && Arc::ptr_eq(current, before)
        {
            Arc::make_mut(current)
                .insert(row.name.clone(), (row.status, row.status_detail.clone()));
        }
    }

    /// Subscribe to native events that can change independently owned terminal inventory.
    pub(super) fn terminal_changes(&self) -> tokio::sync::watch::Receiver<()> {
        self.terminal_changes.subscribe()
    }

    /// Subscribe before unsubscribe so an immediate native close cannot be missed.
    pub(super) fn closed_threads(
        &self,
    ) -> tokio::sync::watch::Receiver<
        std::collections::HashMap<forge_provider_api::ProviderSessionId, uuid::Uuid>,
    > {
        self.closed_threads.subscribe()
    }

    /// Send a correlated request while the dispatcher routes its response independently.
    pub(super) async fn request(
        &self,
        method: &str,
        params: Value,
        operation: ProviderOperation,
    ) -> Result<Value, ProviderError> {
        match self.method_request(method, params, operation).await? {
            MethodReply::Answered(result) => Ok(result),
            MethodReply::UnknownMethod
            | MethodReply::LegacyUsageParameters
            | MethodReply::InvalidUsageThread
            | MethodReply::UsageUnavailable => {
                Err(failure(operation, ProviderFailureKind::Rejected))
            }
        }
    }

    /// Send a request whose method an older runtime may not define, reporting that absence apart
    /// from every other rejection so the caller can fall back without guessing at error text.
    pub(super) async fn method_request(
        &self,
        method: &str,
        params: Value,
        operation: ProviderOperation,
    ) -> Result<MethodReply, ProviderError> {
        let request = self.send_request(method, params).await?;
        let id = request.id;
        let response = self.wait_reply(request, operation);
        let context = super::operations::current();
        if let Some(context) = context {
            // These identity-addressed mutations retain late acknowledgement so an expired
            // observer cannot authorize blind creation of another fork or terminal action.
            if matches!(
                method,
                "thread/fork" | "thread/backgroundTerminals/terminate"
            ) {
                return response.await;
            }
            tokio::select! {
                result = response => result,
                reason = context.context.interrupted() => {
                    self.abandon_response(id).await;
                    Err(reason.failure(context.operation, forge_provider_api::ProviderPhase::Observation, if context.changed() { forge_provider_api::FailureDisposition::Uncertain } else { forge_provider_api::FailureDisposition::Unchanged }))
                }
            }
        } else {
            response.await
        }
    }

    /// Await one request response without owning the native session reader lock.
    pub(super) async fn wait_response(
        &self,
        request: PendingRequest,
        operation: ProviderOperation,
    ) -> Result<Value, ProviderError> {
        match self.wait_reply(request, operation).await? {
            MethodReply::Answered(result) => Ok(result),
            MethodReply::UnknownMethod
            | MethodReply::LegacyUsageParameters
            | MethodReply::InvalidUsageThread
            | MethodReply::UsageUnavailable => {
                Err(failure(operation, ProviderFailureKind::Rejected))
            }
        }
    }

    /// Await one request response, separating an unknown-method rejection from decoded results.
    async fn wait_reply(
        &self,
        request: PendingRequest,
        operation: ProviderOperation,
    ) -> Result<MethodReply, ProviderError> {
        let result = self.receive_reply(request.id, operation).await;
        request
            .trace
            .finish(matches!(result, Ok(MethodReply::Answered(_))));
        result
    }

    /// Collect the correlated response and decode the native method result.
    async fn receive_reply(
        &self,
        id: u64,
        operation: ProviderOperation,
    ) -> Result<MethodReply, ProviderError> {
        let receiver = self
            .responses
            .lock()
            .await
            .remove(&id)
            .ok_or_else(|| failure(operation, ProviderFailureKind::Protocol))?;
        let method = self.methods.lock().await.remove(&id).unwrap_or_default();
        // The retained operation owns any observation deadline. Native acknowledgements
        // may arrive at turn end, and cleanup must retain correlation until collection.
        let response = receiver.await;
        self.waiters.lock().await.remove(&id);
        let result = response.map_err(|_| failure(operation, ProviderFailureKind::Transport))??;
        if unknown_method(&result, &method) {
            return Ok(MethodReply::UnknownMethod);
        }
        if method == "account/rateLimits/read"
            && result.get("result").is_none()
            && let Some(reply) = usage_rejection(&result)
        {
            return Ok(reply);
        }
        decode_result(&result, operation, &method).map(MethodReply::Answered)
    }

    /// Release obsolete acknowledgement bookkeeping after positive native lifecycle admission.
    /// Later replies remain correlated to this retired ID and cannot affect a successor request.
    pub(super) async fn abandon_response(&self, id: u64) {
        self.waiters.lock().await.remove(&id);
        self.responses.lock().await.remove(&id);
        self.methods.lock().await.remove(&id);
    }

    /// Write one native notification without adding a JSON-RPC request identity.
    pub(super) async fn notify(&self, method: &str, params: Value) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&json!({"method":method,"params":params}))
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
        self.connection
            .send(encoded)
            .await
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport))
    }

    /// Allocate an ID from the same sequence for awaited and best-effort requests.
    fn encode_request(&self, method: &str, params: Value) -> Result<(u64, String), ProviderError> {
        let id = self
            .next_id
            .fetch_add(1, Ordering::Relaxed)
            .checked_add(1)
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown))?;
        let encoded = serde_json::to_string(&json!({"id":id,"method":method,"params":params}))
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
        Ok((id, encoded))
    }

    /// Send one server request and retain its private response waiter before writing.
    pub(super) async fn send_request(
        &self,
        method: &str,
        params: Value,
    ) -> Result<PendingRequest, ProviderError> {
        super::operations::check()?;
        let mutates = !matches!(
            method,
            "initialize"
                | "config/read"
                | "model/list"
                | "skills/list"
                | "getAuthStatus"
                | "account/read"
                | "thread/read"
                | "thread/loaded/list"
                | "thread/items/list"
                | "mcpServerStatus/list"
                | "thread/backgroundTerminals/list"
                | "account/rateLimits/read"
                | "account/usage/read"
        );
        let (id, encoded) = self.encode_request(method, params)?;
        let (sender, receiver) = oneshot::channel();
        self.waiters.lock().await.insert(id, sender);
        self.responses.lock().await.insert(id, receiver);
        self.methods.lock().await.insert(id, method.to_owned());
        if let Err(error) = super::operations::check() {
            self.abandon_response(id).await;
            return Err(error);
        }
        if mutates {
            super::operations::mark_changed();
        }
        let trace = RequestTrace::start("codex", method);
        if self.connection.send(encoded).await.is_err() {
            trace.finish(false);
            self.waiters.lock().await.remove(&id);
            self.responses.lock().await.remove(&id);
            self.methods.lock().await.remove(&id);
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Transport,
            ));
        }
        Ok(PendingRequest { id, trace })
    }

    /// Receive the next unsolicited notification or server request in wire order.
    pub(super) async fn receive(&self) -> Result<Value, ProviderError> {
        let receive = async {
            self.notifications
                .lock()
                .await
                .recv()
                .await
                .ok_or_else(|| {
                    failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                })?
                .and_then(decode_frame)
        };
        match super::operations::current() {
            Some(context) => tokio::select! {
                result = receive => result,
                reason = context.context.interrupted() => Err(reason.failure(context.operation, forge_provider_api::ProviderPhase::Observation, if context.changed() { forge_provider_api::FailureDisposition::Uncertain } else { forge_provider_api::FailureDisposition::Unchanged })),
            },
            None => receive.await,
        }
    }

    /// Respond to a native server request without exposing its identity to Harness.
    pub(super) async fn respond(&self, id: &Value, result: Value) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&json!({"id":id,"result":result}))
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
        self.connection
            .send(encoded)
            .await
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport))
    }

    /// Reject a native server request when no foreground invocation owns its callbacks.
    pub(super) async fn reject_request(&self, id: &Value) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&json!({
            "id":id,"error":{"code":-32001,"message":"No active provider invocation"}
        }))
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
        self.connection
            .send(encoded)
            .await
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport))
    }

    /// Collect the socket owner and dispatcher after native session work has settled.
    pub(super) async fn close(&self) -> Result<(), ProviderError> {
        // Observation owners must wake before the dispatcher is aborted, including explicit close.
        let pending = std::mem::take(&mut *self.waiters.lock().await);
        for (_, waiter) in pending {
            let _ = waiter.send(Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::BindingClosed,
            )));
        }
        let connection = self
            .connection
            .close()
            .await
            .map_err(|_| failure(ProviderOperation::Shutdown, ProviderFailureKind::Transport));
        let mut reader = self.reader.lock().await;
        let collection = if let Some(running) = reader.as_mut() {
            running.abort();
            let result = match running.await {
                Ok(()) => Ok(()),
                Err(error) if error.is_cancelled() => Ok(()),
                Err(_) => Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Runtime,
                )),
            };
            reader.take();
            result
        } else {
            Ok(())
        };
        match (connection, collection) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }
}

/// Select native lifecycle notifications without copying streamed output into another queue.
fn terminal_inventory_changed(message: &Value) -> bool {
    matches!(
        message.get("method").and_then(Value::as_str),
        Some(
            "item/started"
                | "item/completed"
                | "item/commandExecution/terminalInteraction"
                | "process/exited"
                | "thread/status/changed"
                | "thread/closed"
        )
    )
}

fn decode_frame(received: ReceivedMessage) -> Result<Value, ProviderError> {
    received
        .value
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
}

/// Recognize an error response whose request id the native runtime could not recover.
fn uncorrelated_error(message: &Value) -> bool {
    message.get("method").is_none()
        && message.get("error").is_some()
        && message.get("id").is_none_or(Value::is_null)
}

/// Recognize the serde rejection Codex sends when its request enum has no variant for `method`.
fn unknown_method(message: &Value, method: &str) -> bool {
    !method.is_empty()
        && message.pointer("/error/code").and_then(Value::as_i64) == Some(-32600)
        && message
            .pointer("/error/message")
            .and_then(Value::as_str)
            .is_some_and(|text| text.contains(&format!("unknown variant `{method}`")))
}

fn response_id(message: &Value) -> Option<u64> {
    if message.get("method").is_some() {
        return None;
    }
    message.get("id").and_then(Value::as_u64)
}

fn usage_rejection(message: &Value) -> Option<MethodReply> {
    let code = message.pointer("/error/code")?.as_i64()?;
    let detail = message.pointer("/error/message").and_then(Value::as_str);
    if code == -32600 {
        if message
            .pointer("/error/data/reason")
            .and_then(Value::as_str)
            == Some("usageUnavailable")
            || matches!(
                detail,
                Some(
                    "codex account authentication required to read rate limits"
                        | "chatgpt authentication required to read rate limits"
                )
            )
        {
            return Some(MethodReply::UsageUnavailable);
        }
        if detail.is_some_and(|detail| detail.starts_with("invalid thread id: ")) {
            return Some(MethodReply::InvalidUsageThread);
        }
    }
    if matches!(code, -32600 | -32602)
        && detail.is_some_and(|detail| detail.contains("invalid type: map, expected unit"))
    {
        return Some(MethodReply::LegacyUsageParameters);
    }
    None
}

fn decode_result(
    message: &Value,
    operation: ProviderOperation,
    method: &str,
) -> Result<Value, ProviderError> {
    if message.get("result").is_some() == message.get("error").is_some() {
        return Err(failure(operation, ProviderFailureKind::Protocol));
    }
    let Some(error) = message.get("error") else {
        return Ok(message["result"].clone());
    };
    let code = error.get("code").and_then(Value::as_i64);
    let native_message = error.get("message").and_then(Value::as_str);
    let detail = if operation == ProviderOperation::UsageRead {
        "Native usage request failed"
    } else {
        native_message.unwrap_or("Native error response omitted its message")
    };
    tracing::error!(target: "forge::provider", event_name = "provider.rpc.failed", provider = "codex",
        operation = ?operation, method, code, error = detail);

    let kind = match (method, code, native_message) {
        ("thread/resume" | "thread/fork", Some(-32600), Some(text))
            if text.starts_with("thread ") && text.ends_with(" already has an active writer") =>
        {
            ProviderFailureKind::ResourceConflict
        }
        ("thread/resume", Some(-32600), Some(text))
            if text.starts_with("no rollout found for thread id ")
                || text.starts_with("thread not found: ") =>
        {
            ProviderFailureKind::SessionMissing
        }
        ("turn/start", Some(-32602..=-32600), _) => ProviderFailureKind::Rejected,
        (_, Some(-32600 | -32602), _) => ProviderFailureKind::Rejected,
        (_, Some(-32700 | -32601 | -32603), _) => ProviderFailureKind::Protocol,
        _ => ProviderFailureKind::Unknown,
    };
    let failure = if kind == ProviderFailureKind::ResourceConflict {
        ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Preparation,
            forge_provider_api::FailureDisposition::Unchanged,
        )
    } else {
        observation_failure(operation, kind)
    };
    Err(ProviderError::from_failure(
        failure,
        native_message.map(str::to_owned),
    ))
}

fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    observation_failure(operation, kind).into()
}

/// Preserve the effect evidence available when observing a reply or connection failure.
fn observation_failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderFailure {
    let disposition = if operation == ProviderOperation::UsageRead
        || matches!(
            kind,
            ProviderFailureKind::Rejected | ProviderFailureKind::ResourceConflict
        ) {
        forge_provider_api::error::FailureDisposition::Unchanged
    } else {
        forge_provider_api::error::FailureDisposition::Uncertain
    };
    ProviderFailure::new(operation, kind).at_phase(
        forge_provider_api::error::ProviderPhase::Observation,
        disposition,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use futures_util::{SinkExt, StreamExt};
    use serde_json::json;
    use tokio::net::TcpListener;
    use tokio_tungstenite::{accept_async, tungstenite::Message};

    /// Keep a displayable RPC rejection separate from its typed classification.
    #[test]
    fn startup_diagnostic_codex_rpc_rejection() {
        let error = decode_result(
            &json!({"error":{"code":-32602,"message":"Working directory does not exist","data":"secret-marker"}}),
            ProviderOperation::ThreadOpen,
            "thread/start",
        )
        .unwrap_err();
        let text = error.to_string();
        assert!(text.contains("Working directory does not exist"), "{text}");
        assert!(!text.contains("secret-marker"), "{text}");
        assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::Rejected));
    }

    #[test]
    fn mcp_discovery_rejection_preserves_the_native_message() {
        let error = decode_result(
            &json!({"id": 17, "error": {
                "code": -32602,
                "message": "invalid MCP configuration",
                "data": "private-native-payload"
            }}),
            ProviderOperation::McpList,
            "mcpServerStatus/list",
        )
        .unwrap_err();
        assert_eq!(error.message(), Some("invalid MCP configuration"));
        assert!(!error.to_string().contains("private-native-payload"));
        assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::Rejected));
    }

    /// Prove a native writer rejection settles preparation without leaving cleanup work.
    #[test]
    fn active_writer_conflict_has_unchanged_preparation_evidence() {
        for (method, operation) in [
            ("thread/resume", ProviderOperation::ThreadOpen),
            ("thread/fork", ProviderOperation::ThreadFork),
        ] {
            let message = "thread private-native-id already has an active writer";
            let error = decode_result(
                &json!({"id":17,"error":{"code":-32600,"message":message,"data":"payload-marker"}}),
                operation,
                method,
            )
            .unwrap_err();
            assert_eq!(error.message(), Some(message));
            assert_eq!(error.to_string().matches(message).count(), 1);
            assert!(!format!("{error:?} {error}").contains("payload-marker"));
            let ProviderError::Failure { failure, .. } = error else {
                panic!("writer rejection must retain its typed cause");
            };
            assert_eq!(failure.operation(), operation);
            assert_eq!(failure.kind(), ProviderFailureKind::ResourceConflict);
            assert_eq!(
                failure.phase(),
                forge_provider_api::ProviderPhase::Preparation
            );
            assert_eq!(
                failure.disposition(),
                forge_provider_api::FailureDisposition::Unchanged
            );
        }
    }

    /// A resume of a thread Codex never saved is the one failure that opens a new thread.
    ///
    /// A Stop that ended the app-server during a thread's first turn left an id with no
    /// rollout, and every later open of that session failed with this response.
    #[test]
    fn only_a_missing_rollout_lets_a_resume_open_a_new_thread() {
        let resume = |message: &str| {
            decode_result(
                &json!({"id":17,"error":{"code":-32600,"message":message}}),
                ProviderOperation::ThreadOpen,
                "thread/resume",
            )
            .unwrap_err()
        };
        assert!(super::super::provider::lacks_saved_conversation(&resume(
            "no rollout found for thread id 01a22c6c-0000-7000-8000-000000000000"
        )));
        assert!(!super::super::provider::lacks_saved_conversation(&resume(
            "thread private-native-id already has an active writer"
        )));
        assert!(!super::super::provider::lacks_saved_conversation(&resume(
            "private-native-error"
        )));
    }

    /// Keep method-specific missing-session recognition inside the native response decoder.
    #[test]
    fn provider_error_message_preserves_rpc_classification_and_source() {
        for (method, code, message, expected) in [
            (
                "thread/resume",
                -32602,
                "thread private-native-id already has an active writer",
                ProviderFailureKind::Rejected,
            ),
            (
                "thread/read",
                -32600,
                "thread private-native-id already has an active writer",
                ProviderFailureKind::Rejected,
            ),
            (
                "thread/resume",
                -32600,
                "no rollout found for thread id fixture",
                ProviderFailureKind::SessionMissing,
            ),
            (
                "turn/start",
                -32601,
                "  unexpected reply Δ\nsecond line  ",
                ProviderFailureKind::Rejected,
            ),
            (
                "thread/resume",
                -32600,
                "thread not found: private-native-id",
                ProviderFailureKind::SessionMissing,
            ),
            (
                "thread/resume",
                -32600,
                "private-native-error",
                ProviderFailureKind::Rejected,
            ),
            (
                "thread/unsubscribe",
                -32600,
                "thread not found: private-native-id",
                ProviderFailureKind::Rejected,
            ),
            (
                "turn/start",
                -32602,
                "private-native-error",
                ProviderFailureKind::Rejected,
            ),
            (
                "thread/read",
                -32603,
                "private-native-error",
                ProviderFailureKind::Protocol,
            ),
            (
                "thread/read",
                -32099,
                "private-native-error",
                ProviderFailureKind::Unknown,
            ),
        ] {
            let error = decode_result(
                &json!({"id":17,"error":{"code":code,"message":message,"data":"private-native-payload"}}),
                ProviderOperation::TurnStart,
                method,
            )
            .unwrap_err();
            let failure = error.primary_failure().unwrap();
            assert_eq!(failure.kind(), expected);
            assert_eq!(failure.operation(), ProviderOperation::TurnStart);
            assert_eq!(
                failure.phase(),
                forge_provider_api::ProviderPhase::Observation
            );
            let disposition = if expected == ProviderFailureKind::Rejected {
                forge_provider_api::FailureDisposition::Unchanged
            } else {
                forge_provider_api::FailureDisposition::Uncertain
            };
            assert_eq!(failure.disposition(), disposition);
            assert_eq!(error.message(), Some(message));
            assert_eq!(error.to_string().matches(message).count(), 1);
            assert!(!format!("{error:?} {error}").contains("private-native-payload"));
            let source =
                std::error::Error::source(&error).expect("normalized classification is retained");
            assert!(source.is::<ProviderFailure>());
            assert!(source.source().is_none());
        }
    }

    /// Use the typed fallback when the provider supplied no usable explanation.
    #[test]
    fn provider_error_message_excludes_payload_and_log_placeholders() {
        for reply in [
            json!({"code": -32602}),
            json!({"code": -32602, "message": null}),
            json!({"code": -32602, "message": " \n "}),
            json!({"code": -32602, "message": {"reason": "payload-marker"}}),
        ] {
            let error = decode_result(
                &json!({"error":reply}),
                ProviderOperation::ThreadOpen,
                "thread/resume",
            )
            .unwrap_err();
            assert_eq!(error.message(), None);
            let failure = error.primary_failure().unwrap();
            assert_eq!(failure.kind(), ProviderFailureKind::Rejected);
            assert_eq!(error.to_string(), failure.to_string());
            assert!(!format!("{error:?}").contains("payload-marker"));
        }
    }

    /// Keep native usage errors separate from the generic text used for tracing.
    #[test]
    fn provider_error_message_preserves_usage_reply() {
        let error = decode_result(
            &json!({"error":{"code":-32099,"message":"usage reply Δ"}}),
            ProviderOperation::UsageRead,
            "account/rateLimits/read",
        )
        .unwrap_err();
        assert_eq!(error.message(), Some("usage reply Δ"));
        assert_eq!(
            error.primary_failure().unwrap().disposition(),
            forge_provider_api::FailureDisposition::Unchanged
        );
    }

    /// Reject ambiguous envelopes before selecting a provider message.
    #[test]
    fn provider_error_message_requires_an_error_envelope() {
        assert_eq!(
            response_id(&json!({"id":17,"method":"item/tool/call"})),
            None
        );
        assert_eq!(
            decode_result(
                &json!({"id":17,"result":null}),
                ProviderOperation::TurnStart,
                "turn/start"
            )
            .unwrap(),
            Value::Null
        );
        for malformed in [
            json!({"id":17}),
            json!({"id":17,"result":null,"error":{}}),
            json!({"id":17,"result":null,"error":{"message":"payload-marker"}}),
        ] {
            let error =
                decode_result(&malformed, ProviderOperation::TurnStart, "turn/start").unwrap_err();
            assert_eq!(error.message(), None);
            assert_eq!(
                error.primary_failure().unwrap().kind(),
                ProviderFailureKind::Protocol
            );
        }
    }

    #[test]
    fn mcp_startup_updates_do_not_cross_thread_or_server_boundaries() {
        use forge_provider_api::catalog::McpStatus;
        let mut threads = HashMap::new();
        for (thread, name, status) in [
            (Some("first"), "a", "starting"),
            (Some("first"), "b", "starting"),
            (Some("first"), "a", "ready"),
            (Some("other"), "a", "failed"),
            (None, "b", "ready"),
        ] {
            let update: McpStartup =
                serde_json::from_value(json!({"threadId":thread,"name":name,"status":status}))
                    .unwrap();
            update.apply(&mut threads);
        }
        assert_eq!(threads["first"]["a"].0, McpStatus::Connected);
        assert_eq!(threads["first"]["b"].0, McpStatus::Loading);
        assert_eq!(threads["other"]["a"].0, McpStatus::Failed);
    }

    #[tokio::test]
    async fn response_dispatch_keeps_unrelated_notifications_in_order() {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = listener.local_addr().unwrap();
        let server = tokio::spawn(async move {
            let (stream, _) = listener.accept().await.unwrap();
            let mut socket = accept_async(stream).await.unwrap();
            let request: Value =
                serde_json::from_str(socket.next().await.unwrap().unwrap().to_text().unwrap())
                    .unwrap();
            socket
                .send(Message::Text(
                    json!({
                        "method":"turn/started","params":{"threadId":"thread","turnId":"turn"}
                    })
                    .to_string()
                    .into(),
                ))
                .await
                .unwrap();
            socket
                .send(Message::Text(
                    json!({
                        "id":request["id"],"result":{"turnId":"turn"}
                    })
                    .to_string()
                    .into(),
                ))
                .await
                .unwrap();
        });
        let connection = CodexConnection::connect(&format!("ws://{address}"))
            .await
            .unwrap();
        let rpc = NativeRpc::new(connection);
        let result = rpc
            .request("turn/start", json!({}), ProviderOperation::TurnStart)
            .await
            .unwrap();
        assert_eq!(result["turnId"], "turn");
        let event = rpc.receive().await.unwrap();
        assert_eq!(event["method"], "turn/started");
        rpc.close().await.unwrap();
        server.await.unwrap();
    }
}
