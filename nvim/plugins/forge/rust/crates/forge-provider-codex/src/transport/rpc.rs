use super::connection::{CodexConnection, ReceivedMessage};
use crate::transport::protocol::{CallbackId, NativeMessage};
use forge_provider_api::{
    ProviderError, ProviderFailure,
    error::{ProviderFailureKind, ProviderOperation},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::HashMap,
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};
use tokio::sync::{Mutex, mpsc, oneshot};
use tokio::task::JoinHandle;

#[derive(Serialize)]
struct Request<'a, P> {
    #[serde(skip_serializing_if = "Option::is_none")]
    id: Option<u64>,
    method: &'a str,
    params: P,
}

#[derive(Serialize)]
struct Reply<'a, T> {
    id: &'a CallbackId,
    result: T,
}

#[derive(Serialize)]
struct Rejection<'a> {
    id: &'a CallbackId,
    error: NativeError<'a>,
}

#[derive(Serialize)]
struct NativeError<'a> {
    code: i32,
    message: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct RenameThread<'a> {
    thread_id: &'a str,
    name: &'a str,
}

/// Distinguish a runtime that lacks a request method from every answered reply.
pub(crate) enum MethodReply<Response> {
    /// The runtime answered the request; the value is its decoded `result`.
    Answered(serde_json::Result<Response>),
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
pub(crate) struct RpcHandle {
    current: Arc<tokio::sync::RwLock<Arc<NativeRpc>>>,
    replacements: tokio::sync::watch::Sender<()>,
}

pub(crate) struct RpcGuard(Arc<NativeRpc>);

impl RpcHandle {
    /// Retain an already shared native dispatcher through binding replacement.
    pub(crate) fn from_shared(rpc: Arc<NativeRpc>) -> Self {
        Self {
            current: Arc::new(tokio::sync::RwLock::new(rpc)),
            replacements: tokio::sync::watch::channel(()).0,
        }
    }
    pub(crate) async fn lock(&self) -> RpcGuard {
        RpcGuard(self.current.read().await.clone())
    }
    /// Queue a title on the current socket without waiting for a write or reply.
    /// The dispatcher discards replies without a registered waiter.
    pub(crate) fn rename(&self, thread: &str, name: &str) {
        if name.is_empty() {
            return;
        }
        let Ok(rpc) = self.current.try_read() else {
            return;
        };
        let Ok((_, encoded)) = rpc.encode_request(
            "thread/name/set",
            RenameThread {
                thread_id: thread,
                name,
            },
        ) else {
            return;
        };
        let _ = rpc.connection.enqueue(encoded);
    }

    pub(crate) async fn replace_shared(&self, rpc: Arc<NativeRpc>) -> Arc<NativeRpc> {
        let previous = std::mem::replace(&mut *self.current.write().await, rpc);
        self.replacements.send_replace(());
        previous
    }
    /// Observe dispatcher replacements without querying its current identity repeatedly.
    pub(crate) fn replacements(&self) -> tokio::sync::watch::Receiver<()> {
        self.replacements.subscribe()
    }
}

impl RpcGuard {
    /// Clone the dispatcher without exposing the replacement lock.
    pub(crate) fn shared(&self) -> Arc<NativeRpc> {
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

/// Share one native model catalog lookup across compatible launches.
pub(crate) type ModelCatalog =
    forge_provider_api::registration::SharedModels<crate::catalog::CatalogModel>;

/// Keep startup observations scoped to their thread and the dispatcher that received them.
pub(crate) type McpStatuses = HashMap<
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

pub(crate) struct PendingRequest {
    /// Native correlation ID used to retire an unobserved reply.
    pub(crate) id: u64,
}

type ThreadCloseSignal = tokio::sync::watch::Sender<bool>;
type ThreadCloseWatches =
    Arc<std::sync::Mutex<HashMap<forge_provider_api::ProviderSessionId, Weak<ThreadCloseSignal>>>>;

/// Own request correlation and continuously dispatch replies away from session notifications.
pub(crate) struct NativeRpc {
    mcp: Arc<Mutex<HashMap<String, Arc<McpStatuses>>>>,
    models: Arc<ModelCatalog>,
    connection: Arc<CodexConnection>,
    next_id: AtomicU64,
    waiters: RpcWaiters,
    responses: Mutex<HashMap<u64, oneshot::Receiver<Result<Value, ProviderError>>>>,
    methods: Mutex<HashMap<u64, String>>,
    notifications: Mutex<mpsc::UnboundedReceiver<Result<ReceivedMessage, ProviderError>>>,
    reader: Mutex<Option<JoinHandle<()>>>,
    transport_lost: Arc<AtomicBool>,
    terminal_changes: tokio::sync::watch::Sender<()>,
    thread_closures: ThreadCloseWatches,
}

impl NativeRpc {
    /// Get whether the reader observed a transport failure before publishing it to callers.
    pub(crate) fn transport_lost(&self) -> bool {
        self.transport_lost.load(Ordering::Acquire)
    }

    pub(crate) fn belongs_to(&self, runtime_id: &Arc<()>) -> bool {
        Arc::ptr_eq(&self.connection.runtime_id, runtime_id)
    }

    pub(crate) async fn is_connected(&self) -> bool {
        self.reader
            .lock()
            .await
            .as_ref()
            .is_some_and(|reader| !reader.is_finished())
    }

    /// Create a response dispatcher that keeps native request waiters independent of its reader.
    pub(crate) fn new(
        connection: CodexConnection,
        runtime: Arc<crate::runtime::CodexRuntime>,
    ) -> Self {
        Self::dispatch(connection, Some(runtime))
    }

    /// Keep native replies and bounded closure watches without accumulating broadcast observations.
    pub(crate) fn control(connection: CodexConnection) -> Self {
        Self::dispatch(connection, None)
    }

    fn dispatch(
        connection: CodexConnection,
        runtime: Option<Arc<crate::runtime::CodexRuntime>>,
    ) -> Self {
        let notify = runtime.is_some();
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
        let thread_closures = ThreadCloseWatches::default();
        let thread_updates = thread_closures.clone();
        let mcp = Arc::new(Mutex::new(HashMap::new()));
        let mcp_updates = mcp.clone();
        let model_updates = models.clone();
        let transport_lost = Arc::new(AtomicBool::new(false));
        let reader_lost = transport_lost.clone();
        let reader = tokio::spawn(async move {
            loop {
                let received = match reader_connection.receive().await {
                    Ok(received) => received,
                    Err(error) => {
                        if !matches!(error, super::connection::CodexConnectionError::Released) {
                            if matches!(
                                error,
                                super::connection::CodexConnectionError::Transport { .. }
                                    | super::connection::CodexConnectionError::Closed(_)
                            ) {
                                reader_lost.store(true, Ordering::Release);
                            }
                            model_updates.invalidate();
                            if let Some(runtime) = &runtime {
                                runtime.check_disconnect().await;
                            }
                        }
                        let error = crate::error::codex(error, ProviderOperation::TurnStart);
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
                let header = Header::deserialize(value).ok();
                if let Some(id) = header.as_ref().and_then(Header::response_id) {
                    if let Some(waiter) = reader_waiters.lock().await.remove(&id) {
                        let _ = waiter.send(decode_frame(received));
                    }
                    continue;
                }
                if header.as_ref().is_some_and(Header::uncorrelated_error) {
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
                let method = header.and_then(|header| header.method);
                if terminal_inventory_changed(method) {
                    terminal_updates.send_replace(());
                }
                if method == Some("account/updated") {
                    model_updates.invalidate();
                }
                if method == Some("mcpServer/startupStatus/updated") {
                    if notify && let Ok(update) =
                        Notification::<McpStartup>::deserialize(value).map(|notice| notice.params)
                    {
                        update.apply(&mut *mcp_updates.lock().await);
                    }
                    continue;
                }
                if method == Some("thread/closed")
                    && let Ok(Notification {
                        params: ClosedThread { thread_id: id },
                    }) = Notification::<ClosedThread>::deserialize(value)
                    && let Ok(id) = forge_provider_api::ProviderSessionId::try_from(id)
                {
                    mcp_updates.lock().await.remove(id.as_str());
                    if let Some(signal) = thread_updates
                        .lock()
                        .expect("thread closure registry is not poisoned")
                        .remove(&id)
                        .and_then(|watch| watch.upgrade())
                    {
                        signal.send_replace(true);
                    }
                }
                // RPC responses stay dispatchable while notification consumption is paused.
                if notify && notification_tx.send(Ok(received)).is_err() {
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
            transport_lost,
            terminal_changes,
            thread_closures,
        }
    }

    /// Read the catalog for this binding's launch.
    pub(crate) async fn models(
        &self,
        operation: ProviderOperation,
    ) -> Result<Vec<crate::catalog::CatalogModel>, ProviderError> {
        self.models.get_or_read(|| self.read_models(operation)).await
    }

    /// Perform the native read after the launch catalog reserves its initialization.
    pub(crate) async fn read_models(
        &self,
        operation: ProviderOperation,
    ) -> Result<Vec<crate::catalog::CatalogModel>, ProviderError> {
        let response = self
            .request_typed("model/list", crate::transport::requests::Empty {}, operation)
            .await?;
        Ok(crate::catalog::parse_model_catalog(response))
    }

    /// Get observations from this thread's native connection, even before its first turn.
    pub(crate) async fn mcp_status(&self, thread: &str) -> Arc<McpStatuses> {
        self.mcp
            .lock()
            .await
            .entry(thread.to_owned())
            .or_default()
            .clone()
    }

    /// Reconcile a detail reply only if no newer event or thread close superseded its read.
    pub(crate) async fn reconcile_mcp(
        &self,
        thread: &str,
        before: &Arc<McpStatuses>,
        native_name: String,
        row: &forge_provider_api::catalog::McpDefinition,
    ) {
        if let Some(current) = self.mcp.lock().await.get_mut(thread)
            && Arc::ptr_eq(current, before)
        {
            Arc::make_mut(current).insert(native_name, (row.status, row.status_detail.clone()));
        }
    }

    /// Subscribe to native events that can change independently owned terminal inventory.
    pub(crate) fn terminal_changes(&self) -> tokio::sync::watch::Receiver<()> {
        self.terminal_changes.subscribe()
    }

    /// Subscribe before unsubscribe so an immediate native close cannot be missed.
    pub(crate) fn watch_thread_close(
        &self,
        thread: &forge_provider_api::ProviderSessionId,
    ) -> Arc<ThreadCloseSignal> {
        let mut watchers = self
            .thread_closures
            .lock()
            .expect("thread closure registry is not poisoned");
        watchers.retain(|_, watch| watch.strong_count() != 0);
        if let Some(active) = watchers.get(thread).and_then(Weak::upgrade) {
            return active;
        }
        let signal = Arc::new(tokio::sync::watch::channel(false).0);
        watchers.insert(thread.clone(), Arc::downgrade(&signal));
        signal
    }

    /// Decode a correlated reply against the method's response contract.
    pub(crate) async fn request_typed<Response: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        params: impl Serialize,
        operation: ProviderOperation,
    ) -> Result<Response, ProviderError> {
        self.request(method, params, operation)
            .await?
            .map_err(|source| failure(operation, ProviderFailureKind::Protocol).with_source(source))
    }

    /// The operation only needs positive acknowledgement, regardless of payload.
    pub(crate) async fn acknowledge(
        &self,
        method: &str,
        params: impl Serialize,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        self.request_typed::<serde::de::IgnoredAny>(method, params, operation)
            .await
            .map(drop)
    }

    /// Send a correlated request while the dispatcher routes its response independently.
    pub(crate) async fn request<Response: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        params: impl Serialize,
        operation: ProviderOperation,
    ) -> Result<serde_json::Result<Response>, ProviderError> {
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
    pub(crate) async fn method_request<Response: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        params: impl Serialize,
        operation: ProviderOperation,
    ) -> Result<MethodReply<Response>, ProviderError> {
        let request = self.send_request(method, params).await?;
        let id = request.id;
        let response = self.wait_reply(request, operation);
        let context = crate::operation::current();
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
    pub(crate) async fn wait_response<Response: serde::de::DeserializeOwned>(
        &self,
        request: PendingRequest,
        operation: ProviderOperation,
    ) -> Result<serde_json::Result<Response>, ProviderError> {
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
    async fn wait_reply<Response: serde::de::DeserializeOwned>(
        &self,
        request: PendingRequest,
        operation: ProviderOperation,
    ) -> Result<MethodReply<Response>, ProviderError> {
        self.receive_reply(request.id, operation).await
    }

    /// Collect the correlated response and decode the native method result.
    async fn receive_reply<Response: serde::de::DeserializeOwned>(
        &self,
        id: u64,
        operation: ProviderOperation,
    ) -> Result<MethodReply<Response>, ProviderError> {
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
        let result = response.map_err(|source| {
            failure(operation, ProviderFailureKind::Transport).with_source(source)
        })??;
        let rejection = RejectedRequest::deserialize(&result).ok();
        if rejection
            .as_ref()
            .is_some_and(|reply| reply.unknown_method(&method))
        {
            return Ok(MethodReply::UnknownMethod);
        }
        if method == "account/rateLimits/read"
            && let Some(reply) = rejection.and_then(RejectedRequest::usage_rejection)
        {
            return Ok(reply);
        }
        decode_result(&result, operation, &method).map(MethodReply::Answered)
    }

    /// Release obsolete acknowledgement bookkeeping after positive native lifecycle admission.
    /// Later replies remain correlated to this retired ID and cannot affect a successor request.
    pub(crate) async fn abandon_response(&self, id: u64) {
        self.waiters.lock().await.remove(&id);
        self.responses.lock().await.remove(&id);
        self.methods.lock().await.remove(&id);
    }

    /// Write one native notification without adding a JSON-RPC request identity.
    pub(crate) async fn notify(
        &self,
        method: &str,
        params: impl Serialize,
    ) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&Request {
            id: None,
            method,
            params,
        })
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                .with_source(source)
        })
    }

    /// Allocate an ID from the same sequence for awaited and best-effort requests.
    fn encode_request(
        &self,
        method: &str,
        params: impl Serialize,
    ) -> Result<(u64, String), ProviderError> {
        let id = self
            .next_id
            .fetch_add(1, Ordering::Relaxed)
            .checked_add(1)
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown))?;
        let encoded = serde_json::to_string(&Request {
            id: Some(id),
            method,
            params,
        })
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
        })?;
        Ok((id, encoded))
    }

    /// Send one server request and retain its private response waiter before writing.
    pub(crate) async fn send_request(
        &self,
        method: &str,
        params: impl Serialize,
    ) -> Result<PendingRequest, ProviderError> {
        crate::operation::check()?;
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
        if let Err(error) = crate::operation::check() {
            self.abandon_response(id).await;
            return Err(error);
        }
        if mutates {
            crate::operation::mark_changed();
        }
        if let Err(source) = self.connection.send(encoded).await {
            self.waiters.lock().await.remove(&id);
            self.responses.lock().await.remove(&id);
            self.methods.lock().await.remove(&id);
            return Err(
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                    .with_source(source),
            );
        }
        Ok(PendingRequest { id })
    }

    /// Receive the next unsolicited notification or server request in wire order.
    pub(crate) async fn receive(&self) -> Result<NativeMessage, ProviderError> {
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
                .and_then(|frame| {
                    NativeMessage::deserialize(frame).map_err(|source| {
                        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                            .with_source(source)
                    })
                })
        };
        match crate::operation::current() {
            Some(context) => tokio::select! {
                result = receive => result,
                reason = context.context.interrupted() => Err(reason.failure(context.operation, forge_provider_api::ProviderPhase::Observation, if context.changed() { forge_provider_api::FailureDisposition::Uncertain } else { forge_provider_api::FailureDisposition::Unchanged })),
            },
            None => receive.await,
        }
    }

    /// Respond to a native server request without exposing its identity to Harness.
    pub(crate) async fn respond(
        &self,
        id: &CallbackId,
        result: impl Serialize,
    ) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&Reply { id, result }).map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                .with_source(source)
        })
    }

    /// Reject a native server request when no foreground invocation owns its callbacks.
    pub(crate) async fn reject_request(&self, id: &CallbackId) -> Result<(), ProviderError> {
        let encoded = serde_json::to_string(&Rejection {
            id,
            error: NativeError {
                code: -32001,
                message: "No active provider invocation",
            },
        })
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                .with_source(source)
        })
    }

    /// Collect the socket owner and dispatcher after native session work has settled.
    pub(crate) async fn close(&self) -> Result<(), ProviderError> {
        self.collect(self.connection.close()).await
    }

    /// Discard this adapter's transport without waiting for a native response.
    pub(crate) async fn disconnect(&self) -> Result<(), ProviderError> {
        self.collect(self.connection.disconnect()).await
    }

    async fn collect(
        &self,
        connection: impl Future<Output = Result<(), tokio::task::JoinError>>,
    ) -> Result<(), ProviderError> {
        // Observation owners must wake before the dispatcher is aborted, including explicit close.
        let pending = std::mem::take(&mut *self.waiters.lock().await);
        for (_, waiter) in pending {
            let _ = waiter.send(Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::BindingClosed,
            )));
        }
        let connection = connection.await.map_err(|error| {
            let reason = if error.is_panic() {
                "the Codex socket owner panicked during collection"
            } else {
                "the Codex socket owner was cancelled before collection"
            };
            ProviderError::from_failure(
                forge_provider_api::ProviderFailure::new(
                    ProviderOperation::Shutdown,
                    ProviderFailureKind::Transport,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Close,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
                Some(reason.into()),
            )
            .with_source(error)
        });
        let mut reader = self.reader.lock().await;
        let collection = if let Some(running) = reader.as_mut() {
            running.abort();
            let result = match running.await {
                Ok(()) => Ok(()),
                Err(error) if error.is_cancelled() => Ok(()),
                Err(error) => Err(ProviderError::from_failure(
                    forge_provider_api::ProviderFailure::new(
                        ProviderOperation::Shutdown,
                        ProviderFailureKind::Runtime,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                    Some(if error.is_panic() {
                        "the Codex dispatcher panicked during collection".into()
                    } else {
                        "the Codex dispatcher could not be joined during collection".into()
                    }),
                )
                .with_source(error)),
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
fn terminal_inventory_changed(method: Option<&str>) -> bool {
    matches!(
        method,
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
    received.value.map_err(|source| {
        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
    })
}

#[derive(Deserialize)]
struct Notification<T> {
    params: T,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ClosedThread {
    thread_id: String,
}

#[derive(Deserialize)]
struct Header<'a> {
    method: Option<&'a str>,
    id: Option<Identifier>,
    #[serde(default, deserialize_with = "present")]
    error: Option<serde::de::IgnoredAny>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Identifier {
    Request(u64),
    Other(serde::de::IgnoredAny),
}

impl Header<'_> {
    fn response_id(&self) -> Option<u64> {
        match (&self.id, self.method) {
            (Some(Identifier::Request(id)), None) => Some(*id),
            _ => None,
        }
    }
    fn uncorrelated_error(&self) -> bool {
        self.method.is_none() && self.error.is_some() && self.id.is_none()
    }
}

fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Deserialize)]
struct RejectedRequest<'a> {
    #[serde(default, deserialize_with = "present")]
    result: Option<serde::de::IgnoredAny>,
    #[serde(borrow)]
    error: RequestError<'a>,
}

#[derive(Deserialize, Default)]
struct RequestError<'a> {
    code: Option<i64>,
    #[serde(default, borrow, deserialize_with = "error_message")]
    message: Option<&'a str>,
    #[serde(default, borrow, deserialize_with = "error_data")]
    data: Option<ErrorData<'a>>,
}

#[derive(Deserialize)]
struct ErrorData<'a> {
    reason: Option<&'a str>,
}

// A malformed optional explanation must not discard the native error code.
fn error_message<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<&'de str>, D::Error> {
    Ok(<&str>::deserialize(input)
        .ok()
        .filter(|text| !text.trim().is_empty()))
}

fn error_data<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<ErrorData<'de>>, D::Error> {
    Ok(ErrorData::deserialize(input).ok())
}

impl RejectedRequest<'_> {
    fn unknown_method(&self, method: &str) -> bool {
        !method.is_empty()
            && self.error.code == Some(-32600)
            && self
                .error
                .message
                .is_some_and(|text| text.contains(&format!("unknown variant `{method}`")))
    }

    fn usage_rejection<Response>(self) -> Option<MethodReply<Response>> {
        if self.result.is_some() {
            return None;
        }
        let code = self.error.code?;
        let detail = self.error.message;
        if code == -32600 {
            if self.error.data.and_then(|data| data.reason) == Some("usageUnavailable")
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
}

/// A successful envelope may contain a malformed result. Preserve that distinction
/// for callers that must reconcile an acknowledged mutation before reporting errors.
fn response_payload<'de, D: serde::Deserializer<'de>, Response: Deserialize<'de>>(
    input: D,
) -> Result<Option<serde_json::Result<Response>>, D::Error> {
    Ok(Some(
        Response::deserialize(input).map_err(serde::de::Error::custom),
    ))
}

#[derive(Deserialize)]
#[serde(bound(deserialize = "Response: Deserialize<'de>"))]
struct NativeResponse<'a, Response> {
    #[serde(default, deserialize_with = "response_payload")]
    result: Option<serde_json::Result<Response>>,
    #[serde(default, borrow, deserialize_with = "present")]
    error: Option<Option<RequestError<'a>>>,
}

fn decode_result<Response: serde::de::DeserializeOwned>(
    message: &Value,
    operation: ProviderOperation,
    method: &str,
) -> Result<serde_json::Result<Response>, ProviderError> {
    let response = NativeResponse::deserialize(message)
        .map_err(|source| failure(operation, ProviderFailureKind::Protocol).with_source(source))?;
    let error = match (response.result, response.error) {
        (Some(result), None) => return Ok(result),
        (None, Some(error)) => error.unwrap_or_default(),
        _ => return Err(failure(operation, ProviderFailureKind::Protocol)),
    };
    let code = error.code;
    let native_message = error.message;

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

    use ProviderFailureKind::{Protocol, Rejected, ResourceConflict, SessionMissing, Unknown};
    use ProviderOperation::{McpList, ThreadFork, ThreadOpen, TurnStart, UsageRead};
    use forge_provider_api::{
        FailureDisposition::{self, Uncertain, Unchanged},
        ProviderPhase::{self, Observation, Preparation},
    };

    #[derive(Serialize)]
    struct MalformedReply {
        id: u64,
        #[serde(skip_serializing_if = "Option::is_none")]
        result: Option<()>,
        #[serde(skip_serializing_if = "Option::is_none")]
        error: Option<MalformedError>,
    }

    #[derive(Serialize)]
    struct MalformedError {
        code: i32,
        #[serde(skip_serializing_if = "Option::is_none")]
        message: Option<InvalidMessage>,
    }

    #[derive(Serialize)]
    #[serde(untagged)]
    enum InvalidMessage {
        Null,
        Blank(&'static str),
        Details { reason: &'static str },
    }

    #[derive(Serialize)]
    struct FailureFrame<'a> {
        id: u64,
        error: FailureDetails<'a>,
    }

    #[derive(Serialize)]
    struct FailureDetails<'a> {
        code: i32,
        message: &'a str,
        data: &'a str,
    }

    fn assert_rpc_failure(
        operation: ProviderOperation,
        method: &str,
        code: i32,
        message: &str,
        expected: (ProviderFailureKind, ProviderPhase, FailureDisposition),
    ) {
        let error = decode_result::<()>(
            &serde_json::to_value(FailureFrame {
                id: 17,
                error: FailureDetails {
                    code,
                    message,
                    data: "private-native-payload",
                },
            })
            .unwrap(),
            operation,
            method,
        )
        .unwrap_err();
        let failure = error.primary_failure().unwrap();
        assert_eq!(failure.operation(), operation, "{method}");
        assert_eq!(
            (failure.kind(), failure.phase(), failure.disposition()),
            expected,
            "{method} {code}: {message}"
        );
        assert_eq!(error.message(), Some(message));
        assert_eq!(error.to_string().matches(message).count(), 1);
        assert!(!format!("{error:?} {error}").contains("private-native-payload"));
        if method == "thread/resume" {
            assert_eq!(
                crate::provider::history::lacks_saved_conversation(&error),
                expected.0 == SessionMissing,
                "{message}"
            );
        }
    }

    #[test]
    fn rpc_errors_preserve_operation_and_bound_recovery() {
        for (operation, method, code, message) in [
            (
                ThreadOpen,
                "thread/start",
                -32602,
                "Working directory does not exist",
            ),
            (
                McpList,
                "mcpServerStatus/list",
                -32602,
                "invalid configuration",
            ),
            (
                TurnStart,
                "turn/start",
                -32601,
                "  unexpected reply Δ\nsecond line  ",
            ),
        ] {
            assert_rpc_failure(
                operation,
                method,
                code,
                message,
                (Rejected, Observation, Unchanged),
            );
        }
    }

    #[test]
    fn writer_conflict_requires_a_matching_operation_and_code() {
        let conflict = "thread private-native-id already has an active writer";
        for (operation, method) in [(ThreadOpen, "thread/resume"), (ThreadFork, "thread/fork")] {
            assert_rpc_failure(
                operation,
                method,
                -32600,
                conflict,
                (ResourceConflict, Preparation, Unchanged),
            );
        }
        for (method, code) in [("thread/resume", -32602), ("thread/read", -32600)] {
            assert_rpc_failure(
                ThreadOpen,
                method,
                code,
                conflict,
                (Rejected, Observation, Unchanged),
            );
        }
    }

    #[test]
    fn missing_history_allows_recovery_only_on_resume() {
        let absent = "thread not found: private-native-id";
        for message in ["no rollout found for thread id fixture", absent] {
            assert_rpc_failure(
                ThreadOpen,
                "thread/resume",
                -32600,
                message,
                (SessionMissing, Observation, Uncertain),
            );
        }
        assert_rpc_failure(
            ThreadOpen,
            "thread/unsubscribe",
            -32600,
            absent,
            (Rejected, Observation, Unchanged),
        );
    }

    #[test]
    fn unknown_usage_errors_leave_the_thread_unchanged() {
        assert_rpc_failure(
            ThreadOpen,
            "thread/read",
            -32603,
            "bad frame",
            (Protocol, Observation, Uncertain),
        );
        assert_rpc_failure(
            ThreadOpen,
            "thread/read",
            -32099,
            "unrecognized",
            (Unknown, Observation, Uncertain),
        );
        assert_rpc_failure(
            UsageRead,
            "account/rateLimits/read",
            -32099,
            "usage reply Δ",
            (Unknown, Observation, Unchanged),
        );
    }

    /// Use the typed fallback when the provider supplied no usable explanation.
    #[test]
    fn provider_error_message_excludes_payload_and_log_placeholders() {
        for message in [
            None,
            Some(InvalidMessage::Null),
            Some(InvalidMessage::Blank(" \n ")),
            Some(InvalidMessage::Details {
                reason: "payload-marker",
            }),
        ] {
            let reply = serde_json::to_value(MalformedReply {
                id: 17,
                result: None,
                error: Some(MalformedError {
                    code: -32602,
                    message,
                }),
            })
            .unwrap();
            let error = decode_result::<()>(&reply, ProviderOperation::ThreadOpen, "thread/resume")
                .unwrap_err();
            assert_eq!(error.message(), None);
            let failure = error.primary_failure().unwrap();
            assert_eq!(failure.kind(), ProviderFailureKind::Rejected);
            assert_eq!(error.to_string(), failure.to_string());
            assert!(!format!("{error:?}").contains("payload-marker"));
        }
    }

    /// Reject ambiguous envelopes before selecting a provider message.
    #[test]
    fn provider_error_message_requires_an_error_envelope() {
        let callback = Request {
            id: Some(17),
            method: "item/tool/call",
            params: crate::transport::requests::Empty {},
        };
        assert_eq!(
            Header::deserialize(&serde_json::to_value(callback).unwrap())
                .unwrap()
                .response_id(),
            None
        );
        assert!(
            decode_result::<()>(
                &serde_json::to_value(Reply {
                    id: &CallbackId::Number(17.into()),
                    result: ()
                })
                .unwrap(),
                ProviderOperation::TurnStart,
                "turn/start"
            )
            .unwrap()
            .is_ok()
        );
        for frame in [
            MalformedReply {
                id: 17,
                result: None,
                error: None,
            },
            MalformedReply {
                id: 17,
                result: Some(()),
                error: Some(MalformedError {
                    code: -32602,
                    message: None,
                }),
            },
            MalformedReply {
                id: 17,
                result: Some(()),
                error: Some(MalformedError {
                    code: -32602,
                    message: Some(InvalidMessage::Details {
                        reason: "payload-marker",
                    }),
                }),
            },
        ] {
            let malformed = serde_json::to_value(frame).unwrap();
            let error = decode_result::<()>(&malformed, ProviderOperation::TurnStart, "turn/start")
                .unwrap_err();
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
            (Some("first"), "a", StartupState::Starting),
            (Some("first"), "b", StartupState::Starting),
            (Some("first"), "a", StartupState::Ready),
            (Some("other"), "a", StartupState::Failed),
            (None, "b", StartupState::Ready),
        ] {
            let update = McpStartup {
                thread_id: thread.map(str::to_owned),
                name: name.to_owned(),
                status,
                error: None,
                failure_reason: None,
            };
            update.apply(&mut threads);
        }
        assert_eq!(threads["first"]["a"].0, McpStatus::Connected);
        assert_eq!(threads["first"]["b"].0, McpStatus::Loading);
        assert_eq!(threads["other"]["a"].0, McpStatus::Failed);
    }
}
