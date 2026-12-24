use super::connection::{CodexConnection, ReceivedMessage};
use crate::transport::protocol::{CallbackId, NativeMessage};
use forge_provider_api::{
    ProviderError,
    error::{ProviderErrorKind, ProviderOperation},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::HashMap,
    sync::{
        Arc, Mutex as SyncMutex, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};
use tokio::sync::{Mutex, mpsc, oneshot};
use tokio::task::JoinHandle;

mod reply;
mod routing;

pub(crate) use reply::MethodReply;
pub(crate) use routing::{McpStatuses, ThreadEventBuffer, ThreadRoutes};
use reply::{decode_reply, failure};
use routing::{SocketRouting, ThreadCloseSignal, ThreadCloseWatches, observe_close};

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

/// Share a replaceable RPC connection while each caller retains its current socket.
#[derive(Clone)]
pub(crate) struct RpcHandle {
    current: Arc<tokio::sync::RwLock<Arc<NativeRpc>>>,
    replacements: tokio::sync::watch::Sender<()>,
}

pub(crate) struct RpcGuard(Arc<NativeRpc>);

impl RpcHandle {
    /// Retain the shared connection during binding replacement.
    pub(crate) fn from_shared(rpc: Arc<NativeRpc>) -> Self {
        Self {
            current: Arc::new(tokio::sync::RwLock::new(rpc)),
            replacements: tokio::sync::watch::channel(()).0,
        }
    }
    /// Get the current connection without holding the replacement lock.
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
    /// Subscribe to socket replacement.
    pub(crate) fn replacements(&self) -> tokio::sync::watch::Receiver<()> {
        self.replacements.subscribe()
    }
}

impl RpcGuard {
    /// Clone the current RPC connection.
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

/// Correlate an outstanding request with the socket that sent it.
pub(crate) struct PendingRequest {
    /// Native correlation ID used to retire an unobserved reply.
    pub(crate) id: u64,
}

/// Own request correlation and continuously dispatch replies away from session notifications.
pub(crate) struct NativeRpc {
    route: Option<SocketRouting>,
    mcp: Arc<SyncMutex<HashMap<String, Arc<McpStatuses>>>>,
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

    /// Open an RPC reader that routes addressed thread notifications.
    pub(crate) fn new(
        connection: CodexConnection,
        runtime: Arc<crate::runtime::CodexRuntime>,
    ) -> Self {
        Self::start_reader(connection, Some(runtime))
    }

    /// Keep native replies and bounded closure watches without accumulating broadcast observations.
    pub(crate) fn control(connection: CodexConnection) -> Self {
        Self::start_reader(connection, None)
    }

    fn start_reader(
        connection: CodexConnection,
        runtime: Option<Arc<crate::runtime::CodexRuntime>>,
    ) -> Self {
        let models = connection.models.clone();
        let connection = Arc::new(connection);
        let waiters = RpcWaiters::default();
        let (incoming, notifications) = mpsc::unbounded_channel();
        let (terminal_changes, _) = tokio::sync::watch::channel(());
        let thread_closures = ThreadCloseWatches::default();
        let mcp = Arc::new(SyncMutex::new(HashMap::new()));
        let transport_lost = Arc::new(AtomicBool::new(false));
        let route = runtime.as_ref().map(|runtime| {
            SocketRouting::new(
                runtime.clone(),
                connection.runtime_id.clone(),
                incoming.clone(),
                terminal_changes.clone(),
                thread_closures.clone(),
                mcp.clone(),
            )
        });
        let reader = tokio::spawn(
            RpcReader {
                connection: connection.clone(),
                runtime,
                route: route.clone(),
                waiters: waiters.clone(),
                incoming,
                models: models.clone(),
                transport_lost: transport_lost.clone(),
                thread_closures: thread_closures.clone(),
                mcp: mcp.clone(),
            }
            .run(),
        );
        Self {
            route,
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

    /// Retain early binding events during a native open or foreground turn.
    pub(crate) fn buffer_thread_events(&self) -> Option<ThreadEventBuffer> {
        self.route.as_ref().map(SocketRouting::buffer_thread_events)
    }

    /// Register the confirmed root before publishing its native binding.
    pub(crate) fn bind_root(
        &self,
        thread: &str,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        self.route
            .as_ref()
            .ok_or_else(|| failure(operation, ProviderErrorKind::BindingClosed))?
            .bind_root(thread, operation, &self.transport_lost)
    }

    /// Correlate native lineage with the original acknowledged turn.
    pub(crate) fn bind_turn(&self, thread: &str, turn: &str) {
        if let Some(route) = &self.route {
            route.bind_turn(thread, turn);
        }
    }

    /// Add the child of a validated native invocation to this socket.
    pub(crate) fn bind_child(&self, parent: &str, child: &str) -> bool {
        self.route.as_ref().is_some_and(|route| route.bind_child(parent, child))
    }
    /// Remove the routes for this writer after the release barrier.
    pub(crate) fn retire_routes(&self) {
        if let Some(route) = &self.route {
            route.retire();
        }
    }

    /// Read the catalog for this binding's launch.
    pub(crate) async fn models(
        &self,
        operation: ProviderOperation,
    ) -> Result<Vec<crate::catalog::CatalogModel>, ProviderError> {
        self.models
            .get_or_read(|| self.read_models(operation))
            .await
    }

    /// Perform the native read after the launch catalog reserves its initialization.
    pub(crate) async fn read_models(
        &self,
        operation: ProviderOperation,
    ) -> Result<Vec<crate::catalog::CatalogModel>, ProviderError> {
        let response = self
            .request_typed(
                "model/list",
                crate::transport::requests::Empty {},
                operation,
            )
            .await?;
        Ok(crate::catalog::parse_model_catalog(response))
    }

    /// Get observations from this thread's native connection, even before its first turn.
    pub(crate) async fn mcp_status(&self, thread: &str) -> Arc<McpStatuses> {
        self.mcp
            .lock()
            .expect("Codex MCP state is not poisoned")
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
        if let Some(current) = self
            .mcp
            .lock()
            .expect("Codex MCP state is not poisoned")
            .get_mut(thread)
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
            .map_err(|source| failure(operation, ProviderErrorKind::Protocol).with_source(source))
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

    /// Send a correlated request while the reader routes its response independently.
    pub(crate) async fn request<Response: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        params: impl Serialize,
        operation: ProviderOperation,
    ) -> Result<serde_json::Result<Response>, ProviderError> {
        self.method_request(method, params, operation).await?.required(operation)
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
        let response = self.receive_reply(request.id, operation);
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
        self.receive_reply(request.id, operation).await?.required(operation)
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
            .ok_or_else(|| failure(operation, ProviderErrorKind::Protocol))?;
        let method = self.methods.lock().await.remove(&id).unwrap_or_default();
        // The retained operation owns any observation deadline. Native acknowledgements
        // may arrive at turn end, and cleanup must retain correlation until collection.
        let response = receiver.await;
        self.waiters.lock().await.remove(&id);
        let result = response.map_err(|source| {
            failure(operation, ProviderErrorKind::Transport).with_source(source)
        })??;
        decode_reply(&result, operation, &method)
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
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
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
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Unknown))?;
        let encoded = serde_json::to_string(&Request {
            id: Some(id),
            method,
            params,
        })
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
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
                failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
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
                    failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
                })?
                .and_then(decode_frame)
                .and_then(|frame| {
                    NativeMessage::deserialize(frame).map_err(|source| {
                        failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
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
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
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
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
        })?;
        self.connection.send(encoded).await.map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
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
        // Observation owners must wake before the reader is aborted, including explicit close.
        let error = failure(ProviderOperation::ThreadClose, ProviderErrorKind::BindingClosed);
        fail_waiters(&self.waiters, &error).await;
        self.retire_routes();
        let connection = connection.await.map_err(|error| {
            let reason = if error.is_panic() {
                "the Codex socket owner panicked during collection"
            } else {
                "the Codex socket owner was cancelled before collection"
            };
            ProviderError::from_failure(
                forge_provider_api::ProviderOperationError::new(
                    ProviderOperation::Shutdown,
                    ProviderErrorKind::Transport,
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
                    forge_provider_api::ProviderOperationError::new(
                        ProviderOperation::Shutdown,
                        ProviderErrorKind::Runtime,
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

struct RpcReader {
    connection: Arc<CodexConnection>,
    runtime: Option<Arc<crate::runtime::CodexRuntime>>,
    route: Option<SocketRouting>,
    waiters: RpcWaiters,
    incoming: mpsc::UnboundedSender<Result<ReceivedMessage, ProviderError>>,
    models: Arc<ModelCatalog>,
    transport_lost: Arc<AtomicBool>,
    thread_closures: ThreadCloseWatches,
    mcp: Arc<SyncMutex<HashMap<String, Arc<McpStatuses>>>>,
}

impl RpcReader {
    async fn run(self) {
        let error = loop {
            match self.connection.receive().await {
                Ok(frame) => {
                    if let Err(error) = self.route_frame(frame).await {
                        break error;
                    }
                }
                Err(error) => break self.connection_failure(error).await,
            }
        };
        fail_waiters(&self.waiters, &error).await;
        let _ = self.incoming.send(Err(error));
        if let Some(route) = &self.route {
            route.retire();
        }
    }

    async fn route_frame(&self, frame: ReceivedMessage) -> Result<(), ProviderError> {
        let value = frame.value.as_ref().map_err(|_| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
        })?;
        let header = Header::deserialize(value).ok();
        if let Some(id) = header.as_ref().and_then(Header::response_id) {
            if let Some(waiter) = self.waiters.lock().await.remove(&id) {
                let _ = waiter.send(decode_frame(frame));
            }
            return Ok(());
        }
        if header.as_ref().is_some_and(Header::uncorrelated_error) {
            self.reject_uncorrelated(frame).await;
            return Ok(());
        }
        let method = header.and_then(|header| header.method);
        if method == Some("account/updated") {
            self.models.invalidate();
        }
        if let Some(route) = &self.route {
            route.route(frame);
        } else if method == Some("thread/closed") {
            observe_close(value, &self.thread_closures, &self.mcp);
        }
        Ok(())
    }

    async fn reject_uncorrelated(&self, frame: ReceivedMessage) {
        // Codex can reject an unknown method before reading its request ID. A sole
        // waiter owns that rejection. With multiple waiters the owner is unknowable.
        let mut waiters = self.waiters.lock().await;
        if waiters.len() == 1 {
            let (_, waiter) = waiters.drain().next().expect("one waiter is pending");
            let _ = waiter.send(decode_frame(frame));
            return;
        }
        let error = failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol);
        for (_, waiter) in waiters.drain() {
            let _ = waiter.send(Err(error.clone()));
        }
    }

    async fn connection_failure(
        &self,
        error: super::connection::CodexConnectionError,
    ) -> ProviderError {
        use super::connection::CodexConnectionError;
        if !matches!(error, CodexConnectionError::Released) {
            if matches!(error, CodexConnectionError::Transport { .. } | CodexConnectionError::Closed(_)) {
                self.transport_lost.store(true, Ordering::Release);
            }
            self.models.invalidate();
            if let Some(runtime) = &self.runtime {
                runtime.check_disconnect().await;
            }
        }
        crate::error::codex(error, ProviderOperation::TurnStart)
    }
}

async fn fail_waiters(waiters: &RpcWaiters, error: &ProviderError) {
    let pending = std::mem::take(&mut *waiters.lock().await);
    for (_, waiter) in pending {
        let _ = waiter.send(Err(error.clone()));
    }
}

fn decode_frame(received: ReceivedMessage) -> Result<Value, ProviderError> {
    received.value.map_err(|source| {
        failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
    })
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
