//! Route native frames to the socket that owns the thread and its early event window.

use super::super::connection::ReceivedMessage;
use super::reply::failure;
use crate::transport::protocol::NativeMessage;
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};
use serde::Deserialize;
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::sync::{
    Arc, Mutex as SyncMutex, Weak,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::mpsc;

/// Keep startup events scoped to their thread and the dispatcher that received them.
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

pub(super) type ThreadCloseSignal = tokio::sync::watch::Sender<bool>;
pub(super) type ThreadCloseWatches =
    Arc<std::sync::Mutex<HashMap<forge_provider_api::ProviderSessionId, Weak<ThreadCloseSignal>>>>;

type RouteKey = (usize, String);

/// Route native thread events and buffer ones that arrive before a thread is bound.
#[derive(Default)]
pub(crate) struct ThreadRoutes {
    threads: HashMap<RouteKey, ThreadRoute>,
    early: HashMap<RouteKey, Vec<(usize, ReceivedMessage)>>,
    buffering_sockets: HashSet<usize>,
}

struct ThreadRoute {
    socket: Weak<SocketRoute>,
    parent: Option<String>,
    turn: Option<String>,
}

struct SocketRoute {
    generation: Arc<()>,
    incoming: mpsc::UnboundedSender<Result<ReceivedMessage, ProviderError>>,
    terminal: tokio::sync::watch::Sender<()>,
    closures: ThreadCloseWatches,
    mcp: Arc<SyncMutex<HashMap<String, Arc<McpStatuses>>>>,
}

#[derive(Clone)]
pub(super) struct SocketRouting {
    runtime: Arc<crate::runtime::CodexRuntime>,
    socket: Arc<SocketRoute>,
}

/// Release unmatched events when the corresponding open or turn ends.
pub(crate) struct ThreadEventBuffer(SocketRouting);

impl Drop for ThreadEventBuffer {
    fn drop(&mut self) {
        self.0.routes()
            .stop_buffering(&self.0.socket);
    }
}

impl SocketRouting {
    /// Bind a reader to the routing registry for this listener generation.
    pub(super) fn new(
        runtime: Arc<crate::runtime::CodexRuntime>,
        generation: Arc<()>,
        incoming: mpsc::UnboundedSender<Result<ReceivedMessage, ProviderError>>,
        terminal: tokio::sync::watch::Sender<()>,
        closures: ThreadCloseWatches,
        mcp: Arc<SyncMutex<HashMap<String, Arc<McpStatuses>>>>,
    ) -> Self {
        Self {
            runtime,
            socket: Arc::new(SocketRoute { generation, incoming, terminal, closures, mcp }),
        }
    }

    /// Keep early notifications for this socket until native identity is established.
    pub(super) fn buffer_thread_events(&self) -> ThreadEventBuffer {
        self.routes().buffering_sockets.insert(self.socket.id());
        ThreadEventBuffer(self.clone())
    }

    /// Claim the root while the reader can still deliver its native notifications.
    pub(super) fn bind_root(
        &self,
        thread: &str,
        operation: ProviderOperation,
        transport_lost: &AtomicBool,
    ) -> Result<(), ProviderError> {
        let mut routes = self.routes();
        if transport_lost.load(Ordering::Acquire) {
            return Err(failure(operation, ProviderErrorKind::BindingClosed));
        }
        if !routes.claim(&self.socket, thread, None) {
            return Err(failure(operation, ProviderErrorKind::HistoryConflict));
        }
        Ok(())
    }

    /// Correlate child events with the current native turn on this socket.
    pub(super) fn bind_turn(&self, thread: &str, turn: &str) {
        if let Some(route) = self.routes().threads.get_mut(&self.socket.key(thread))
            && route.socket.as_ptr() == Arc::as_ptr(&self.socket)
        {
            route.turn = Some(turn.to_owned());
        }
    }

    /// Claim a child for the socket already responsible for its parent.
    pub(super) fn bind_child(&self, parent: &str, child: &str) -> bool {
        self.routes().claim_child(&self.socket, parent, child)
    }

    /// Send a validated notification to the socket bound to its thread.
    pub(super) fn route(&self, frame: ReceivedMessage) {
        self.routes().route(&self.socket, frame);
    }

    fn routes(&self) -> std::sync::MutexGuard<'_, ThreadRoutes> {
        self.runtime.routes.lock().expect("Codex routes are not poisoned")
    }

    /// Remove every claim and pending frame belonging to this socket.
    pub(super) fn retire(&self) {
        let mut routes = self.routes();
        routes.stop_buffering(&self.socket);
        let socket = Arc::as_ptr(&self.socket);
        routes
            .threads
            .retain(|_, route| route.socket.as_ptr() != socket);
    }
}

impl ThreadRoutes {
    fn route(&mut self, reader: &Arc<SocketRoute>, frame: ReceivedMessage) {
        let value = frame.value.as_ref().expect("RPC validated the frame");
        let method = value.get("method").and_then(Value::as_str);
        let params = &value["params"];
        let metadata = (method == Some("thread/started")).then(|| &params["thread"]);
        let thread = metadata
            .and_then(|thread| thread["id"].as_str())
            .or_else(|| params["threadId"].as_str())
            .or_else(|| params["thread_id"].as_str())
            .or_else(|| params["thread"]["id"].as_str())
            .filter(|thread| !thread.trim().is_empty());
        let Some(thread) = thread else {
            // Connection notifications stay local. Unaddressed callbacks have no binding authority.
            if value.get("id").is_none()
                || method
                    .is_some_and(|name| name.starts_with("account/") || name.starts_with("auth/"))
            {
                reader.deliver(frame);
            }
            return;
        };
        let key = reader.key(thread);
        if let Some(socket) = self
            .threads
            .get(&key)
            .and_then(|route| route.socket.upgrade())
        {
            if Arc::ptr_eq(&socket, reader) {
                let children = if self.buffering_sockets.contains(&reader.id()) {
                    self.record_thread_lineage(&key, method, value)
                } else {
                    Vec::new()
                };
                reader.deliver(frame);
                for child in children {
                    self.claim_child(reader, &key.1, &child);
                }
            }
            return;
        }
        if method == Some("thread/closed") && reader.watches_close(thread) {
            reader.deliver(frame);
            return;
        }
        if !self.buffering_sockets.contains(&reader.id()) {
            return;
        }
        if let Some(parent) = metadata.and_then(|thread| thread["parentThreadId"].as_str())
            && self.threads.contains_key(&reader.key(parent))
        {
            if self.claim_child(reader, parent, thread) {
                reader.deliver(frame);
            }
            return;
        }
        self.early
            .entry(key)
            .or_default()
            .push((reader.id(), frame));
    }

    fn record_thread_lineage(
        &mut self,
        key: &RouteKey,
        method: Option<&str>,
        value: &Value,
    ) -> Vec<String> {
        let route = self.threads.get_mut(key).expect("resolved binding route");
        if matches!(method, Some("turn/started" | "turn/completed")) {
            let turn = value["params"]["turn"]["id"]
                .as_str()
                .or_else(|| value["params"]["turnId"].as_str());
            if method == Some("turn/started") {
                route.turn = turn.map(str::to_owned);
            } else if route.turn.as_deref() == turn {
                route.turn = None;
            }
            return Vec::new();
        }
        if !matches!(method, Some("item/started" | "item/completed"))
            || !matches!(
                value["params"]["item"]["type"].as_str(),
                Some("collabAgentToolCall" | "subAgentActivity")
            )
            || value["params"]["turnId"].as_str() != route.turn.as_deref()
            || route.turn.is_none()
        {
            return Vec::new();
        }
        use crate::events::decode::{NativeAddress, agent_lifecycle_list};
        let Ok(message) = NativeMessage::deserialize(value) else {
            return Vec::new();
        };
        let Ok(address) = NativeAddress::deserialize(&message.params) else {
            return Vec::new();
        };
        agent_lifecycle_list(&message, &message.method, &address, &mut Vec::new())
            .unwrap_or_default()
            .into_iter()
            .filter(|event| {
                event.starts_child && event.parent_thread_id.as_deref() == Some(key.1.as_str())
            })
            .filter_map(|event| event.provider_thread_id)
            .collect()
    }

    fn claim_child(&mut self, reader: &Arc<SocketRoute>, parent: &str, child: &str) -> bool {
        if parent == child || child.trim().is_empty() {
            return false;
        }
        let parent_bound = self
            .threads
            .get(&reader.key(parent))
            .is_some_and(|route| route.socket.as_ptr() == Arc::as_ptr(reader));
        parent_bound && self.claim(reader, child, Some(parent))
    }

    fn claim(&mut self, reader: &Arc<SocketRoute>, thread: &str, parent: Option<&str>) -> bool {
        let key = reader.key(thread);
        if let Some(route) = self.threads.get(&key)
            && let Some(socket) = route.socket.upgrade()
        {
            return Arc::ptr_eq(&socket, reader) && route.parent.as_deref() == parent;
        }
        self.threads.insert(
            key.clone(),
            ThreadRoute {
                socket: Arc::downgrade(reader),
                parent: parent.map(str::to_owned),
                turn: None,
            },
        );
        if let Some(frames) = self.early.remove(&key) {
            for (_, frame) in frames
                .into_iter()
                .filter(|(source, _)| *source == reader.id())
            {
                reader.deliver(frame);
            }
        }
        true
    }

    fn stop_buffering(&mut self, reader: &SocketRoute) {
        self.buffering_sockets.remove(&reader.id());
        let socket = std::ptr::from_ref(reader);
        for route in self
            .threads
            .values_mut()
            .filter(|route| route.socket.as_ptr() == socket)
        {
            route.turn = None;
        }
        self.early.retain(|_, frames| {
            frames.retain(|(source, _)| *source != reader.id());
            !frames.is_empty()
        });
    }
}

impl SocketRoute {
    fn deliver(&self, frame: ReceivedMessage) {
        let value = frame.value.as_ref().expect("RPC validated the frame");
        let method = value.get("method").and_then(Value::as_str);
        if terminal_inventory_changed(method) {
            self.terminal.send_replace(());
        }
        if method == Some("mcpServer/startupStatus/updated") {
            if let Ok(update) = Notification::<McpStartup>::deserialize(value) {
                update
                    .params
                    .apply(&mut self.mcp.lock().expect("Codex MCP state is not poisoned"));
            }
            return;
        }
        if method == Some("thread/closed") {
            record_thread_closed(value, &self.closures, &self.mcp);
        }
        let _ = self.incoming.send(Ok(frame));
    }

    fn watches_close(&self, thread: &str) -> bool {
        self.closures
            .lock()
            .expect("thread closure registry is not poisoned")
            .iter()
            .any(|(id, signal)| id.as_str() == thread && signal.strong_count() > 0)
    }

    fn id(&self) -> usize {
        std::ptr::from_ref(self) as usize
    }

    fn key(&self, thread: &str) -> RouteKey {
        (Arc::as_ptr(&self.generation) as usize, thread.to_owned())
    }
}

pub(super) fn record_thread_closed(
    value: &Value,
    watches: &ThreadCloseWatches,
    mcp: &SyncMutex<HashMap<String, Arc<McpStatuses>>>,
) {
    if let Ok(Notification {
        params: ClosedThread { thread_id },
    }) = Notification::<ClosedThread>::deserialize(value)
        && let Ok(id) = forge_provider_api::ProviderSessionId::try_from(thread_id)
    {
        mcp.lock()
            .expect("Codex MCP state is not poisoned")
            .remove(id.as_str());
        if let Some(signal) = watches
            .lock()
            .expect("thread closure registry is not poisoned")
            .remove(&id)
            .and_then(|watch| watch.upgrade())
        {
            signal.send_replace(true);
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

#[derive(Deserialize)]
struct Notification<T> {
    params: T,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ClosedThread {
    thread_id: String,
}

#[cfg(test)]
mod tests {
    use super::*;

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
