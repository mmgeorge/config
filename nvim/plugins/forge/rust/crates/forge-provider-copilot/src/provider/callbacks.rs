//! Route native callbacks to the invocation that owns their tools and permissions.

use crate::handle::CopilotSession;
use async_trait::async_trait;
use forge_provider_api::control::{ProviderTools, ToolCall};
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, ProviderPermissions};
use forge_provider_api::session::{BindingId, ResourceLease};
use forge_provider_api::turn_control::{HostTurnStatus, TurnControl};
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use tokio::sync::{Mutex, RwLock};

pub(super) struct InvocationCallbacks {
    pub(super) agent_sink: Option<forge_provider_api::ProviderEventSink>,
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) generation: u64,
    pub(super) permissions: Arc<dyn ProviderPermissions>,
    pub(super) tools: Arc<dyn ProviderTools>,
    pub(super) control: Arc<dyn TurnControl>,
    pub(super) allowed_tools: HashSet<String>,
    pub(super) _resource_lease: Option<Arc<dyn ResourceLease>>,
    pub(super) session_directory: Option<crate::session_directory::SessionDirectory>,
}

impl InvocationCallbacks {
    fn authorize_tool(&self, call: &ToolCall) -> Result<(), ProviderError> {
        if self.allowed_tools.contains(&call.name) {
            return Ok(());
        }
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Authorization,
        ))
    }
}

enum CallbackPhase {
    Foreground,
    Settled,
}

struct CallbackRegistration {
    callbacks: Arc<InvocationCallbacks>,
    phase: CallbackPhase,
}

#[derive(Default)]
pub(super) struct CallbackRouter {
    children: RwLock<HashMap<String, Child>>,
    pub(super) shell: std::sync::OnceLock<Arc<crate::tools::shell_session::ShellSession>>,
    active: RwLock<HashMap<forge_provider_api::InvocationScope, CallbackRegistration>>,
    native_calls: RwLock<HashMap<String, NativeCall>>,
    retired_native_calls: RwLock<HashSet<String>>,
    /// Host tool item the event decoder admitted for each native call, so a permission request
    /// that names only the native call can identify the tool it gates.
    native_call_items: RwLock<HashMap<String, forge_provider_api::ItemId>>,
    mcp_tools: RwLock<HashMap<String, HashSet<String>>>,
    /// Native session whose MCP servers back `mcp_tools`; a catalog miss reads one server on demand.
    mcp_session: RwLock<Option<Arc<copilot_sdk::session::Session>>>,
    next_generation: AtomicU64,
    revoked: std::sync::Mutex<CallbackAdmission>,
    pub(super) running_callbacks: AtomicU64,
    callbacks_changed: tokio::sync::Notify,
    provider_closed: Option<Arc<std::sync::atomic::AtomicBool>>,
    callback_failures: Mutex<Vec<ProviderError>>,
}

/// Keep the event's actor even if the SDK omits it on the tool or permission callback.
#[derive(Clone)]
struct NativeCall {
    parent: Arc<InvocationCallbacks>,
    actor: Option<String>,
}

#[derive(Clone)]
struct Child {
    parent: Arc<InvocationCallbacks>,
    address: forge_provider_api::TurnAddress,
}

#[derive(Default)]
enum CallbackAdmission {
    #[default]
    Open,
    Settled,
    Closed,
}

/// Retain one admitted native callback through asynchronous permission and effect work.
struct NativeCallbackGuard<'a> {
    router: &'a CallbackRouter,
}

impl Drop for NativeCallbackGuard<'_> {
    fn drop(&mut self) {
        self.router.running_callbacks.fetch_sub(1, Ordering::AcqRel);
        self.router.callbacks_changed.notify_waiters();
    }
}

impl CallbackRouter {
    /// Share provider-wide revocation across all bindings before shutdown can await one of them.
    pub(super) fn new(provider_closed: Arc<std::sync::atomic::AtomicBool>) -> Self {
        Self {
            provider_closed: Some(provider_closed),
            ..Self::default()
        }
    }

    /// Admit a callback atomically with revocation so close can collect already admitted work.
    fn begin_callback(&self) -> Result<NativeCallbackGuard<'_>, ProviderError> {
        let revoked = self
            .revoked
            .lock()
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
        if self
            .provider_closed
            .as_ref()
            .is_some_and(|closed| closed.load(Ordering::Acquire))
            || !matches!(*revoked, CallbackAdmission::Open)
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::BindingClosed,
            ));
        }
        self.running_callbacks.fetch_add(1, Ordering::AcqRel);
        Ok(NativeCallbackGuard { router: self })
    }

    async fn record_callback_failure(&self, error: ProviderError) {
        if error.is_clean_cancellation()
            || error
                .primary_failure()
                .is_some_and(|failure| failure.kind() == ProviderFailureKind::BindingClosed)
        {
            return;
        }
        self.callback_failures.lock().await.push(error);
    }

    /// Revoke native effect admission without waiting for network or callback completion.
    pub(super) fn revoke(&self) {
        let mut admission = self
            .revoked
            .lock()
            .expect("callback admission lock is not poisoned");
        if !matches!(*admission, CallbackAdmission::Closed) {
            *admission = CallbackAdmission::Settled;
        }
        self.callbacks_changed.notify_waiters();
    }

    /// Permanently revoke a binding so no late invocation installation can restore admission.
    pub(super) fn close_admission(&self) {
        *self
            .revoked
            .lock()
            .expect("callback admission lock is not poisoned") = CallbackAdmission::Closed;
        self.callbacks_changed.notify_waiters();
    }

    /// Check authority again after an asynchronous permission barrier.
    fn permits_effect(&self) -> bool {
        !self
            .provider_closed
            .as_ref()
            .is_some_and(|closed| closed.load(Ordering::Acquire))
            && matches!(
                *self
                    .revoked
                    .lock()
                    .expect("callback admission lock is not poisoned"),
                CallbackAdmission::Open
            )
    }

    /// Await callbacks already admitted before revocation while retaining their worker owners.
    pub(super) async fn collect_callbacks(&self) {
        loop {
            let changed = self.callbacks_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.running_callbacks.load(Ordering::Acquire) == 0 {
                return;
            }
            changed.await;
        }
    }

    /// Retain canonical tool names independently of the SDK's generated callback aliases.
    /// Retain the session whose MCP servers answer later permission lookups.
    ///
    /// Opening a binding must not wait for MCP startup: a slow or misconfigured server would
    /// otherwise hold `list_tools` until the open deadline and fail the whole binding. A server
    /// can only request permission for a tool once it is running, so the catalog reads that
    /// server's tools when its first permission request arrives.
    pub(super) async fn register_mcp_tools(&self, session: &CopilotSession) {
        *self.mcp_session.write().await = Some(session.inner.clone());
        self.mcp_tools.write().await.clear();
    }

    /// Read one server's tool names into the catalog unless a previous lookup already did.
    async fn load_mcp_server_tools(&self, server: &str) {
        if self.mcp_tools.read().await.contains_key(server) {
            return;
        }
        let Some(native) = self.mcp_session.read().await.clone() else {
            return;
        };
        let Ok(Ok(tools)) = crate::operation::wait(crate::transport::request::typed(
            "session.mcp.listTools",
            native
                .rpc()
                .mcp()
                .list_tools(copilot_sdk::rpc::McpListToolsRequest {
                    server_name: server.to_owned(),
                }),
        ))
        .await
        else {
            return;
        };
        self.mcp_tools.write().await.insert(
            server.to_owned(),
            tools.tools.into_iter().map(|tool| tool.name).collect(),
        );
    }

    /// Resolve only one catalog-backed canonical identity; reject unknown or ambiguous aliases.
    async fn canonical_mcp_target(&self, target: &str) -> Option<String> {
        let (server, requested) = target.split_once('/')?;
        self.load_mcp_server_tools(server).await;
        let catalog = self.mcp_tools.read().await;
        let mut matching = catalog
            .get(server)?
            .iter()
            .filter(|tool| requested == tool.as_str() || requested == format!("{server}-{tool}"));
        let canonical = matching.next()?;
        if matching.next().is_some() {
            return None;
        }
        Some(format!("{server}/{canonical}"))
    }

    pub(super) async fn install(
        &self,
        mut callbacks: InvocationCallbacks,
    ) -> Result<(), ProviderError> {
        {
            let mut admission = self
                .revoked
                .lock()
                .expect("callback admission lock is not poisoned");
            if self
                .provider_closed
                .as_ref()
                .is_some_and(|closed| closed.load(Ordering::Acquire))
                || matches!(*admission, CallbackAdmission::Closed)
            {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingClosed,
                ));
            }
            *admission = CallbackAdmission::Open;
        }
        let mut active = self.active.write().await;
        callbacks.generation = self.next_generation.fetch_add(1, Ordering::Relaxed);
        active.insert(
            callbacks.scope.clone(),
            CallbackRegistration {
                callbacks: Arc::new(callbacks),
                phase: CallbackPhase::Foreground,
            },
        );
        Ok(())
    }

    pub(super) async fn callbacks(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<Arc<InvocationCallbacks>, ProviderError> {
        self.active
            .read()
            .await
            .get(scope)
            .map(|registration| Arc::clone(&registration.callbacks))
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })
    }

    pub(super) async fn retire_all(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let _ = binding;
        self.revoke();
        self.active.write().await.clear();
        let retired = self
            .native_calls
            .read()
            .await
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        self.retired_native_calls.write().await.extend(retired);
        self.native_calls.write().await.clear();
        self.children.write().await.clear();
        self.native_call_items.write().await.clear();
        Ok(())
    }

    /// Bind a positively observed native call only to its original admitted invocation.
    async fn bind_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.bind_call(call_id, scope, None).await
    }

    async fn bind_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
        actor: Option<&str>,
    ) -> Result<(), ProviderError> {
        let callbacks = self.callbacks(scope).await?;
        let mut calls = self.native_calls.write().await;
        if calls
            .get(call_id)
            .is_some_and(|known| known.parent.scope != *scope
                || known.parent.generation != callbacks.generation
                || known.actor.as_deref() != actor)
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            ));
        }
        self.retired_native_calls.write().await.remove(call_id);
        calls.entry(call_id.to_owned()).or_insert_with(|| NativeCall {
            parent: callbacks,
            actor: actor.map(str::to_owned),
        });
        drop(calls);
        self.callbacks_changed.notify_waiters();
        Ok(())
    }

    async fn prune_settled_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
        generation: u64,
    ) {
        let still_owned = self
            .native_calls
            .read()
            .await
            .values()
            .any(|active| active.parent.scope == *scope && active.parent.generation == generation);
        if !still_owned {
            let mut active = self.active.write().await;
            if active.get(scope).is_some_and(|registration| {
                registration.callbacks.generation == generation
                    && matches!(registration.phase, CallbackPhase::Settled)
            }) {
                active.remove(scope);
            }
        }
    }

    /// Release foreground authority only after the prompt or its host settlement finishes.
    pub(super) async fn finish_foreground_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
        generation: u64,
    ) {
        {
            let mut active = self.active.write().await;
            if let Some(registration) = active.get_mut(scope)
                && registration.callbacks.generation == generation
            {
                registration.phase = CallbackPhase::Settled;
            }
        }
        self.prune_settled_scope(scope, generation).await;
        self.callbacks_changed.notify_waiters();
    }

    async fn callbacks_for_native_call(
        &self,
        call_id: &str,
    ) -> Result<NativeCall, ProviderError> {
        loop {
            let changed = self.callbacks_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.retired_native_calls.read().await.contains(call_id) {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            if let Some(callbacks) = self.native_calls.read().await.get(call_id).cloned() {
                return Ok(callbacks);
            }
            let closed = matches!(
                *self
                    .revoked
                    .lock()
                    .expect("callback admission lock is not poisoned"),
                CallbackAdmission::Closed
            ) || self
                .provider_closed
                .as_ref()
                .is_some_and(|closed| closed.load(Ordering::Acquire));
            if closed
                || !self.permits_effect()
                || !self
                    .active
                    .read()
                    .await
                    .values()
                    .any(|registration| matches!(registration.phase, CallbackPhase::Foreground))
            {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            changed.await;
        }
    }
}

#[async_trait]
impl ProviderPermissions for CallbackRouter {
    async fn authorize(
        &self,
        scope: &forge_provider_api::InvocationScope,
        request: PermissionRequest,
    ) -> PermissionResponse {
        match self.callbacks(scope).await {
            Ok(callbacks)
                if callbacks
                    .session_directory
                    .as_ref()
                    .is_some_and(|directory| directory.approves(&request)) =>
            {
                callbacks
                    .permissions
                    .authorize_session_storage(scope, request)
                    .await
            }
            Ok(callbacks) => callbacks.permissions.authorize(scope, request).await,
            Err(error) => {
                self.record_callback_failure(error).await;
                PermissionResponse::Cancelled
            }
        }
    }

    async fn before_tool(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.callbacks(scope)
            .await?
            .permissions
            .before_tool(scope)
            .await
    }
}

#[async_trait]
impl ProviderTools for CallbackRouter {
    async fn call(
        &self,
        scope: &forge_provider_api::InvocationScope,
        call: ToolCall,
    ) -> Result<String, ProviderError> {
        let callbacks = self.callbacks(scope).await?;
        callbacks.authorize_tool(&call)?;
        callbacks.permissions.before_tool(scope).await?;
        callbacks.tools.call(scope, call).await
    }
}

#[async_trait]
impl TurnControl for CallbackRouter {
    async fn before_send(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.callbacks(scope)
            .await?
            .control
            .before_send(scope)
            .await
    }
    async fn receive(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.callbacks(scope).await?.control.receive(scope).await
    }
    async fn close(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.callbacks(scope).await?.control.close(scope).await
    }
    async fn status(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<HostTurnStatus, ProviderError> {
        self.callbacks(scope).await?.control.status(scope).await
    }
}

#[async_trait]
impl NativeCallbackRouter for CallbackRouter {
    async fn bind_child_call(&self, actor: &str, call: &str) -> Result<(), ProviderError> {
        let child = self.children.read().await.get(actor).cloned().ok_or_else(rejected_child)?;
        self.bind_call(call, &child.parent.scope, Some(actor)).await
    }

    async fn start_child(
        &self, scope: &forge_provider_api::InvocationScope, actor: &str,
        data: &copilot_sdk::session_events::SubagentStartedData, now_ms: i64,
    ) -> Result<Option<forge_provider_runtime::agent::ObservedAgent>, ProviderError> {
        let Some(launch) = self.native_calls.read().await.get(&data.tool_call_id).cloned() else {
            return Ok(None);
        };
        let parent = launch.parent;
        if &parent.scope != scope || self.children.read().await.contains_key(actor) {
            return Ok(None);
        }
        let Some(sink) = &parent.agent_sink else { return Ok(None) };
        let id = forge_provider_api::AgentId::new(actor).map_err(|_| rejected_child())?;
        let observed = forge_provider_runtime::agent::ObservedAgent::start(
            sink, scope, id,
            forge_provider_api::AgentDescription {
                model: None,
                reasoning_effort: None,
            definition: forge_provider_api::AgentProfile::Known(
                    data.agent_type.as_ref().filter(|name| !name.is_empty())
                        .unwrap_or(&data.agent_name).clone(),
                ),
                nickname: Some(data.agent_display_name.clone()),
                delegation: None, thread_id: None, parent_agent_id: None, task: None,
            }, now_ms,
        ).await?;
        self.children.write().await.insert(actor.to_owned(), Child {
            parent, address: observed.address().clone(),
        });
        Ok(Some(observed))
    }

    async fn end_child(&self, actor: &str) {
        if let Some(child) = self.children.write().await.remove(actor) {
            let calls = self.native_calls.read().await.iter()
                .filter(|(_, call)| call.actor.as_deref() == Some(actor))
                .map(|(id, _)| id.clone()).collect::<Vec<_>>();
            for id in calls {
                self.release_owned_native_call(&id, &child.parent.scope).await;
            }
        }
    }

    async fn before_child(&self, actor: &str) -> Result<(), ProviderError> {
        let _guard = self.begin_callback()?;
        let child = self.children.read().await.get(actor).cloned().ok_or_else(rejected_child)?;
        child.parent.permissions.before_observed_child(&child.parent.scope, &child.address).await
    }

    async fn call_child(&self, actor: &str, call: ToolCall) -> Result<forge_provider_api::control::ToolReply, ProviderError> {
        let _guard = self.begin_callback()?;
        let child = self.children.read().await.get(actor).cloned().ok_or_else(rejected_child)?;
        child.parent.authorize_tool(&call)?;
        self.before_child(actor).await?;
        child.parent.tools.call_observed_child_reply(&child.parent.scope, &child.address, call).await
    }

    async fn authorize_child(&self, actor: &str, request: PermissionRequest) -> PermissionResponse {
        let Ok(_guard) = self.begin_callback() else { return PermissionResponse::Cancelled };
        let Some(child) = self.children.read().await.get(actor).cloned() else { return PermissionResponse::Cancelled };
        child.parent.permissions.authorize_observed_child(&child.parent.scope, &child.address, request).await
    }

    fn shell(&self) -> Option<Arc<crate::tools::shell_session::ShellSession>> {
        self.shell.get().cloned()
    }

    async fn take_callback_failures(&self) -> Vec<ProviderError> {
        std::mem::take(&mut *self.callback_failures.lock().await)
    }

    /// Wait for the exact observed outer call before admitting a helper-side permission or tool.
    async fn before_shell_native(&self, call_id: &str) -> Result<(), ProviderError> {
        let mut cancellation = self.shell().map(|shell| shell.cancellation());
        let native = self.native_calls.read().await.get(call_id).map(|call| call.parent.clone());
        let original = if let Some(callbacks) = native {
            callbacks
        } else {
            let active = self.active.read().await;
            let mut foreground = active
                .values()
                .filter(|registration| matches!(registration.phase, CallbackPhase::Foreground));
            let original = foreground
                .next()
                .map(|registration| Arc::clone(&registration.callbacks));
            if foreground.next().is_some() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ResourceConflict,
                ));
            }
            original.ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected)
            })?
        };
        loop {
            let changed = self.callbacks_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if !self.permits_effect() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingClosed,
                ));
            }
            if original.control.status(&original.scope).await?.cancelled {
                return Err(ProviderError::Cancelled);
            }
            if let Some(callbacks) = self.native_calls.read().await.get(call_id).cloned() {
                if callbacks.parent.scope != original.scope || callbacks.parent.generation != original.generation
                {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                break;
            }
            if !self
                .active
                .read()
                .await
                .get(&original.scope)
                .is_some_and(|registration| {
                    registration.callbacks.generation == original.generation
                        && matches!(registration.phase, CallbackPhase::Foreground)
                })
            {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            tokio::select! {
                _ = changed => {},
                _ = async {
                    match cancellation.as_mut() {
                        Some(cancellation) => { let _ = cancellation.changed().await; },
                        None => std::future::pending::<()>().await,
                    }
                } => return Err(ProviderError::Cancelled),
            }
        }
        original.permissions.before_tool(&original.scope).await?;
        if original.control.status(&original.scope).await?.cancelled {
            return Err(ProviderError::Cancelled);
        }
        if !self.permits_effect() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(())
    }

    async fn call_native(
        &self,
        call_id: &str,
        mut call: ToolCall,
    ) -> Result<forge_provider_api::control::ToolReply, ProviderError> {
        let _callback = self.begin_callback()?;
        call.id = forge_provider_api::control::ToolCallId::new(call_id)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
        let native = self.callbacks_for_native_call(call_id).await?;
        if let Some(actor) = native.actor {
            return self.call_child(&actor, call).await;
        }
        let callbacks = native.parent;
        callbacks.authorize_tool(&call)?;
        callbacks.permissions.before_tool(&callbacks.scope).await?;
        call.item_id = self.native_call_items.read().await.get(call_id).cloned();
        if !self.permits_effect() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::BindingClosed,
            ));
        }
        callbacks.tools.call_reply(&callbacks.scope, call).await
    }

    async fn authorize_native(
        &self,
        call_id: &str,
        mut request: PermissionRequest,
    ) -> PermissionResponse {
        let _callback = match self.begin_callback() {
            Ok(callback) => callback,
            Err(error) => {
                self.record_callback_failure(error).await;
                return PermissionResponse::Cancelled;
            }
        };
        if let Some(item_id) = self.native_call_items.read().await.get(call_id) {
            request.subject =
                forge_provider_api::permissions::PermissionSubject::Tool(item_id.clone());
        }
        for target in &mut request.target_list {
            if let forge_provider_api::permissions::PermissionTarget::Mcp { target } = target {
                let Some(canonical) = self.canonical_mcp_target(target).await else {
                    return PermissionResponse::Deny {
                        reason: Some("MCP tool identity is unavailable or ambiguous.".into()),
                    };
                };
                *target = canonical;
            }
        }
        let callbacks = match self.callbacks_for_native_call(call_id).await {
            Ok(native) => native.parent,
            Err(error) => {
                self.record_callback_failure(error).await;
                return PermissionResponse::Cancelled;
            }
        };
        let response = if callbacks
            .session_directory
            .as_ref()
            .is_some_and(|directory| directory.approves(&request))
        {
            callbacks
                .permissions
                .authorize_session_storage(&callbacks.scope, request)
                .await
        } else {
            callbacks
                .permissions
                .authorize(&callbacks.scope, request)
                .await
        };
        if self.permits_effect() {
            response
        } else {
            PermissionResponse::Cancelled
        }
    }

    async fn before_tool_native(&self, tool: NativeToolIdentity<'_>) -> Result<(), ProviderError> {
        let call_id = match tool {
            NativeToolIdentity::Call(call_id) => Some(call_id),
            NativeToolIdentity::RootHook => None,
        };
        let _callback = self.begin_callback()?;
        let callbacks = match call_id {
            Some(call_id) => vec![self.callbacks_for_native_call(call_id).await?.parent],
            // The SDK's pre-tool hook has no call identity. Fence all retained invocation
            // barriers for this binding instead of attributing the tool to a guessed owner.
            None => self
                .active
                .read()
                .await
                .values()
                .map(|registration| Arc::clone(&registration.callbacks))
                .collect(),
        };
        if callbacks.is_empty() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ));
        }
        for callbacks in callbacks {
            callbacks.permissions.before_tool(&callbacks.scope).await?;
            if callbacks.control.status(&callbacks.scope).await?.cancelled {
                return Err(ProviderError::Cancelled);
            }
        }
        if !self.permits_effect() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(())
    }

    async fn bind_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        CallbackRouter::bind_native_call(self, call_id, scope).await
    }

    async fn release_owned_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) {
        let mut calls = self.native_calls.write().await;
        let original_scope = calls.get(call_id).map(|callbacks| &callbacks.parent.scope);
        if original_scope != Some(scope) {
            return;
        }
        let callbacks = calls.remove(call_id).map(|call| call.parent);
        self.native_call_items.write().await.remove(call_id);
        self.retired_native_calls
            .write()
            .await
            .insert(call_id.to_owned());
        drop(calls);
        self.callbacks_changed.notify_waiters();
        if let Some(callbacks) = callbacks {
            self.prune_settled_scope(&callbacks.scope, callbacks.generation)
                .await;
        }
    }

    async fn release_native_call(&self, call_id: &str) {
        self.retired_native_calls
            .write()
            .await
            .insert(call_id.to_owned());
        let callbacks = self.native_calls.write().await.remove(call_id).map(|call| call.parent);
        self.native_call_items.write().await.remove(call_id);
        if let Some(callbacks) = callbacks {
            self.prune_settled_scope(&callbacks.scope, callbacks.generation)
                .await;
        }
    }

    async fn observe_native_tool_item(&self, call_id: &str, item_id: &forge_provider_api::ItemId) {
        self.native_call_items
            .write()
            .await
            .insert(call_id.to_owned(), item_id.clone());
    }
}

#[async_trait]
pub(crate) trait NativeCallbackRouter: Send + Sync {
    /// Preserve the actor from a child tool event for actorless callbacks.
    async fn bind_child_call(&self, _actor: &str, _call: &str) -> Result<(), ProviderError> {
        Err(rejected_child())
    }
    /// Match a native start to the original parent task.
    async fn start_child(&self, _scope: &forge_provider_api::InvocationScope, _actor: &str,
        _data: &copilot_sdk::session_events::SubagentStartedData, _now_ms: i64)
        -> Result<Option<forge_provider_runtime::agent::ObservedAgent>, ProviderError> { Ok(None) }
    /// Revoke authority before exposing a terminal result.
    async fn end_child(&self, _actor: &str) {}
    /// Validate an independently registered child before execution.
    async fn before_child(&self, _actor: &str) -> Result<(), ProviderError> { Err(rejected_child()) }
    /// Dispatch an actor-scoped tool without trying the root handler.
    async fn call_child(&self, _actor: &str, _call: ToolCall)
        -> Result<forge_provider_api::control::ToolReply, ProviderError> { Err(rejected_child()) }
    /// Ask for a decision under the original child scope.
    async fn authorize_child(&self, _actor: &str, _request: PermissionRequest) -> PermissionResponse { PermissionResponse::Cancelled }
    /// Collect internal callback failures returned to the SDK as cancellation.
    async fn take_callback_failures(&self) -> Vec<ProviderError> {
        Vec::new()
    }
    /// Get the binding-owned native shell helper when this is a live binding router.
    fn shell(&self) -> Option<Arc<crate::tools::shell_session::ShellSession>> {
        None
    }
    /// Revalidate the exact invocation immediately before a shell operation.
    async fn before_shell_native(&self, call_id: &str) -> Result<(), ProviderError> {
        self.before_tool_native(NativeToolIdentity::Call(call_id))
            .await
    }
    /// Run a host tool for a native call and report whether the host refused it.
    async fn call_native(
        &self,
        call_id: &str,
        call: ToolCall,
    ) -> Result<forge_provider_api::control::ToolReply, ProviderError>;
    async fn authorize_native(
        &self,
        call_id: &str,
        request: PermissionRequest,
    ) -> PermissionResponse;
    /// Wait for the host's pre-execution barrier of the invocation that owns this native tool.
    async fn before_tool_native(&self, tool: NativeToolIdentity<'_>) -> Result<(), ProviderError>;
    async fn bind_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError>;
    /// Release only the positively attributed original invocation when native IDs are reused.
    async fn release_owned_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) {
        let _ = scope;
        self.release_native_call(call_id).await;
    }
    async fn release_native_call(&self, call_id: &str);
    /// Record the host tool item the decoder admitted for one native call.
    ///
    /// Copilot permission requests name only the native call, so the router resolves the gated
    /// tool item from this record when the request arrives.
    async fn observe_native_tool_item(&self, call_id: &str, item_id: &forge_provider_api::ItemId) {
        let _ = (call_id, item_id);
    }
}

/// Name the native call or actor whose tool waits on the host's pre-execution barrier.
#[derive(Clone, Copy, Debug)]
pub(crate) enum NativeToolIdentity<'native> {
    /// A permission or helper callback that names its exact native call.
    Call(&'native str),
    /// A pre-tool hook that names no subagent, from the root agent or an older runtime.
    RootHook,
}

pub(crate) struct NoopNativeCallbacks;

#[async_trait]
impl NativeCallbackRouter for NoopNativeCallbacks {
    async fn call_native(
        &self,
        _: &str,
        _: ToolCall,
    ) -> Result<forge_provider_api::control::ToolReply, ProviderError> {
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    }
    async fn authorize_native(&self, _: &str, _: PermissionRequest) -> PermissionResponse {
        PermissionResponse::Cancelled
    }
    async fn before_tool_native(&self, _: NativeToolIdentity<'_>) -> Result<(), ProviderError> {
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    }
    async fn bind_native_call(
        &self,
        _: &str,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn release_native_call(&self, _: &str) {}
}

fn rejected_child() -> ProviderError {
    failure(ProviderOperation::TurnStart, ProviderFailureKind::Authorization)
}

#[cfg(test)]
mod callback_tests {
    use super::*;

    use crate::support::Authority;

    /// Open the root invocation's host barrier for the hook fixture.
    struct RootHookAuthority;

    #[async_trait]
    impl ProviderPermissions for RootHookAuthority {
        async fn authorize(
            &self,
            _: &forge_provider_api::InvocationScope,
            _: PermissionRequest,
        ) -> PermissionResponse {
            PermissionResponse::Allow
        }
        async fn before_tool(
            &self,
            _: &forge_provider_api::InvocationScope,
        ) -> Result<(), ProviderError> {
            Ok(())
        }
    }

    /// Build the pre-tool hook Copilot sends for one tool of the named actor.
    ///
    /// A subagent's hook names the subagent in its actor metadata and reports the subagent's
    /// own session ID, while the hook context keeps the root session.
    fn pre_tool_hook(
        actor: Option<&str>,
    ) -> (
        copilot_sdk::hooks::HookEvent,
        copilot_sdk::hooks::HookActor,
    ) {
        let session = actor.unwrap_or("root-session");
        let input = crate::fixture::hook(
            session,
            "grep_search",
            crate::fixture::query("InvoiceError"),
        );
        let actor = match actor {
            Some(agent) => {
                #[derive(serde::Serialize)]
                #[serde(rename_all = "camelCase")]
                struct Actor<'a> {
                    agent_id: &'a str,
                    agent_type: &'a str,
                }
                serde_json::from_value(crate::test_peer::encode(Actor {
                    agent_id: agent,
                    agent_type: "search-subagent",
                }))
                .unwrap()
            }
            None => copilot_sdk::hooks::HookActor::default(),
        };
        (
            copilot_sdk::hooks::HookEvent::PreToolUse {
                input,
                ctx: copilot_sdk::hooks::HookContext {
                    session_id: copilot_sdk::SessionId::new("root-session"),
                },
            },
            actor,
        )
    }

    /// Child hooks fail before permission lookup while the root retains its barrier.
    #[tokio::test]
    async fn unknown_child_is_denied_but_root_launch_uses_regular_hook() {
        let router = Arc::new(CallbackRouter::default());
        let parent = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("child-hook"),
            "parent",
        );
        install_with(&router, &parent, Arc::new(RootHookAuthority)).await;
        let hooks = crate::tools::permissions::checkpoint_hooks(router);
        let (event, actor) = pre_tool_hook(Some("call_search"));
        assert!(matches!(
            hooks.on_hook_with_actor(event, actor).await,
            copilot_sdk::hooks::HookOutput::PreToolUse(_)
        ));
        let (event, actor) = pre_tool_hook(None);
        let (mut launch, launch_actor) = pre_tool_hook(None);
        if let copilot_sdk::hooks::HookEvent::PreToolUse { input, .. } = &mut launch {
            input.tool_name = "task".into();
        }
        assert!(matches!(
            hooks.on_hook_with_actor(launch, launch_actor).await,
            copilot_sdk::hooks::HookOutput::None
        ));
        assert!(matches!(
            hooks.on_hook_with_actor(event, actor).await,
            copilot_sdk::hooks::HookOutput::None
        ));
    }

    /// Install the given permission authority with the default tools and turn control.
    async fn install_with(
        router: &CallbackRouter,
        scope: &forge_provider_api::InvocationScope,
        permissions: Arc<dyn ProviderPermissions>,
    ) -> u64 {
        let authority = Arc::new(Authority);
        router
            .install(InvocationCallbacks {
                agent_sink: None,
                scope: scope.clone(),
                generation: 0,
                permissions,
                tools: authority.clone(),
                control: authority.clone(),
                allowed_tools: HashSet::from(["fixture_tool".into()]),
                _resource_lease: None,
                session_directory: None,
            })
            .await
            .unwrap();
        router.callbacks(scope).await.unwrap().generation
    }

    /// The SDK can omit the actor on a callback even after its event named a child.
    /// A root tool reply cannot reveal which route served it, so exercise the router directly.
    #[tokio::test]
    async fn native_child_call_without_actor_cannot_fall_back_to_main() {
        let router = CallbackRouter::default();
        let scope = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("warehouse"), "inventory-count",
        );
        install_with(&router, &scope, Arc::new(RootHookAuthority)).await;
        let call = ToolCall {
            id: forge_provider_api::control::ToolCallId::new("rack").unwrap(),
            item_id: None,
            name: "fixture_tool".into(),
            arguments: Default::default(),
        };
        router.bind_call("rack", &scope, Some("counter")).await.unwrap();
        assert!(router.bind_native_call("rack", &scope).await.is_err());
        assert!(router.call_native("rack", call.clone()).await.is_err());
        router.bind_native_call("aisle", &scope).await.unwrap();
        assert_eq!(router.call_native("aisle", call).await.unwrap().text, "tool completed");
    }

    /// Forward custom-tool identities for Harness to verify without treating hooks as host tools.
    #[tokio::test]
    async fn copilot_forwards_custom_tool_approval_to_harness() {
        use forge_provider_api::permissions::PermissionTarget;

        struct Policy;

        #[async_trait]
        impl ProviderPermissions for Policy {
            async fn authorize(
                &self,
                _: &forge_provider_api::InvocationScope,
                request: PermissionRequest,
            ) -> PermissionResponse {
                let target = match request.target_list.as_slice() {
                    [PermissionTarget::HostTool { name }] => format!("host candidate: {name}"),
                    [PermissionTarget::Tool { target }] => format!("ordinary tool: {target}"),
                    targets => panic!("unexpected targets: {targets:?}"),
                };
                PermissionResponse::Deny {
                    reason: Some(target),
                }
            }

            async fn before_tool(
                &self,
                _: &forge_provider_api::InvocationScope,
            ) -> Result<(), ProviderError> {
                Ok(())
            }
        }

        let router = Arc::new(CallbackRouter::default());
        let scope = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("host-approval"),
            "turn",
        );
        install_with(&router, &scope, Arc::new(Policy)).await;
        router.bind_native_call("call", &scope).await.unwrap();
        let handler = crate::tools::permissions::handler(router);

        for (kind, name, expected) in [
            (
                "custom-tool",
                "fixture_tool",
                "host candidate: fixture_tool",
            ),
            (
                "custom-tool",
                "external_tool",
                "host candidate: external_tool",
            ),
            ("hook", "fixture_tool", "ordinary tool: fixture_tool"),
        ] {
            let result = handler
                .handle(
                    copilot_sdk::SessionId::new("native"),
                    copilot_sdk::RequestId::new("permission"),
                    serde_json::from_value({
                        #[derive(serde::Serialize)]
                        #[serde(rename_all = "camelCase")]
                        struct Permission<'a> {
                            kind: &'a str,
                            tool_name: &'a str,
                            tool_call_id: &'a str,
                        }
                        crate::test_peer::encode(Permission {
                            kind,
                            tool_name: name,
                            tool_call_id: "call",
                        })
                    })
                    .unwrap(),
                )
                .await;
            let copilot_sdk::handler::PermissionResult::Decision { decision, .. } = result
            else {
                panic!("native callback omitted its decision");
            };
            assert_eq!(
                crate::fixture::Decision::from_sdk(decision),
                crate::fixture::Decision::Reject {
                    feedback: Some(expected.into())
                }
            );
        }
    }
}

#[cfg(test)]
mod retained_recovery_tests {
    use super::*;
    use crate::support::{self, AcceptedReceipt, context, queued_request};
    use forge_provider_api::provider::Provider;
    use forge_provider_api::{CancelRequest, ProviderEvent};

    /// A native terminal result waits for admitted callbacks before any root completion is published.
    #[tokio::test(start_paused = true)]
    async fn root_completion_waits_for_callback_collection_and_survives_dropped_waiter() {
        async {
            let (provider, opened, _root, peer) =
                support::open(tempfile::tempdir().unwrap(), None, support::session_reply).await;
            let binding = opened.binding.id;
            let mut events = opened.events;
            let state = provider
                .binding(&binding, ProviderOperation::TurnStart)
                .await
                .unwrap();
            let admitted_callback = state.callbacks.begin_callback().unwrap();
            let scope =
                forge_provider_api::InvocationScope::new(state.owner.clone(), "collected-root");
            let receipt = Arc::new(AcceptedReceipt {
                id: "collected-input".try_into().unwrap(),
                attempt: forge_provider_api::DeliveryAttemptId::new("collected-attempt").unwrap(),
                accepted: AtomicU64::new(0),
            });
            let request = queued_request(
                &binding,
                scope.clone(),
                state.request.lock().await.configuration.clone(),
                receipt.clone(),
            );
            provider
                .turn_start(context("collected-submit"), &binding, request)
                .await
                .unwrap();
            while !matches!(
                *state.callbacks.revoked.lock().unwrap(),
                CallbackAdmission::Settled
            ) {
                tokio::task::yield_now().await;
            }
            assert!(!state.settlements.lock().await.contains_key(&scope));
            while let Some(event) = events.try_next().unwrap() {
                assert!(!matches!(
                    &event.event,
                    ProviderEvent::Turn {
                        event: forge_provider_api::TurnEvent::Completed(_),
                        ..
                    }
                ));
            }
            let mut abandoned = Box::pin(state.collect_execution());
            assert!(futures_util::poll!(abandoned.as_mut()).is_pending());
            drop(abandoned);
            let mut collecting = Box::pin(state.collect_execution());
            assert!(futures_util::poll!(collecting.as_mut()).is_pending());
            state.interrupt().await.unwrap();
            tokio::time::advance(std::time::Duration::from_secs(11)).await;
            assert!(
                state
                    .session
                    .read()
                    .await
                    .generation
                    .ensure_healthy()
                    .is_ok()
            );
            assert!(futures_util::poll!(collecting.as_mut()).is_pending());
            drop(admitted_callback);
            assert!(matches!(collecting.await.unwrap(), Some(Ok(()))));
            let mut turn_finished = 0;
            while let Some(event) = events.try_next().unwrap() {
                if let ProviderEvent::Turn {
                    thread_id,
                    turn_id,
                    event: forge_provider_api::TurnEvent::Completed(completed),
                } = &event.event
                {
                    assert_eq!(turn_id, &scope.turn_id().unwrap());
                    assert_eq!(thread_id, &scope.thread_id.clone());
                    assert!(matches!(
                        completed.result().outcome(),
                        forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
                        }
                    ));
                    assert_eq!(
                        completed.result().covered_inputs(),
                        &[forge_provider_api::CoveredInput::new(
                            receipt.id.clone(),
                            receipt.attempt.clone()
                        )]
                    );
                    turn_finished += 1;
                }
            }
            assert_eq!(turn_finished, 1);
            let interruption = provider
                .turn_interrupt(
                    context("collected-late-cancel"),
                    &binding,
                    CancelRequest {
                        scope: scope.clone(),
                        input: forge_provider_api::operations::InterruptInput::Retain,
                    },
                )
                .await
                .unwrap();
            assert_eq!(interruption.turn_id, scope.turn_id().unwrap());
            provider
                .thread_close(context("collected-close"), &binding)
                .await
                .unwrap();
            provider
                .shutdown(context("collected-shutdown"))
                .await
                .unwrap();
            assert!(
                !peer
                    .collected()
                    .await
                    .iter()
                    .any(|request| request.method == "session.abort")
            );
        }
        .await;
    }
}
