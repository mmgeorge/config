use super::error::native_failure;
use super::handle::{CopilotSession, ForkCut};
use super::request::SdkRequest;
use super::runtime::CopilotRuntime;
use super::sessions::{CopilotSessions, PreparedSession, SessionReuse, SessionSelection};
use super::turn::CopilotTurnEvent;
use async_trait::async_trait;
use forge_provider_api::catalog::{InstructionSource, McpQuery, QueryContext};
use forge_provider_api::control::{ProviderTools, ToolCall};
use forge_provider_api::events::{self, ProviderEventSink, ProviderEventStream};
use forge_provider_api::generation::ReasoningSelection;
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, ProviderPermissions};
use forge_provider_api::session::{
    BindingId, InputAcceptance, ModelSelection, PromptRequest, ResourceLease, SessionBinding,
    SessionRequest, SteeringAcceptance, SteeringRequest,
};
use forge_provider_api::turn_control::{HostTurnStatus, TurnControl};
use forge_provider_api::usage::{NativeUsageBreakdown, ProviderUsage};
use forge_provider_api::{
    CancelRequest, CompactionResult, ConfiguredSession, ForkSource, InputRetractOutcome,
    InputRetractRequest, OpenedSession, OperationContext, SessionConfiguration, SessionForkRequest,
    SessionHistory, TurnInterruptResult,
};
use forge_provider_api::{ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use serde_json::{Map, Value, json};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};
use tokio::sync::{Mutex, RwLock};

/// Keep every operation payload and result typed while enforcing one provider-wide identity space.
struct Operations {
    identities: Arc<forge_provider_api::retained_operation::IdentityRegistry>,
    open: forge_provider_api::retained_operation::Store<
        forge_provider_api::SessionRequestIdentity,
        OpenedSession,
    >,
    configure: forge_provider_api::retained_operation::Store<
        (BindingId, SessionConfiguration),
        ConfiguredSession,
    >,
    fork: forge_provider_api::retained_operation::Store<
        SessionForkRequest,
        forge_provider_api::ProviderForkResult,
    >,
    compact: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::CompactionRequest),
        CompactionResult,
    >,
    close: forge_provider_api::retained_operation::Store<BindingId, ()>,
    cancel: forge_provider_api::retained_operation::Store<
        (BindingId, CancelRequest),
        TurnInterruptResult,
    >,
    submit: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::PromptRequestIdentity),
        InputAcceptance,
    >,
    steer: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::SteeringRequestIdentity),
        SteeringAcceptance,
    >,
    retract: forge_provider_api::retained_operation::Store<
        (BindingId, InputRetractRequest),
        InputRetractOutcome,
    >,
    rewind: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::ThreadRewindRequest),
        (),
    >,
    shutdown: forge_provider_api::retained_operation::Store<(), ()>,
    models: forge_provider_api::retained_operation::Store<
        QueryContext,
        Vec<forge_provider_api::ProviderModel>,
    >,
    skills: forge_provider_api::retained_operation::Store<
        QueryContext,
        Vec<forge_provider_api::catalog::SkillDefinition>,
    >,
    mcp: forge_provider_api::retained_operation::Store<
        McpQuery,
        Vec<forge_provider_api::catalog::McpDefinition>,
    >,
    usage: forge_provider_api::retained_operation::Store<BindingId, Option<ProviderUsage>>,
    usage_breakdown: forge_provider_api::retained_operation::Store<
        (
            BindingId,
            Option<forge_provider_api::ProviderSessionId>,
            bool,
        ),
        Option<NativeUsageBreakdown>,
    >,
    todos: forge_provider_api::retained_operation::Store<BindingId, Vec<forge_provider_api::Todo>>,
    terminals: forge_provider_api::retained_operation::Store<
        BindingId,
        forge_provider_api::terminal::TerminalInventory,
    >,
    terminate: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::terminal::TerminalId),
        (),
    >,
}

impl Operations {
    /// Create the provider-wide identity ledger before admitting native work.
    fn new() -> Self {
        let identities = Arc::new(forge_provider_api::retained_operation::IdentityRegistry::new());
        Self {
            open: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            configure: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            fork: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            compact: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            close: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            cancel: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            submit: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            steer: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            retract: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            rewind: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            shutdown: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            models: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            skills: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            mcp: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            usage: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            usage_breakdown: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            todos: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            terminals: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            terminate: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            identities,
        }
    }

    /// Join retained operations after native producers have stopped, excluding the shutdown owner.
    async fn collect(
        &self,
        excluded: &forge_provider_api::OperationId,
    ) -> Result<(), ProviderError> {
        let mut failures = Vec::new();
        if let Err(error) = self.open.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.configure.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.fork.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.compact.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.close.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.cancel.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.submit.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.steer.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.retract.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.rewind.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.models.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.skills.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.mcp.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.usage.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.todos.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminals.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminate.join_all_except(excluded).await {
            failures.push(error);
        }
        if failures.is_empty() {
            return Ok(());
        }
        let primary = failures.remove(0);
        Err(if failures.is_empty() {
            primary
        } else {
            ProviderError::Combined {
                primary: Box::new(primary),
                secondary: failures,
            }
        })
    }
}

/// Keep interruption cleanup scoped to the resource actually mutated by the operation.
#[derive(Clone)]
enum InterruptedResource {
    Observe,
    RetainNative,
    Binding(BindingId),
    Invocation {
        binding: BindingId,
        scope: forge_provider_api::InvocationScope,
    },
    Opening {
        owner: forge_provider_api::ThreadId,
        operation: forge_provider_api::OperationId,
    },
}

type ProfileSlot = Arc<std::sync::Mutex<ProfileContents>>;

struct ProfileContents {
    profile: Option<forge_provider_runtime::profile::ResourceProfile>,
    lease: Option<Arc<dyn ResourceLease>>,
}

struct RetainedResources {
    _profile: RetainedProfile,
}

/// Keep the allocation registered even when native preparation or implicit cleanup fails.
struct RetainedProfile {
    slot: ProfileSlot,
}

impl RetainedProfile {
    /// Get the live private layout without exposing a lock guard to native callers.
    fn path(&self) -> PathBuf {
        self.slot
            .lock_unpoisoned()
            .profile
            .as_ref()
            .expect("native profile remains live until explicit collection")
            .path()
            .to_owned()
    }

    /// Collect the allocation while preserving a failed native profile for another attempt.
    fn close(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        close_profile_slot(&self.slot, operation)
    }
}

impl Drop for RetainedProfile {
    /// Leave failed cleanup in the provider registry instead of invoking an unowned keep fallback.
    fn drop(&mut self) {
        let _ = self.close(ProviderOperation::ThreadClose);
    }
}

/// Collect only slots whose native leases have ended, leaving active ownership intact.
fn close_profile_slot(
    slot: &ProfileSlot,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let mut retained = slot.lock_unpoisoned();
    if let Some(profile) = retained.profile.as_mut() {
        profile
            .close()
            .map_err(|error| error.into_provider_error(operation))?;
    }
    retained.profile.take();
    retained.lease.take();
    Ok(())
}

struct InvocationCallbacks {
    scope: forge_provider_api::InvocationScope,
    generation: u64,
    permissions: Arc<dyn ProviderPermissions>,
    tools: Arc<dyn ProviderTools>,
    control: Arc<dyn TurnControl>,
    allowed_tools: HashSet<String>,
    _resource_lease: Option<Arc<dyn ResourceLease>>,
    session_directory: Option<super::session_directory::SessionDirectory>,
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
struct CallbackRouter {
    shell: std::sync::OnceLock<Arc<super::shell_session::ShellSession>>,
    active: RwLock<HashMap<forge_provider_api::InvocationScope, CallbackRegistration>>,
    native_calls: RwLock<HashMap<String, Arc<InvocationCallbacks>>>,
    retired_native_calls: RwLock<HashSet<String>>,
    /// Host tool item the event decoder admitted for each native call, so a permission request
    /// that names only the native call can identify the tool it gates.
    native_call_items: RwLock<HashMap<String, forge_provider_api::ItemId>>,
    mcp_tools: RwLock<HashMap<String, HashSet<String>>>,
    /// Native session whose MCP servers back `mcp_tools`; a catalog miss reads one server on demand.
    mcp_session: RwLock<Option<Arc<github_copilot_sdk::session::Session>>>,
    next_generation: AtomicU64,
    revoked: std::sync::Mutex<CallbackAdmission>,
    running_callbacks: AtomicU64,
    callbacks_changed: tokio::sync::Notify,
    provider_closed: Option<Arc<std::sync::atomic::AtomicBool>>,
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
    fn new(provider_closed: Arc<std::sync::atomic::AtomicBool>) -> Self {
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

    /// Revoke native effect admission without waiting for network or callback completion.
    fn revoke(&self) {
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
    fn close_admission(&self) {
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
    async fn collect_callbacks(&self) {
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
    async fn register_mcp_tools(
        &self,
        session: &CopilotSession,
        _resources: &forge_provider_api::ResourceSelection,
    ) {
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
        let Ok(Ok(tools)) = super::operation::wait(
            native
                .rpc()
                .mcp()
                .list_tools(github_copilot_sdk::rpc::McpListToolsRequest {
                    server_name: server.to_owned(),
                })
                .trace_request("session.mcp.listTools"),
        )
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

    async fn install(&self, mut callbacks: InvocationCallbacks) -> Result<(), ProviderError> {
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

    async fn callbacks(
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

    async fn retire_all(&self, binding: &BindingId) -> Result<(), ProviderError> {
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
        self.native_call_items.write().await.clear();
        Ok(())
    }

    /// Bind a positively observed native call only to its original admitted invocation.
    async fn bind_native_call(
        &self,
        call_id: &str,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let callbacks = self.callbacks(scope).await?;
        let mut calls = self.native_calls.write().await;
        if calls
            .get(call_id)
            .is_some_and(|known| known.scope != *scope || known.generation != callbacks.generation)
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            ));
        }
        self.retired_native_calls.write().await.remove(call_id);
        calls.entry(call_id.to_owned()).or_insert(callbacks);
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
            .any(|active| active.scope == *scope && active.generation == generation);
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
    async fn finish_foreground_scope(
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
    ) -> Result<Arc<InvocationCallbacks>, ProviderError> {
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
            Err(_) => PermissionResponse::Cancelled,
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
    fn shell(&self) -> Option<Arc<super::shell_session::ShellSession>> {
        self.shell.get().cloned()
    }

    /// Wait for the exact observed outer call before admitting a helper-side permission or tool.
    async fn before_shell_native(&self, call_id: &str) -> Result<(), ProviderError> {
        let mut cancellation = self.shell().map(|shell| shell.cancellation());
        let native = self.native_calls.read().await.get(call_id).cloned();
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
                if callbacks.scope != original.scope || callbacks.generation != original.generation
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
        let callbacks = self.callbacks_for_native_call(call_id).await?;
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
        let Ok(_callback) = self.begin_callback() else {
            return PermissionResponse::Cancelled;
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
            Ok(callbacks) => callbacks,
            Err(_) => return PermissionResponse::Cancelled,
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
            Some(call_id) => vec![self.callbacks_for_native_call(call_id).await?],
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
        let original_scope = calls.get(call_id).map(|callbacks| &callbacks.scope);
        if original_scope != Some(scope) {
            return;
        }
        let callbacks = calls.remove(call_id);
        self.native_call_items.write().await.remove(call_id);
        self.retired_native_calls
            .write()
            .await
            .insert(call_id.to_owned());
        drop(calls);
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
        let callbacks = self.native_calls.write().await.remove(call_id);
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

type CancelledInvocation = Result<Option<forge_provider_api::CoveredInput>, ProviderError>;

struct BindingState {
    binding: SessionBinding,
    name: Arc<forge_provider_runtime::thread_name::ThreadName>,
    open_operation: forge_provider_api::OperationId,
    owner: forge_provider_api::ThreadId,
    runtime: Arc<CopilotRuntime>,
    session: RwLock<Arc<CopilotSession>>,
    request: Mutex<SessionRequest>,
    reported_event_types: super::event_decoder::ReportedEventTypes,
    sink: ProviderEventSink,
    stream: Mutex<Option<ProviderEventStream>>,
    turn: Arc<CopilotTurnEvent>,
    callbacks: Arc<CallbackRouter>,
    admission: Mutex<()>,
    active: Mutex<Option<ActiveExecution>>,
    closing: std::sync::atomic::AtomicBool,
    unsafe_history: std::sync::atomic::AtomicBool,
    settlements: Mutex<
        HashMap<
            forge_provider_api::InvocationScope,
            Result<forge_provider_api::CompletedTurn, ProviderError>,
        >,
    >,
    cancellations: Mutex<HashMap<forge_provider_api::InvocationScope, CancelledInvocation>>,
    retained_resources: Mutex<Option<Arc<RetainedResources>>>,
    retired_resources: Mutex<Vec<Arc<RetainedResources>>>,
    settled: tokio::sync::Notify,
    retractions: Mutex<HashMap<forge_provider_api::OperationId, RetainedRetraction>>,
    retracted_inputs:
        Mutex<HashMap<forge_provider_api::SubmissionId, forge_provider_api::OperationId>>,
    inputs: Mutex<
        HashMap<
            forge_provider_api::SubmissionId,
            (
                forge_provider_api::InvocationScope,
                forge_provider_api::DeliveryAttemptId,
            ),
        >,
    >,
    unconsumed: Mutex<HashSet<forge_provider_api::SubmissionId>>,
    close_failure: Mutex<Option<ProviderError>>,
    compactions:
        Mutex<HashMap<forge_provider_api::OperationId, Result<CompactionResult, ProviderError>>>,
    terminals: Arc<Mutex<super::terminal::TerminalRegistry>>,
    terminals_collected: std::sync::atomic::AtomicBool,
    native_retired: std::sync::atomic::AtomicBool,
    history_deleted: std::sync::atomic::AtomicBool,
}

struct RetainedFork {
    context: OperationContext,
    request: SessionForkRequest,
    result: Result<forge_provider_api::ProviderForkResult, ProviderError>,
}

struct RetainedRetraction {
    context: OperationContext,
    request: InputRetractRequest,
    outcome: InputRetractOutcome,
}

impl RetainedRetraction {
    /// Replay only the entire original authorization, including the retained operation identity.
    fn replay(
        &self,
        context: &OperationContext,
        request: &InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        if self.context != *context || self.request != *request {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        Ok(self.outcome.clone())
    }
}

struct ActiveExecution {
    scope: forge_provider_api::InvocationScope,
    task: tokio::task::JoinHandle<Result<(), ProviderError>>,
}

/// Retain the original native prompt and callback collection behind the shared runner.
struct CopilotTurnDriver {
    native: forge_provider_runtime::retained_task::RetainedTask<forge_provider_api::TurnResult>,
    start: Mutex<Option<tokio::sync::oneshot::Sender<forge_provider_api::NativeTurnStart>>>,
    state: Arc<BindingState>,
    sessions: Arc<CopilotSessions<RetainedResources>>,
    session: Arc<CopilotSession>,
    dispatch: Option<super::operation::Admission>,
    submission: forge_provider_api::SubmissionId,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for CopilotTurnDriver {
    /// Observe the same native worker after giving it sole positive-start authority.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        if let Some(sender) = self.start.lock().await.take() {
            sender
                .send(start)
                .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
        }
        self.native.join().await
    }
    /// Fence sends and interrupt this driver's original native turn.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        self.state.interrupt().await
    }
    /// Collect callbacks and delivery history before the runner may certify completion.
    async fn collect(&self) -> Result<(), ProviderError> {
        let outcome = self.native.join().await;
        let never_dispatched = self
            .dispatch
            .as_ref()
            .is_some_and(|operation| !operation.dispatched());
        let history = if never_dispatched {
            Ok(())
        } else {
            self.sessions
                .mark_submitted(&self.state.owner, &self.session)
                .await
        };
        if never_dispatched
            || matches!(
                outcome,
                Err(ProviderError::NotConsumed | ProviderError::PreparationFailed(_))
            )
        {
            self.state
                .unconsumed
                .lock()
                .await
                .insert(self.submission.clone());
        }
        self.state.callbacks.revoke();
        self.state.callbacks.collect_callbacks().await;
        // A stopped turn's foreground shell launches stop their native tasks and publish the
        // inventory without them before this turn may report completion.
        if let Some(shell) = self.state.callbacks.shell() {
            shell.settle_revoked_launches().await;
        }
        let callbacks = self
            .state
            .callbacks
            .retire_all(&self.state.binding.id)
            .await;
        match (history, callbacks) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }
}

impl BindingState {
    /// Reject native context mutation while its foreground owner is running.
    async fn require_native_idle(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let foreground = self
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| !active.task.is_finished());
        if foreground {
            return Err(failure(operation, ProviderFailureKind::ExecutionActive));
        }
        Ok(())
    }

    /// Fence a committed configuration whose confirmation or original operation authority was lost.
    fn invalidate_configuration(&self, fallback: ProviderFailureKind) -> ProviderError {
        self.closing.store(true, Ordering::Release);
        self.callbacks.close_admission();
        let kind = super::operation::current()
            .and_then(|operation| {
                operation
                    .context
                    .check_admission(ProviderOperation::ThreadConfigure)
                    .err()
            })
            .map(|cause| super::error::trace_failure_kind(&cause))
            .unwrap_or(fallback);
        ProviderError::from(
            ProviderFailure::new(ProviderOperation::ThreadConfigure, kind).at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Invalidated,
            ),
        )
    }

    /// Recheck after each final await without reporting committed native writes as unchanged.
    fn confirm_configuration_health(&self, provider_closed: bool) -> Result<(), ProviderError> {
        if provider_closed
            || self.closing.load(Ordering::Acquire)
            || super::operation::current().is_some_and(|operation| {
                operation
                    .context
                    .check_admission(ProviderOperation::ThreadConfigure)
                    .is_err()
            })
        {
            return Err(self.invalidate_configuration(ProviderFailureKind::BindingClosed));
        }
        Ok(())
    }

    /// Retry only this binding's replaced layouts, retaining each failed profile under its owner.
    async fn collect_retired_profiles(
        &self,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        let mut retired = self.retired_resources.lock().await;
        let mut failures = Vec::new();
        retired.retain(|resources| match resources._profile.close(operation) {
            Ok(()) => false,
            Err(error) => {
                failures.push(error);
                true
            }
        });
        if failures.is_empty() {
            return Ok(());
        }
        let primary = failures.remove(0);
        Err(if failures.is_empty() {
            primary
        } else {
            ProviderError::Combined {
                primary: Box::new(primary),
                secondary: failures,
            }
        })
    }

    /// Fence native handoff and stop this already selected execution without consuming settlement.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        self.interrupt_with_policy(forge_provider_api::operations::InterruptInput::Retain)
            .await
    }

    /// Use atomic withdrawal before the native-start wait when the caller can restore the draft.
    async fn interrupt_with_policy(
        &self,
        input: forge_provider_api::operations::InterruptInput,
    ) -> Result<(), ProviderError> {
        /// Bound how long a stop waits for Copilot to start a turn it accepted.
        ///
        /// Copilot usually starts an accepted message within a few hundred milliseconds; a start
        /// held back longer, as by a slow MCP load, is aborted while still queued.
        const NATIVE_START_GRACE: std::time::Duration = std::time::Duration::from_secs(2);
        if let Some(shell) = self.callbacks.shell() {
            shell.cancel_waits();
        }
        self.turn.request_stop().map_err(|_| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Runtime,
            )
        })?;
        if !self.turn.is_active() {
            return Ok(());
        }
        let session = self.session.read().await.clone();
        // Stop and writer admission share one state lock; every admitted frame
        // precedes abort, while handoffs attempted after stop are rejected.
        let interrupt = async {
            if input == forge_provider_api::operations::InterruptInput::WithdrawUnanswered
                && let Some((message, prompt, attempt)) =
                    self.turn.withdrawal_candidate().map_err(|_| {
                        failure(
                            ProviderOperation::TurnInterrupt,
                            ProviderFailureKind::Runtime,
                        )
                    })?
            {
                match session.withdraw_unanswered(message, prompt).await? {
                    super::handle::Withdrawal::Removed => {
                        self.turn.confirm_withdrawal(attempt);
                        self.turn.wait_inactive().await;
                        return Ok(());
                    }
                    super::handle::Withdrawal::Interrupted => {
                        self.turn.wait_inactive().await;
                        return Ok(());
                    }
                    super::handle::Withdrawal::Refused => {}
                }
            }
            // An abort before Copilot starts the accepted input's turn does not prevent that turn,
            // so the abort waits for the start. A turn that has not started within the grace is
            // aborted anyway, as Copilot then discards input it still queues.
            let _ = tokio::time::timeout(NATIVE_START_GRACE, self.turn.wait_native_start()).await;
            let abort = super::operation::wait(session.abort())
                .await
                .unwrap_or_else(Err);
            let pending = super::operation::wait(self.turn.finish_pending_sends())
                .await
                .unwrap_or_else(Err);
            match (pending, abort) {
                (Ok(()), result) | (result, Ok(())) => result?,
                (Err(primary), Err(secondary)) => {
                    return Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: vec![secondary],
                    });
                }
            }
            self.turn.wait_inactive().await;
            Ok(())
        };
        // Bound native settlement, not host callbacks: an abort receipt alone proves no terminal state.
        let result = match tokio::time::timeout(std::time::Duration::from_secs(10), interrupt).await
        {
            Ok(result) => result,
            Err(_) => Err(ProviderFailure::new(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Timeout,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Invalidated,
            )
            .into()),
        };
        if result.is_err() && self.turn.is_active() {
            tracing::error!(target: "forge::provider", event_name = "provider.interrupt.unsettled",
                provider = "copilot", error = ?result.as_ref().err(),
                "Native execution did not settle after interruption");
            session
                .generation
                .fail(forge_provider_api::ObservationFailure::LifecycleUnavailable);
        }
        result
    }

    /// Join native execution while retaining ownership if the waiter is cancelled or times out.
    async fn collect_execution(&self) -> Result<Option<Result<(), ProviderError>>, ProviderError> {
        let mut active = self.active.lock().await;
        let Some(task) = active.as_mut() else {
            return Ok(None);
        };
        let result = (&mut task.task).await;
        active.take();
        result.map(Some).map_err(|_| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Runtime,
            )
        })
    }
}

#[async_trait]
pub(super) trait NativeCallbackRouter: Send + Sync {
    /// Get the binding-owned native shell helper when this is a live binding router.
    fn shell(&self) -> Option<Arc<super::shell_session::ShellSession>> {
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
pub(super) enum NativeToolIdentity<'native> {
    /// A permission or helper callback that names its exact native call.
    Call(&'native str),
    /// A pre-tool hook that names no subagent, from the root agent or an older runtime.
    RootHook,
}

pub(super) struct NoopNativeCallbacks;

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

/// Own Copilot SDK sessions, callback routers, and normalized event streams.
#[derive(Clone)]
pub struct CopilotProvider {
    /// Read-only discovery and dedicated temporary generation share this runtime.
    runtime: Arc<CopilotRuntime>,
    generation_only: bool,
    binding_runtimes: Arc<Mutex<HashMap<forge_provider_api::ThreadId, Arc<CopilotRuntime>>>>,
    sessions: Arc<CopilotSessions<RetainedResources>>,
    runtime_root: PathBuf,
    profiles: Arc<std::sync::Mutex<Vec<ProfileSlot>>>,
    bindings: Arc<Mutex<HashMap<BindingId, Arc<BindingState>>>>,
    owners: Arc<Mutex<HashMap<forge_provider_api::ThreadId, BindingId>>>,
    initialization_lock: Arc<Mutex<()>>,
    shutdown_lock: Arc<Mutex<()>>,
    operations: Arc<Operations>,
    pending_inputs: Arc<forge_provider_runtime::pending_input::PendingInputs>,
    closed_bindings: Arc<std::sync::Mutex<HashSet<BindingId>>>,
    closed: Arc<std::sync::atomic::AtomicBool>,
    forks: Arc<Mutex<HashMap<forge_provider_api::OperationId, RetainedFork>>>,
}

impl CopilotProvider {
    /// Create the native owner with its private runtime resource root.
    pub fn new(command: Vec<String>, runtime_root: PathBuf) -> Result<Self, ProviderError> {
        let trace: Arc<dyn forge_provider_api::trace::ProviderTrace> = Arc::new(NullTrace);
        Ok(Self {
            runtime: Arc::new(CopilotRuntime::new(command)),
            generation_only: false,
            binding_runtimes: Default::default(),
            sessions: Arc::new(CopilotSessions::new(trace)),
            runtime_root,
            profiles: Arc::new(std::sync::Mutex::new(Vec::new())),
            bindings: Arc::new(Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            initialization_lock: Arc::new(Mutex::new(())),
            shutdown_lock: Arc::new(Mutex::new(())),
            operations: Arc::new(Operations::new()),
            pending_inputs: Arc::new(forge_provider_runtime::pending_input::PendingInputs::new()),
            closed_bindings: Arc::new(std::sync::Mutex::new(HashSet::new())),
            closed: Arc::new(std::sync::atomic::AtomicBool::new(false)),
            forks: Arc::new(Mutex::new(HashMap::new())),
        })
    }

    /// Attach an externally launched Copilot SDK transport before opening its first session.
    ///
    /// Supply the owning thread for an interactive client, or `None` for discovery and
    /// persisted history. The caller owns the process and passes its private spill directory
    /// when it configured one. The first operation validates the runtime version.
    pub async fn attach_streams<R, W>(
        &self,
        thread: Option<&forge_provider_api::ThreadId>,
        reader: R,
        writer: W,
        workspace: PathBuf,
        spill_directory: Option<super::SpillDirectory>,
    ) -> Result<(), ProviderError>
    where
        R: tokio::io::AsyncRead + Unpin + Send + 'static,
        W: tokio::io::AsyncWrite + Unpin + Send + 'static,
    {
        let _shutdown = self.shutdown_lock.lock().await;
        let _admission = self.initialization_lock.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        let runtime = match thread {
            Some(thread) => self.binding_runtime(thread).await,
            None => self.runtime.clone(),
        };
        runtime
            .attach_streams(reader, writer, workspace, spill_directory)
            .await
    }

    pub(crate) fn generation_only(mut self, enabled: bool) -> Self {
        self.generation_only = enabled;
        self
    }

    async fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<BindingState>, ProviderError> {
        let state = self.bindings.lock().await.get(id).cloned();
        if self
            .closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .contains(id)
        {
            return Err(ProviderError::from(
                ProviderFailure::new(operation, ProviderFailureKind::BindingClosed).at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Closed,
                ),
            ));
        }
        state.ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))
    }

    /// Reserve one process owner before a binding opens, including provisional resources.
    ///
    /// A runtime that a stopped or failed open closed refuses every later open. Its entry
    /// leaves the cache only after the whole collection of that open succeeds, so a collection
    /// that failed part way once left the closed runtime here and the next open of the
    /// conversation was rejected at once. A closed entry is therefore replaced, and its
    /// shutdown finishes in the background.
    async fn binding_runtime(&self, owner: &forge_provider_api::ThreadId) -> Arc<CopilotRuntime> {
        let mut runtimes = self.binding_runtimes.lock().await;
        if let Some(closed) = runtimes
            .get(owner)
            .filter(|runtime| runtime.admission_closed())
            .cloned()
        {
            runtimes.remove(owner);
            tokio::spawn(async move {
                if let Err(error) = closed.shutdown().await {
                    tracing::warn!(%error, "closed Copilot runtime did not shut down cleanly");
                }
            });
        }
        runtimes
            .entry(owner.clone())
            .or_insert_with(|| {
                if self.generation_only {
                    self.runtime.clone()
                } else {
                    Arc::new(self.runtime.cleanup_runtime())
                }
            })
            .clone()
    }

    /// Collect a failed process and its local work before permitting a replacement binding.
    async fn collect_failed_runtime(
        &self,
        runtime: &Arc<CopilotRuntime>,
    ) -> Result<(), ProviderError> {
        let _recovery = runtime.recovery.lock().await;
        let Some(failed) = runtime.failed_generation().await else {
            return Ok(());
        };
        self.sessions.fail_generation(&failed).await?;
        let retained = self
            .bindings
            .lock()
            .await
            .values()
            .filter(|state| Arc::ptr_eq(&state.runtime, runtime))
            .cloned()
            .collect::<Vec<_>>();
        let mut bindings = Vec::new();
        for state in retained {
            if state.session.read().await.belongs_to(&failed) {
                drop(self.pending_inputs.fence_binding(&state.binding.id));
                state
                    .sink
                    .fail(events::EventDeliveryError::Observation(failed.failure()));
                state.callbacks.retire_all(&state.binding.id).await?;
                bindings.push(state);
            }
        }
        let client = runtime.collect_failed_client(&failed).await?;
        let sessions = self.sessions.collect_failed_generation(&client).await?;
        for state in &bindings {
            // The failed native RPC generation is joined before waiting for preparation handoff.
            super::operation::wait(self.pending_inputs.cancel_binding(&state.binding.id))
                .await
                .map_err(|_| {
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    )
                })?;
            // The observer already published terminal failure; only collection itself can block recovery.
            let _terminal = state.collect_execution().await?;
            if let Some(shell) = state.callbacks.shell() {
                shell.start_close().await.await?;
            }
            if let Some(resources) = state.retained_resources.lock().await.as_ref() {
                resources._profile.close(ProviderOperation::ThreadClose)?;
            }
            state
                .collect_retired_profiles(ProviderOperation::ThreadClose)
                .await?;
        }
        runtime.finish_recovery(sessions).await?;
        for state in bindings {
            self.closed_bindings
                .lock()
                .expect("closed binding registry is not poisoned")
                .insert(state.binding.id.clone());
            self.bindings.lock().await.remove(&state.binding.id);
            self.binding_runtimes.lock().await.remove(&state.owner);
            self.owners.lock().await.remove(&state.owner);
        }
        Ok(())
    }
}

struct NullTrace;
impl forge_provider_api::trace::ProviderTrace for NullTrace {
    fn record(&self, _: forge_provider_api::trace::ProviderTraceRecord) {}
}

#[async_trait]
impl forge_provider_api::provider::Provider for CopilotProvider {
    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let Some(state) = self
            .bindings
            .try_lock()
            .ok()
            .and_then(|map| map.get(binding).cloned())
        else {
            return;
        };
        let target = Arc::downgrade(&state);
        state.name.request(name, move |name| async move {
            let Some(state) = target.upgrade() else {
                return;
            };
            let session = state.session.read().await.clone();
            if !state.closing.load(Ordering::Acquire) {
                let _ = session
                    .inner
                    .rpc()
                    .name()
                    .set(github_copilot_sdk::rpc::NameSetRequest { name })
                    .trace_request("session.name.set")
                    .await;
            }
        });
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let admission =
            super::operation::Admission::new(context.clone(), ProviderOperation::ThreadOpen);
        let resource = InterruptedResource::Opening {
            owner: request.thread_id.clone(),
            operation: context.id().clone(),
        };
        let provider = self.clone();
        let cleanup = self.clone();
        let boundary = admission.clone();
        let payload = request.identity();
        let (finished, mut completed) = tokio::sync::watch::channel(false);
        let work = async move {
            let result = admission
                .scope(async move {
                    let owner = request.thread_id.clone();
                    match provider.open_binding(request).await {
                        Ok(opened) => Ok(opened),
                        Err(error) => match provider.retire_unbound_runtime(&owner).await {
                            Ok(()) => Err(match error {
                                ProviderError::Failure { failure, message } => {
                                    ProviderError::from_failure(
                                        failure.at_phase(
                                            forge_provider_api::ProviderPhase::Collection,
                                            forge_provider_api::FailureDisposition::Closed,
                                        ),
                                        message,
                                    )
                                }
                                error => error,
                            }),
                            Err(cleanup) => Err(ProviderError::Combined {
                                primary: Box::new(error),
                                secondary: vec![cleanup],
                            }),
                        },
                    }
                })
                .await;
            finished.send_replace(true);
            result
        };
        self.operations
            .open
            .take(
                context,
                ProviderOperation::ThreadOpen,
                payload,
                work,
                move |reason| {
                    let dispatched = boundary.dispatched();
                    let observation = reason.failure(
                        ProviderOperation::ThreadOpen,
                        if dispatched {
                            forge_provider_api::ProviderPhase::Observation
                        } else {
                            forge_provider_api::ProviderPhase::Admission
                        },
                        if dispatched {
                            forge_provider_api::FailureDisposition::Uncertain
                        } else {
                            forge_provider_api::FailureDisposition::Unchanged
                        },
                    );
                    forge_provider_api::retained_operation::Interruption::new(
                        observation,
                        async move {
                            if !dispatched {
                                return Ok(());
                            }
                            loop {
                                let done = *completed.borrow_and_update();
                                if done {
                                    break;
                                }
                                if completed.changed().await.is_err() {
                                    break;
                                }
                            }
                            cleanup.cleanup_interrupted(resource).await
                        },
                    )
                },
            )
            .await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), configuration.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.configure,
            context,
            ProviderOperation::ThreadConfigure,
            payload,
            resource,
            async move { provider.configure_binding(&binding, configuration).await },
        )
        .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = request.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.fork,
            context,
            ProviderOperation::ThreadFork,
            payload,
            resource,
            async move { provider.fork_history(request).await },
        )
        .await
    }

    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let proof = async {
            let source = self.binding(binding, OPERATION).await?;
            let _admission = source.admission.lock().await;
            if self.closed.load(Ordering::Acquire) || source.closing.load(Ordering::Acquire) {
                return Err(failure(OPERATION, ProviderFailureKind::BindingClosed));
            }
            if source.unsafe_history.load(Ordering::Acquire) {
                return Err(failure(OPERATION, ProviderFailureKind::BindingInvalidated));
            }
            source.require_native_idle(OPERATION).await?;
            let session = source.session.read().await.clone();
            if session.id() != history.as_str() {
                return Ok(false);
            }
            session.ensure_healthy()?;
            Ok(session.fork_cut(checkpoint, OPERATION).await?.is_some())
        };
        tokio::select! {
            result = proof => result,
            reason = context.interrupted() => Err(reason.failure(
                OPERATION,
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Unchanged,
            )),
        }
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.compact,
            context,
            ProviderOperation::ThreadCompact,
            payload,
            resource,
            async move { provider.compact_history(&binding, request).await },
        )
        .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = binding.clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.close,
            context,
            ProviderOperation::ThreadClose,
            payload,
            resource,
            async move {
                {
                    super::operation::dispatch()?;
                    provider.close_binding(&binding).await
                }
            },
        )
        .await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.terminate_binding(binding).await
    }

    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let runtime = self.binding_runtimes.lock().await.get(thread).cloned();
        if let Some(runtime) = &runtime
            && !self.generation_only
        {
            runtime.terminate_opening().await?;
        }
        self.operations.open.join_operation(opening).await?;
        self.cleanup_interrupted(InterruptedResource::Opening {
            owner: thread.clone(),
            operation: opening.clone(),
        })
        .await?;
        self.retire_unbound_runtime(thread).await?;
        Ok(true)
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.cancel,
            context,
            ProviderOperation::TurnInterrupt,
            payload,
            resource,
            async move { provider.interrupt_invocation(&binding, request).await },
        )
        .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let resource = InterruptedResource::Invocation {
            binding: binding.clone(),
            scope: request.scope.clone(),
        };
        // Own the queued candidate before the retained Store can spawn or discard its work future.
        let pending = self
            .pending_inputs
            .register(binding, &request.scope, context.id());
        let payload = (binding.clone(), request.identity());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.submit,
            context,
            ProviderOperation::TurnStart,
            payload,
            resource,
            async move { provider.submit(&binding, request, &pending).await },
        )
        .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let resource = InterruptedResource::Invocation {
            binding: binding.clone(),
            scope: request.scope.clone(),
        };
        let payload = (binding.clone(), request.identity());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.steer,
            context,
            ProviderOperation::TurnSteer,
            payload,
            resource,
            async move { provider.steer_input(&binding, request).await },
        )
        .await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.retract,
            context,
            ProviderOperation::InputRetract,
            payload,
            resource,
            async move { provider.retract_input(&binding, request).await },
        )
        .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.rewind,
            context,
            ProviderOperation::ThreadRewind,
            payload,
            resource,
            async move { provider.rewind_conversation(&binding, request).await },
        )
        .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = ();
        let provider = self.clone();
        self.observe(
            &self.operations.shutdown,
            context,
            ProviderOperation::Shutdown,
            payload,
            resource,
            async move {
                {
                    super::operation::dispatch()?;
                    provider.shutdown_native().await
                }
            },
        )
        .await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        let records = &self.operations;
        operations
            .release(
                &records.open,
                &records.models,
                &records.submit,
                &records.close,
            )
            .await?;
        if let Some(binding) = operations.binding {
            self.closed_bindings
                .lock()
                .expect("closed binding registry is not poisoned")
                .remove(&binding);
        }
        Ok(())
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.models,
            context,
            ProviderOperation::ModelList,
            payload,
            resource,
            async move { provider.models(query).await },
        )
        .await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.skills,
            context,
            ProviderOperation::SkillList,
            payload,
            resource,
            async move { provider.skills(query).await },
        )
        .await
    }

    async fn instruction_list(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        self.instruction_catalog(context, binding).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.mcp,
            context,
            ProviderOperation::McpList,
            payload,
            resource,
            async move { provider.mcp(query).await },
        )
        .await
    }

    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let state = self.binding(binding, OPERATION).await?;
        let session = state.session.read().await.clone();
        session.inspect_context(&context).await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.usage,
            context,
            ProviderOperation::UsageRead,
            binding.clone(),
            InterruptedResource::Observe,
            async move { provider.read_copilot_usage(&binding).await },
        )
        .await
    }

    async fn usage_breakdown(
        &self,
        context: OperationContext,
        binding: &BindingId,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<NativeUsageBreakdown>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let target = target.cloned();
        self.observe(
            &self.operations.usage_breakdown,
            context,
            ProviderOperation::UsageRead,
            (binding.clone(), target.clone(), include_token_credits),
            InterruptedResource::Observe,
            async move {
                let operation = ProviderOperation::UsageRead;
                let state = provider.binding(&binding, operation).await?;
                let session = state.session.read().await.clone();
                let client = session.client();
                client.ensure_healthy()?;
                let id = target
                    .as_ref()
                    .map_or_else(|| session.inner.id().as_ref(), |id| id.as_str());
                let reply = super::operation::wait(super::request::call(
                    &client.inner,
                    "session.usage.getMetrics",
                    Some(json!({ "sessionId": id })),
                ))
                .await?;
                let metrics = serde_json::from_value(reply.map_err(|error| {
                    super::error::sdk_failure(operation, ProviderFailureKind::Runtime, &error)
                })?)
                .map_err(|_| native_failure(operation, ProviderFailureKind::Runtime))?;
                let mut breakdown = super::usage::breakdown(metrics);
                if include_token_credits {
                    match super::usage::token_credits(&client.inner, id).await {
                        Ok(split) => breakdown.token_credits = split,
                        Err(error) => {
                            tracing::debug!(%error, "Copilot itemized billing unavailable")
                        }
                    }
                }
                Ok(Some(breakdown))
            },
        )
        .await
    }

    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        let cancellation = context.cancellation().clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.todos,
            context,
            operation,
            binding.clone(),
            InterruptedResource::Observe,
            async move {
                super::operation::check()?;
                let state = provider.binding(&binding, operation).await?;
                let session = provider
                    .sessions
                    .active(&state.owner)
                    .await
                    .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))?;
                super::operation::check()?;
                tokio::select! {
                    biased;
                    _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
                    result = session.get_todos() => result,
                }
            },
        )
        .await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = binding.clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.terminals,
            context,
            ProviderOperation::TerminalList,
            payload,
            resource,
            async move { provider.terminals(&binding).await },
        )
        .await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = (binding.clone(), terminal.clone());
        let provider = self.clone();
        let binding = binding.clone();
        let terminal = terminal.clone();
        self.observe(
            &self.operations.terminate,
            context,
            ProviderOperation::TerminalTerminate,
            payload,
            resource,
            async move { provider.terminate(&binding, &terminal).await },
        )
        .await
    }
}

impl CopilotProvider {
    /// Retain typed native work independently of observation deadlines and dropped awaiters.
    async fn observe<P, O, F>(
        &self,
        store: &forge_provider_api::retained_operation::Store<P, O>,
        context: OperationContext,
        operation: ProviderOperation,
        payload: P,
        resource: InterruptedResource,
        work: F,
    ) -> Result<O, ProviderError>
    where
        P: Eq + Send + Sync + 'static,
        O: Clone + Send + 'static,
        F: std::future::Future<Output = Result<O, ProviderError>> + Send + 'static,
    {
        let admission = super::operation::Admission::new(context.clone(), operation);
        let boundary = admission.clone();
        let provider = self.clone();
        let (finished, mut completed) = tokio::sync::watch::channel(false);
        let work_boundary = admission.clone();
        let work = async move {
            let result = admission.scope(work).await;
            let result = if work_boundary.dispatched()
                && matches!(
                    operation,
                    ProviderOperation::TurnStart | ProviderOperation::TurnSteer
                ) {
                result.map_err(|cause| super::error::after_input_dispatch(cause, operation))
            } else {
                result
            };
            finished.send_replace(true);
            result
        };
        store
            .observe(context, operation, payload, work, move |reason| {
                let dispatched = boundary.dispatched();
                if dispatched {
                    boundary.revoke();
                }
                let read_only = matches!(resource, InterruptedResource::Observe);
                let phase = if dispatched {
                    match operation {
                        ProviderOperation::ThreadClose | ProviderOperation::Shutdown => {
                            forge_provider_api::ProviderPhase::Close
                        }
                        ProviderOperation::TurnInterrupt => {
                            forge_provider_api::ProviderPhase::Collection
                        }
                        ProviderOperation::ThreadOpen
                        | ProviderOperation::ThreadConfigure
                        | ProviderOperation::ThreadFork
                        | ProviderOperation::ThreadCompact
                        | ProviderOperation::TurnStart
                        | ProviderOperation::TurnSteer
                        | ProviderOperation::InputRetract
                        | ProviderOperation::ThreadRewind
                        | ProviderOperation::Inspect
                        | ProviderOperation::ModelList
                        | ProviderOperation::SkillList
                        | ProviderOperation::McpList
                        | ProviderOperation::UsageRead
                        | ProviderOperation::GetTodos
                        | ProviderOperation::TerminalList
                        | ProviderOperation::TerminalTerminate => {
                            forge_provider_api::ProviderPhase::Observation
                        }
                    }
                } else if read_only {
                    forge_provider_api::ProviderPhase::Observation
                } else {
                    forge_provider_api::ProviderPhase::Admission
                };
                let disposition =
                    if dispatched && matches!(resource, InterruptedResource::Binding(_)) {
                        forge_provider_api::FailureDisposition::Invalidated
                    } else if dispatched {
                        forge_provider_api::FailureDisposition::Uncertain
                    } else {
                        forge_provider_api::FailureDisposition::Unchanged
                    };
                let observation = reason.failure(operation, phase, disposition);
                forge_provider_api::retained_operation::Interruption::new(observation, async move {
                    if !dispatched {
                        return Ok(());
                    }
                    if matches!(resource, InterruptedResource::Binding(_)) {
                        loop {
                            let done = *completed.borrow_and_update();
                            if done {
                                break;
                            }
                            if completed.changed().await.is_err() {
                                break;
                            }
                        }
                    }
                    provider.cleanup_interrupted(resource).await
                })
            })
            .await
    }

    /// Revoke only the resource whose native mutation crossed its dispatch boundary.
    async fn cleanup_interrupted(
        &self,
        resource: InterruptedResource,
    ) -> Result<(), ProviderError> {
        match resource {
            InterruptedResource::Observe | InterruptedResource::RetainNative => Ok(()),
            InterruptedResource::Binding(binding) => self.close_binding(&binding).await,
            InterruptedResource::Invocation { binding, scope } => {
                let state = self.bindings.lock().await.get(&binding).cloned();
                let targeted = if let Some(state) = state {
                    state
                        .active
                        .lock()
                        .await
                        .as_ref()
                        .is_some_and(|active| active.scope == scope)
                } else {
                    false
                };
                if targeted {
                    self.interrupt_invocation(
                        &binding,
                        CancelRequest {
                            scope,
                            input: forge_provider_api::operations::InterruptInput::Retain,
                        },
                    )
                    .await
                    .map(|_| ())
                } else {
                    Ok(())
                }
            }
            InterruptedResource::Opening { owner, operation } => {
                let _initialization = if self.generation_only {
                    None
                } else {
                    Some(self.initialization_lock.lock().await)
                };
                let binding = self.owners.lock().await.get(&owner).cloned();
                if let Some(binding) = binding {
                    let state = self.bindings.lock().await.get(&binding).cloned();
                    if state.is_some_and(|state| state.open_operation == operation) {
                        return self.close_binding(&binding).await;
                    }
                }
                Ok(())
            }
        }
    }

    async fn shutdown_native(&self) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        let operation_id = super::operation::id()?;
        self.operations.identities.close_admission();
        self.closed.store(true, Ordering::Release);
        self.runtime.close_admission();
        let runtimes: Vec<_> = self
            .binding_runtimes
            .lock()
            .await
            .values()
            .filter(|runtime| !Arc::ptr_eq(runtime, &self.runtime))
            .cloned()
            .collect();
        for runtime in &runtimes {
            runtime.close_admission();
        }
        let bindings = self
            .bindings
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for state in &bindings {
            state.closing.store(true, Ordering::Release);
            state.callbacks.close_admission();
            // Fence all siblings synchronously; their phase waits belong to retained close below.
            drop(self.pending_inputs.fence_binding(&state.binding.id));
        }
        let mut failures = Vec::new();
        for state in bindings {
            if let Err(error) = self.close_binding(&state.binding.id).await {
                failures.push(error);
            }
        }
        let runtime_result = self.runtime.shutdown().await;
        let mut binding_collection_failed = false;
        for runtime in runtimes {
            if let Err(error) = runtime.shutdown().await {
                binding_collection_failed = true;
                failures.push(error);
            }
        }
        if let Err(error) = self.operations.collect(&operation_id).await {
            failures.push(error);
        }
        let collection = if runtime_result.is_ok() && !binding_collection_failed {
            super::sessions::ClientShutdown::Collected
        } else {
            super::sessions::ClientShutdown::Uncertain
        };
        if let Err(error) = runtime_result {
            failures.push(error);
        }
        if let Err(error) = self.sessions.clear(collection).await {
            failures.push(error);
        }
        if let Err(error) = collect_profiles(&self.profiles, ProviderOperation::Shutdown) {
            failures.push(error);
        }
        match failures.len() {
            0 => Ok(()),
            1 => Err(failures.remove(0)),
            _ => {
                let primary = failures.remove(0);
                Err(ProviderError::Combined {
                    primary: Box::new(primary),
                    secondary: failures,
                })
            }
        }
    }

    async fn read_copilot_usage(
        &self,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let state = self.binding(binding, ProviderOperation::UsageRead).await?;
        let session = state.session.read().await.clone();
        session.client().ensure_healthy()?;
        super::operation::check()?;
        super::usage::read(&session.inner).await
    }

    async fn models(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        super::operation::check()?;
        match context {
            QueryContext::Workspace(context) => {
                self.runtime
                    .client(&context.workspace)
                    .await?
                    .models()
                    .await
            }
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::ModelList).await?;
                let client = state.session.read().await.client();
                client.ensure_healthy()?;
                client.models().await
            }
        }
    }

    /// Inspect discovered paths on the exact Copilot session.
    async fn instruction_catalog(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        let operation = ProviderOperation::Inspect;
        context.check_admission(operation)?;
        let state = self.binding(binding, operation).await?;
        let workspace = PathBuf::from(&state.request.lock().await.workspace);
        let session = state.session.read().await.clone();
        let rpc = session.inner.rpc();
        let instructions = rpc.instructions();
        let sources = tokio::time::timeout(
            std::time::Duration::from_secs(30),
            instructions
                .get_sources()
                .trace_request("session.instructions.getSources"),
        )
        .await
        .map_err(|_| native_failure(operation, ProviderFailureKind::Timeout))?
        .map_err(|error| {
            super::error::sdk_failure(operation, ProviderFailureKind::Transport, &error)
        })?
        .sources;
        Ok(super::workspace_config::catalog(&workspace, sources))
    }

    async fn skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        super::operation::check()?;
        match context {
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::SkillList).await?;
                let session = state.session.read().await.clone();
                session.skills().await
            }
            QueryContext::Workspace(_) => {
                Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into())
            }
        }
    }

    async fn mcp(
        &self,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        super::operation::check()?;
        let state = match query.context() {
            QueryContext::Binding(binding) => {
                Some(self.binding(binding, ProviderOperation::McpList).await?)
            }
            QueryContext::Workspace(_) => None,
        };
        let Some(state) = state else {
            let workspace = self
                .query_workspace(query.context().clone(), ProviderOperation::McpList)
                .await?;
            return self
                .runtime
                .client(&workspace)
                .await?
                .discover_mcp(&workspace)
                .await;
        };
        let mut definitions = Vec::new();
        let resources = state.request.lock().await.configuration.resources.clone();
        for launch in resources.mcp {
            let transport = match launch.transport {
                forge_provider_api::McpTransport::Stdio { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Stdio
                }
                forge_provider_api::McpTransport::Http { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Http
                }
                forge_provider_api::McpTransport::Sse { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Sse
                }
            };
            if matches!(&query, McpQuery::Details { name, .. } if name != &launch.name) {
                continue;
            }
            definitions.push(forge_provider_api::catalog::McpDefinition {
                resource_id: None,
                scope: None,
                source_path: None,
                name: launch.name,
                transport,
                enabled: true,
                status: forge_provider_api::catalog::McpStatus::Loading,
                status_detail: None,
                token_count: None,
                token_estimated: false,
                tools: Vec::new(),
                tool_error: None,
            });
        }
        if matches!(query, McpQuery::Configured(_)) {
            return Ok(definitions);
        }
        let session = state.session.read().await.clone();
        session.generation.ensure_healthy()?;
        {
            let statuses = session.events.mcp.lock().expect("MCP status lock poisoned");
            for row in &mut definitions {
                (row.status, row.status_detail) = statuses.get(&row.name);
            }
        }
        if matches!(query, McpQuery::Details { .. })
            && let Some(row) = definitions.first_mut()
            && row.status == forge_provider_api::catalog::McpStatus::Connected
        {
            session.mcp_details(row).await;
        }
        Ok(definitions)
    }

    async fn terminals(
        &self,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        super::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::TerminalList)
            .await?;
        let snapshot = self
            .sessions
            .terminals(&state.owner)
            .await
            .map_err(|error| {
                super::error::contextual_failure(
                    ProviderOperation::TerminalList,
                    ProviderFailureKind::Runtime,
                    &error,
                )
            })?;
        if let Some(shell) = state.callbacks.shell() {
            shell.snapshot().await?;
            return Ok(shell.publisher().snapshot());
        }
        Ok(snapshot)
    }

    async fn terminate(
        &self,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        super::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::TerminalTerminate)
            .await?;
        if let Some(shell) = state.callbacks.shell()
            && shell.owns(terminal).await
        {
            return shell.terminate(terminal).await;
        }
        let native = state
            .terminals
            .lock()
            .await
            .resolve(terminal)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TerminalTerminate,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        self.sessions
            .terminate(&state.owner, &native)
            .await
            .map_err(|error| {
                super::error::contextual_failure(
                    ProviderOperation::TerminalTerminate,
                    ProviderFailureKind::Runtime,
                    &error,
                )
            })?;
        state.terminals.lock().await.retire(terminal);
        Ok(())
    }

    async fn open_binding(&self, request: SessionRequest) -> Result<OpenedSession, ProviderError> {
        super::operation::check()?;
        let _initialization = self.initialization_lock.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if matches!(request.history, SessionHistory::Temporary)
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !request.configuration.resources.skills.is_empty()
                || !request.configuration.resources.mcp.is_empty())
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        if request.thread_id.as_str().trim().is_empty() || request.workspace.trim().is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Rejected))?;
        if self.generation_only && !matches!(request.history, SessionHistory::Temporary) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Policy,
            ));
        }
        let runtime = self.binding_runtime(&request.thread_id).await;
        self.collect_failed_runtime(&runtime).await?;
        if self.owners.lock().await.contains_key(&request.thread_id) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if let Some(resume) = request.history.resume_id() {
            let bindings = self
                .bindings
                .lock()
                .await
                .values()
                .cloned()
                .collect::<Vec<_>>();
            for state in bindings {
                if state.session.read().await.id() == resume.as_str() {
                    return Err(failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::ResourceConflict,
                    ));
                }
            }
        }
        let runtime_key = request.thread_id.clone();
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string())
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown))?;
        let session_scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), session_scope);
        self.sessions
            .subscribe(runtime_key.clone(), sink.clone())
            .await;
        let callbacks = Arc::new(CallbackRouter::new(self.closed.clone()));
        if !matches!(request.history, SessionHistory::Temporary) {
            let router: Arc<dyn NativeCallbackRouter> = callbacks.clone();
            let shell = Arc::new(super::shell_session::ShellSession::new(
                Arc::downgrade(&router),
                request.thread_id.clone(),
                sink.clone(),
            ));
            shell.set_cleanup_runtime(self.runtime.cleanup_runtime());
            let _ = callbacks.shell.set(shell);
        }
        let client_runtime = runtime.clone();
        let workspace = request.workspace.clone();
        let process_owner = request
            .resource_lease
            .as_ref()
            .and_then(|lease| lease.process_owner());
        let model_selection = request.configuration.model.clone();
        let capability = self.descriptor().capability;
        let client = async move {
            let client = client_runtime
                .client_with_process_owner(&workspace, process_owner.as_deref())
                .await?;
            let models = client.models().await?;
            let (_, reasoning) = resolve_model_selection(&model_selection, &models, &capability)?;
            Ok((client, reasoning))
        };
        let profile = Arc::new(Mutex::new(Some(make_profile(
            &self.profiles,
            &self.runtime_root,
            &request,
        )?)));
        let worker_profile = profile.clone();
        let skills = request.configuration.resources.skills.clone();
        let mcp = request
            .configuration
            .resources
            .mcp
            .iter()
            .map(mcp_config)
            .collect::<Vec<_>>();
        let profile_path = profile
            .lock()
            .await
            .as_ref()
            .expect("profile initialized")
            ._profile
            .path()
            .to_owned();
        let selected_mcp = request
            .configuration
            .resources
            .mcp
            .iter()
            .map(|resource| resource.name.clone())
            .collect::<Vec<_>>();
        let tools = request.tools.clone();
        let options = super::session::SessionOptions {
            isolated_text: matches!(request.history, SessionHistory::Temporary),
            session_id: request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: request.configuration.model.model.clone(),
            reasoning_effort: None,
            context_tier: request.configuration.model.context_window.clone(),
            workspace: PathBuf::from(&request.workspace),
            system_message: request.system_instructions.clone(),
            resources: super::session::SessionResources {
                skill_directories: vec![profile_path.join("skills")],
                selected_mcp,
                excluded_instructions: request
                    .configuration
                    .resources
                    .copilot_instruction_exclusions
                    .clone(),
            },
            tools: tools.clone(),
            native_callbacks: Some(callbacks.clone()),
        };
        let permissions: Arc<dyn ProviderPermissions> = callbacks.clone();
        let provider_tools: Arc<dyn ProviderTools> = callbacks.clone();
        let selection = SessionSelection {
            execution_owner: request.thread_id.clone(),
            correlation_id: request.thread_id.to_string(),
            session_id: request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: request.configuration.model.model.clone(),
            context_tier: request.configuration.model.context_window.clone(),
            tools: Some(tools),
            reuse: SessionReuse::Compatible,
        };
        let session = self
            .sessions
            .acquire(
                client,
                selection,
                permissions,
                provider_tools,
                move || async move {
                    let retained = worker_profile
                        .lock()
                        .await
                        .take()
                        .expect("resource profile prepared once");
                    Ok(PreparedSession {
                        options,
                        skills: Some(
                            skills
                                .iter()
                                .map(|skill| super::handle::SkillSelection {
                                    name: skill.name.clone(),
                                    enabled: skill.enabled,
                                })
                                .collect(),
                        ),
                        mcp: Some(mcp),
                        profile: Some(retained),
                    })
                },
                |_| Ok(()),
            )
            .await
            .map_err(|error| {
                error.downcast::<ProviderError>().unwrap_or_else(|error| {
                    super::error::contextual_failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::Initialization,
                        &error,
                    )
                })
            })?;
        callbacks
            .register_mcp_tools(&session, &request.configuration.resources)
            .await;
        let turn = self.sessions.turn(&runtime_key).await;
        let provider_session_id = session
            .id()
            .try_into()
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: (!matches!(request.history, SessionHistory::Temporary))
                .then_some(provider_session_id),
        };
        let state = Arc::new(BindingState {
            binding: binding.clone(),
            name: forge_provider_runtime::thread_name::ThreadName::new(),
            open_operation: super::operation::id()?,
            owner: request.thread_id.clone(),
            runtime,
            session: RwLock::new(session),
            request: Mutex::new(request),
            reported_event_types: Default::default(),
            sink,
            stream: Mutex::new(Some(stream)),
            turn,
            callbacks,
            admission: Mutex::new(()),
            active: Mutex::new(None),
            closing: std::sync::atomic::AtomicBool::new(false),
            unsafe_history: std::sync::atomic::AtomicBool::new(false),
            settlements: Mutex::new(HashMap::new()),
            cancellations: Mutex::new(HashMap::new()),
            retained_resources: Mutex::new(self.sessions.resources(&runtime_key).await),
            retired_resources: Mutex::new(Vec::new()),
            settled: tokio::sync::Notify::new(),
            retractions: Mutex::new(HashMap::new()),
            retracted_inputs: Mutex::new(HashMap::new()),
            inputs: Mutex::new(HashMap::new()),
            unconsumed: Mutex::new(HashSet::new()),
            close_failure: Mutex::new(None),
            compactions: Mutex::new(HashMap::new()),
            terminals: Arc::new(Mutex::new(super::terminal::TerminalRegistry::default())),
            terminals_collected: std::sync::atomic::AtomicBool::new(false),
            native_retired: std::sync::atomic::AtomicBool::new(false),
            history_deleted: std::sync::atomic::AtomicBool::new(false),
        });
        self.bindings
            .lock()
            .await
            .insert(binding_id.clone(), state.clone());
        self.sessions
            .observe_terminals(super::terminal::TerminalPublication {
                owner: state.owner.clone(),
                sink: state.sink.clone(),
                registry: state.terminals.clone(),
                publisher: state.callbacks.shell().map(|shell| shell.publisher()),
            })
            .await
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Runtime))?;
        self.owners
            .lock()
            .await
            .insert(state.owner.clone(), binding_id);
        if self.closed.load(Ordering::Acquire) {
            self.close_binding(&binding.id).await?;
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Close,
                    forge_provider_api::FailureDisposition::Closed,
                ),
            ));
        }
        if let Some(admission) = super::operation::current()
            && admission
                .context
                .check_admission(ProviderOperation::ThreadOpen)
                .is_err()
        {
            let reason = admission.context.interrupted().await;
            self.close_binding(&binding.id).await?;
            return Err(reason.failure(
                ProviderOperation::ThreadOpen,
                forge_provider_api::ProviderPhase::Close,
                forge_provider_api::FailureDisposition::Closed,
            ));
        }
        let events = state
            .stream
            .lock()
            .await
            .take()
            .expect("new binding owns its sole stream");
        Ok(OpenedSession {
            binding,
            capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            events,
        })
    }

    async fn configure_binding(
        &self,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        super::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::ThreadConfigure)
            .await?;
        let weak_state = Arc::downgrade(&state);
        super::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadConfigure)
            .await?;
        let mut next_request = state.request.lock().await.clone();
        if configuration == next_request.configuration {
            return Ok(ConfiguredSession {
                configuration,
                capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                    self.descriptor(),
                ),
                watermark: state.sink.watermark(),
            });
        }
        if matches!(next_request.history, SessionHistory::Temporary) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        let session = state.session.read().await.clone();
        if configuration.access == next_request.configuration.access
            && configuration.approval == next_request.configuration.approval
            && configuration.resources == next_request.configuration.resources
        {
            // Model selection changes neither native resource ownership nor the
            // permission scope of independently running helper terminals.
            let client = state.runtime.client(&next_request.workspace).await?;
            let models = client.models().await?;
            let (model, reasoning) = resolve_model_selection(
                &configuration.model,
                &models,
                &self.descriptor().capability,
            )?;
            state.turn.reset().map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
            })?;
            super::operation::dispatch_for(ProviderOperation::ThreadConfigure)?;
            if let Err(cause) = session
                .set_model_confirmed(
                    model.as_deref().unwrap_or("auto"),
                    reasoning,
                    configuration.model.context_window.as_deref(),
                )
                .await
            {
                let primary =
                    state.invalidate_configuration(super::error::trace_failure_kind(&cause));
                return Err(super::error::configuration_failure(primary, cause));
            }
            next_request.configuration = configuration.clone();
            *state.request.lock().await = next_request;
            state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
            let capabilities = forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            );
            if let Err(error) = state.sink.capabilities_changed(capabilities.clone()).await {
                return Err(ProviderError::Combined {
                    primary: Box::new(
                        state.invalidate_configuration(ProviderFailureKind::Transport),
                    ),
                    secondary: vec![ProviderError::from(error)],
                });
            }
            state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
            return Ok(ConfiguredSession {
                configuration,
                capabilities,
                watermark: state.sink.watermark(),
            });
        }
        let terminals = session.terminal_snapshot().await.map_err(|cause| {
            super::error::configuration_failure(
                ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadConfigure,
                        super::error::trace_failure_kind(&cause),
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Unchanged,
                    ),
                ),
                cause,
            )
        })?;
        let helper_has_terminals = match state.callbacks.shell() {
            Some(shell) => !shell.snapshot().await?.terminal.is_empty(),
            None => false,
        };
        if !terminals.terminal.is_empty() || helper_has_terminals {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if let Some(shell) = state.callbacks.shell()
            && shell.started().await
            && !self
                .sessions
                .retains_identity_on_refresh(&state.owner)
                .await
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        state.turn.reset().map_err(|_| {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Protocol,
            )
        })?;

        if matches!(next_request.history, SessionHistory::Durable { .. }) {
            next_request.history = SessionHistory::Durable {
                resume: Some(
                    state
                        .session
                        .read()
                        .await
                        .id()
                        .to_owned()
                        .try_into()
                        .map_err(|_| {
                            failure(
                                ProviderOperation::ThreadConfigure,
                                ProviderFailureKind::Protocol,
                            )
                        })?,
                ),
            };
        }
        next_request.configuration = configuration.clone();
        self.descriptor()
            .capability
            .validate_access(&next_request.configuration.access)
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?;

        let profile = Arc::new(Mutex::new(Some(make_profile(
            &self.profiles,
            &self.runtime_root,
            &next_request,
        )?)));
        let profile_path = profile
            .lock()
            .await
            .as_ref()
            .expect("profile initialized")
            ._profile
            .path()
            .to_owned();
        let worker_profile = profile.clone();
        let client_runtime = state.runtime.clone();
        let workspace = next_request.workspace.clone();
        let model_selection = next_request.configuration.model.clone();
        let capability = self.descriptor().capability;
        let client = async move {
            let client = client_runtime.client(&workspace).await?;
            let models = client.models().await?;
            let (_, reasoning) = resolve_model_selection(&model_selection, &models, &capability)?;
            Ok((client, reasoning))
        };
        let skills = next_request.configuration.resources.skills.clone();
        let mcp = next_request
            .configuration
            .resources
            .mcp
            .iter()
            .map(mcp_config)
            .collect::<Vec<_>>();
        let selected_mcp = next_request
            .configuration
            .resources
            .mcp
            .iter()
            .map(|resource| resource.name.clone())
            .collect::<Vec<_>>();
        let tools = next_request.tools.clone();
        let options = super::session::SessionOptions {
            isolated_text: matches!(next_request.history, SessionHistory::Temporary),
            session_id: next_request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: next_request.configuration.model.model.clone(),
            reasoning_effort: None,
            context_tier: next_request.configuration.model.context_window.clone(),
            workspace: PathBuf::from(&next_request.workspace),
            system_message: next_request.system_instructions.clone(),
            resources: super::session::SessionResources {
                skill_directories: vec![profile_path.join("skills")],
                selected_mcp,
                excluded_instructions: next_request
                    .configuration
                    .resources
                    .copilot_instruction_exclusions
                    .clone(),
            },
            tools: tools.clone(),
            native_callbacks: Some(state.callbacks.clone()),
        };
        let permissions: Arc<dyn ProviderPermissions> = state.callbacks.clone();
        let provider_tools: Arc<dyn ProviderTools> = state.callbacks.clone();
        let selection = SessionSelection {
            execution_owner: next_request.thread_id.clone(),
            correlation_id: next_request.thread_id.to_string(),
            session_id: next_request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: next_request.configuration.model.model.clone(),
            context_tier: next_request.configuration.model.context_window.clone(),
            tools: Some(tools),
            reuse: SessionReuse::Refresh,
        };
        let acquired = self
            .sessions
            .acquire(
                client,
                selection,
                permissions,
                provider_tools,
                move || async move {
                    let retained = worker_profile
                        .lock()
                        .await
                        .take()
                        .expect("resource profile prepared once");
                    Ok(PreparedSession {
                        options,
                        skills: Some(
                            skills
                                .iter()
                                .map(|skill| super::handle::SkillSelection {
                                    name: skill.name.clone(),
                                    enabled: skill.enabled,
                                })
                                .collect(),
                        ),
                        mcp: Some(mcp),
                        profile: Some(retained),
                    })
                },
                |_| Ok(()),
            )
            .await;
        let session = match acquired {
            Ok(session) => session,
            Err(error) => {
                let cause = error.downcast::<ProviderError>().unwrap_or_else(|error| {
                    super::error::contextual_failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Runtime,
                        &error,
                    )
                });
                if super::operation::current().is_some_and(|operation| !operation.dispatched()) {
                    return Err(cause);
                }
                state.closing.store(true, Ordering::Release);
                state.callbacks.revoke();
                state
                    .close_failure
                    .lock()
                    .await
                    .get_or_insert(cause.clone());
                return Err(super::error::configuration_failure(
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadConfigure,
                            super::error::trace_failure_kind(&cause),
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Preparation,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    ),
                    cause,
                ));
            }
        };
        state.callbacks.retire_all(&state.binding.id).await?;
        state
            .callbacks
            .register_mcp_tools(&session, &next_request.configuration.resources)
            .await;
        let resources = self.sessions.resources(&state.owner).await;
        let native_id = forge_provider_api::ProviderSessionId::try_from(session.id().to_owned())
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
            })?;
        let identity_changed = state.session.read().await.id() != native_id.as_str();
        *state.session.write().await = session;
        *state.terminals.lock().await = super::terminal::TerminalRegistry::default();
        if matches!(next_request.history, SessionHistory::Durable { .. }) {
            next_request.history = SessionHistory::Durable {
                resume: Some(native_id.clone()),
            };
        }
        self.sessions
            .observe_terminals(super::terminal::TerminalPublication {
                owner: state.owner.clone(),
                sink: state.sink.clone(),
                registry: state.terminals.clone(),
                publisher: state.callbacks.shell().map(|shell| shell.publisher()),
            })
            .await
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Runtime,
                )
            })?;
        let replaced = std::mem::replace(&mut *state.retained_resources.lock().await, resources);
        if let Some(replaced) = replaced {
            state.retired_resources.lock().await.push(replaced);
        }
        *state.request.lock().await = next_request;
        if let Err(cause) = state
            .collect_retired_profiles(ProviderOperation::ThreadConfigure)
            .await
        {
            state.closing.store(true, Ordering::Release);
            state.callbacks.close_admission();
            state
                .close_failure
                .lock()
                .await
                .get_or_insert(cause.clone());
            return Err(super::error::configuration_failure(
                ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadConfigure,
                        super::error::trace_failure_kind(&cause),
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ),
                cause,
            ));
        }
        state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
        if identity_changed
            && let Err(error) = state
                .sink
                .activity_writer()
                .send_wait(forge_provider_api::AdapterActivity::Thread {
                    thread_id: state.owner.clone(),
                    event: forge_provider_api::ThreadEvent::IdentityResolved(native_id),
                })
                .await
        {
            let cause = ProviderError::from(error);
            let primary = state.invalidate_configuration(ProviderFailureKind::Transport);
            return Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cause],
            });
        }
        if let Err(error) = state
            .sink
            .capabilities_changed(
                forge_provider_api::capability::CapabilityManifest::from_descriptor(
                    self.descriptor(),
                ),
            )
            .await
        {
            let cause = ProviderError::from(error);
            let primary = state.invalidate_configuration(ProviderFailureKind::Transport);
            return Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cause],
            });
        }
        state.confirm_configuration_health(self.closed.load(Ordering::Acquire))?;
        Ok(ConfiguredSession {
            configuration,
            capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            watermark: state.sink.watermark(),
        })
    }

    async fn steer_input(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        super::operation::check()?;
        let state = self.binding(binding, ProviderOperation::TurnSteer).await?;
        let weak_state = Arc::downgrade(&state);
        let target_scope = request.scope.clone();
        super::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                let _ = state.turn.request_stop_for(&target_scope);
            }
        });
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if request.scope.thread_id != state.owner {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let submission_id = request.delivery.submission_id().cloned();
        let receipt = request.delivery.receipt().cloned();
        let covered_input = receipt
            .as_ref()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        let active_scope = state
            .active
            .lock()
            .await
            .as_ref()
            .map(|active| active.scope.clone());
        if active_scope
            .as_ref()
            .is_some_and(|scope| scope != &request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if !state.turn.is_active() || active_scope.is_none() {
            return Err(ProviderError::NotConsumed);
        }
        let delivery_trace = super::input::DeliveryTrace::new(
            &request.scope,
            covered_input.clone(),
            ProviderOperation::TurnSteer,
        );
        if let Some(input) = covered_input {
            state
                .turn
                .register_input(&request.scope, input)
                .map_err(|_| {
                    failure(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::WrongInvocation,
                    )
                })?;
        }
        let callbacks = state
            .callbacks
            .callbacks(&request.scope)
            .await
            .map_err(|cause| cause.for_operation(ProviderOperation::TurnSteer))?;
        let input = forge_provider_api::input::MessageInput {
            // A steered input carries its own elements, such as a question response, and no
            // standing context; they precede the user's words.
            prompt: [
                forge_provider_api::forge::input_block(&request.input),
                match request.input.user_input() {
                    Some(forge_provider_api::PromptInput::Text(text)) => text.clone(),
                    Some(forge_provider_api::PromptInput::Skill { name, arguments }) => {
                        format!("Use skill {name} with arguments: {arguments}")
                    }
                    None => String::new(),
                },
            ]
            .into_iter()
            .filter(|text| !text.is_empty())
            .collect::<Vec<_>>()
            .join("\n"),
            attachments: request.attachments,
        };
        callbacks.control.before_send(&request.scope).await?;
        if let Some(shell) = state.callbacks.shell() {
            shell.interrupt_waits();
        }
        let session = state.session.read().await.clone();
        let workspace = state.request.lock().await.workspace.clone();
        state
            .turn
            .steer_native(
                Some(&request.scope),
                submission_id.clone(),
                |authority| async {
                    session
                        .steer(
                            input,
                            receipt,
                            &request.scope,
                            &workspace,
                            authority,
                            &delivery_trace,
                        )
                        .await
                        .map_err(anyhow::Error::new)
                },
            )
            .await
            .map_err(|error| {
                error
                    .downcast_ref::<ProviderError>()
                    .cloned()
                    .unwrap_or_else(|| {
                        failure(ProviderOperation::TurnSteer, ProviderFailureKind::Protocol)
                    })
            })?;
        Ok(match submission_id {
            Some(submission_id) => SteeringAcceptance::Tracked { submission_id },
            None => SteeringAcceptance::Context,
        })
    }

    async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        // A force-stopped client cannot answer terminal or session teardown, and every native
        // RPC on it reports the generation's sticky observation failure. Its bindings are
        // collected with the failed generation instead, which also removes this one.
        let bound = self.bindings.lock().await.get(binding).cloned();
        if let Some(state) = bound {
            self.collect_failed_runtime(&state.runtime).await?;
        }
        let pending_preparation = self.pending_inputs.fence_binding(binding);
        let Some(state) = self.bindings.lock().await.get(binding).cloned() else {
            return super::operation::wait(pending_preparation)
                .await
                .map_err(|_| {
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    )
                });
        };
        // Revoke authority before waiting for any admitted mutation or native I/O.
        state.closing.store(true, Ordering::Release);
        state.callbacks.close_admission();
        let mut failures = Vec::new();
        let shell_cleanup = match state.callbacks.shell() {
            Some(shell) => Some(shell.start_close().await),
            None => None,
        };
        let should_stop = match super::operation::wait(state.admission.lock()).await {
            Ok(_admission) => state
                .active
                .lock()
                .await
                .as_ref()
                .is_some_and(|active| !active.task.is_finished()),
            Err(_) => {
                failures.push(ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Timeout,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ));
                state
                    .active
                    .lock()
                    .await
                    .as_ref()
                    .is_some_and(|active| !active.task.is_finished())
            }
        };
        if should_stop && let Err(error) = state.interrupt().await {
            failures.push(error);
        }

        // Attempt independent cleanup even when foreground collection failed. The binding
        // retains its profile, callbacks, native handle, and each unfinished phase for retry.
        let session = state.session.read().await.clone();
        if !state.terminals_collected.load(Ordering::Acquire) {
            let terminals = if session.client_collected() {
                Ok(())
            } else {
                super::operation::wait(session.terminate_all())
                    .await
                    .unwrap_or_else(|_| {
                        Err(failure(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        ))
                    })
            };
            match terminals {
                Ok(()) => state.terminals_collected.store(true, Ordering::Release),
                Err(error) => failures.push(error),
            }
        }
        if !state.native_retired.load(Ordering::Acquire) {
            match super::operation::wait(self.sessions.retire(&state.owner)).await {
                Ok(Ok(())) => {
                    if self.generation_only {
                        self.sessions
                            .clear_retired_temporary_slot(&state.owner)
                            .await;
                    }
                    state.native_retired.store(true, Ordering::Release);
                }
                Ok(Err(error)) => {
                    failures.push(error.downcast::<ProviderError>().unwrap_or_else(|error| {
                        super::error::contextual_failure(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Transport,
                            &error,
                        )
                    }))
                }
                Err(_) => failures.push(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Timeout,
                )),
            }
        }
        if state.native_retired.load(Ordering::Acquire) {
            match state.collect_execution().await {
                Ok(None | Some(Ok(()))) => {}
                Ok(Some(Err(error))) | Err(error) => failures.push(error),
            }
            let temporary = matches!(
                state.request.lock().await.history,
                SessionHistory::Temporary
            );
            if temporary && !state.history_deleted.load(Ordering::Acquire) {
                match super::operation::wait(
                    session
                        .inner
                        .client()
                        .delete_session(session.inner.id())
                        .trace_request("session.delete"),
                )
                .await
                {
                    Ok(Ok(())) => state.history_deleted.store(true, Ordering::Release),
                    Ok(Err(error)) => failures.push(super::error::sdk_failure(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Transport,
                        &error,
                    )),
                    Err(_) => failures.push(ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Close,
                            forge_provider_api::FailureDisposition::Uncertain,
                        ),
                    )),
                }
            }
        }
        // Native retirement precedes this wait so an in-flight preparation RPC cannot form a close cycle.
        let preparations_collected = match super::operation::wait(pending_preparation).await {
            Ok(()) => true,
            Err(_) => {
                failures.push(ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Timeout,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ));
                false
            }
        };
        if let Some(cleanup) = shell_cleanup
            && let Err(error) = cleanup.await
        {
            failures.push(error);
        }
        let foreground_collected = preparations_collected
            && state.active.lock().await.is_none()
            && !state.turn.is_active()
            && state.callbacks.running_callbacks.load(Ordering::Acquire) == 0;
        if state.native_retired.load(Ordering::Acquire)
            && state.terminals_collected.load(Ordering::Acquire)
            && foreground_collected
        {
            if let Some(resources) = state.retained_resources.lock().await.as_ref()
                && let Err(error) = resources._profile.close(ProviderOperation::ThreadClose)
            {
                failures.push(error);
            }
            if let Err(error) = state
                .collect_retired_profiles(ProviderOperation::ThreadClose)
                .await
            {
                failures.push(error);
            }
        } else if failures.is_empty() {
            failures.push(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if !failures.is_empty() {
            let first = failures.remove(0);
            let primary = state
                .close_failure
                .lock()
                .await
                .get_or_insert(first)
                .clone();
            return Err(if failures.is_empty() {
                primary
            } else {
                ProviderError::Combined {
                    primary: Box::new(primary),
                    secondary: failures,
                }
            });
        }
        if !self.generation_only {
            state.runtime.shutdown().await?;
        }
        state.retained_resources.lock().await.take();
        self.closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .insert(binding.clone());
        self.binding_runtimes.lock().await.remove(&state.owner);
        self.bindings.lock().await.remove(binding);
        self.owners.lock().await.remove(&state.owner);
        Ok(())
    }

    /// Terminate the binding's own CLI and collect its retained resources.
    async fn terminate_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let Some(state) = self.bindings.lock().await.get(binding).cloned() else {
            return Ok(());
        };
        state.closing.store(true, Ordering::Release);
        state.callbacks.close_admission();
        drop(self.pending_inputs.fence_binding(binding));
        state
            .session
            .read()
            .await
            .generation
            .fail(forge_provider_api::ObservationFailure::LifecycleUnavailable);
        self.collect_failed_runtime(&state.runtime).await
    }

    /// Collect a failed initialization whose runtime never installed a binding.
    async fn retire_unbound_runtime(
        &self,
        thread: &forge_provider_api::ThreadId,
    ) -> Result<(), ProviderError> {
        let _initialization = if self.generation_only {
            None
        } else {
            Some(self.initialization_lock.lock().await)
        };
        if self.owners.lock().await.contains_key(thread) {
            return Ok(());
        }
        let runtime = self.binding_runtimes.lock().await.get(thread).cloned();
        if let Some(runtime) = runtime {
            if self.generation_only {
                self.collect_failed_runtime(&runtime).await?;
                self.sessions.retire(thread).await.map_err(|error| {
                    super::handle::log_native_failure(
                        ProviderOperation::ThreadClose,
                        error.as_ref(),
                    );
                    super::error::contextual_failure(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Transport,
                        &error,
                    )
                })?;
                self.sessions.clear_retired_temporary_slot(thread).await;
            } else {
                runtime.terminate_opening().await?;
                self.collect_failed_runtime(&runtime).await?;
                runtime.shutdown().await?;
            }
            self.binding_runtimes.lock().await.remove(thread);
        }
        Ok(())
    }

    /// Interrupt and collect exactly the addressed turn without reclassifying its native outcome.
    async fn interrupt_invocation(
        &self,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        self.pending_inputs.cancel(binding, &request.scope).await;
        let state = self
            .binding(binding, ProviderOperation::TurnInterrupt)
            .await?;
        let operation = super::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let receipt = |withdrawn| -> Result<TurnInterruptResult, ProviderError> {
            Ok(TurnInterruptResult {
                withdrawn,
                operation_id: operation.context.id().clone(),
                thread_id: request.scope.thread_id.clone(),
                turn_id: request.scope.turn_id().map_err(|_| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::WrongInvocation,
                    )
                })?,
                watermark: state.sink.watermark(),
            })
        };
        if let Some(result) = state
            .cancellations
            .lock()
            .await
            .get(&request.scope)
            .cloned()
        {
            return receipt(result?);
        }
        if let Some(completed) = state.settlements.lock().await.get(&request.scope).cloned() {
            completed?;
            return receipt(None);
        }
        if !state
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| active.scope == request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let _admission = state.admission.lock().await;
        if let Some(completed) = state.settlements.lock().await.get(&request.scope).cloned() {
            completed?;
            return receipt(None);
        }
        // Revalidate under admission; an old interruption cannot select a successor.
        if !state
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| active.scope == request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        super::operation::dispatch_for(ProviderOperation::TurnInterrupt)?;
        let stop = state.interrupt_with_policy(request.input).await;
        let collected = match state.collect_execution().await {
            Ok(None | Some(Ok(()))) => Ok(()),
            Ok(Some(Err(error))) | Err(error) => Err(error),
        };
        let result = match (stop, collected) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        };
        let result = result.map(|()| state.turn.withdrawal());
        state
            .cancellations
            .lock()
            .await
            .insert(request.scope.clone(), result.clone());
        receipt(result?)
    }

    async fn fork_history(
        &self,
        request: SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let operation = super::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        let _admission = self.initialization_lock.lock().await;
        if let Some(retained) = self.forks.lock().await.get(&operation_id) {
            if retained.context != context || retained.request != request {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            return retained.result.clone();
        }
        let immutable_request = request.clone();
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let (session_id, checkpoint, workspace, source) = match &request.source {
            ForkSource::Binding(binding) | ForkSource::BindingCheckpoint { binding, .. } => {
                let state = self.binding(binding, ProviderOperation::ThreadFork).await?;
                let workspace = state.request.lock().await.workspace.clone();
                if state.binding.provider_session_id.is_none() {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::Rejected,
                    ));
                }
                let (session_id, checkpoint) = if let ForkSource::BindingCheckpoint {
                    provider_session_id,
                    checkpoint,
                    ..
                } = &request.source
                {
                    (provider_session_id.clone(), Some(checkpoint.clone()))
                } else {
                    let id = forge_provider_api::ProviderSessionId::try_from(
                        state.session.read().await.id().to_owned(),
                    )
                    .map_err(|_| {
                        failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                    })?;
                    (id, None)
                };
                (session_id, checkpoint, workspace, Some(state))
            }
            ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => (
                provider_session_id.clone(),
                Some(checkpoint.clone()),
                request.target.workspace.clone(),
                None,
            ),
        };
        let unavailable = || failure(ProviderOperation::ThreadFork, ProviderFailureKind::Rejected);
        let (source, persisted_successor) = if source.is_none()
            && let Some(checkpoint) = &checkpoint
        {
            let client = self.runtime.client(&workspace).await?;
            let cut = client
                .persisted_fork_cut(session_id.as_str(), checkpoint)
                .await?
                .ok_or_else(unavailable)?;
            match cut {
                ForkCut::Before(successor) => (None, Some(successor)),
                ForkCut::Tip => {
                    // An open-ended request needs an idle source guard through native dispatch.
                    let bindings = self.bindings.lock().await;
                    let mut candidates = bindings.values().filter(|state| {
                        state.binding.provider_session_id.as_ref() == Some(&session_id)
                    });
                    let source = candidates.next().cloned().ok_or_else(unavailable)?;
                    if candidates.next().is_some() {
                        return Err(failure(
                            ProviderOperation::ThreadFork,
                            ProviderFailureKind::HistoryConflict,
                        ));
                    }
                    (Some(source), None)
                }
            }
        } else {
            (source, None)
        };
        let _source_admission = if let Some(state) = &source {
            Some(state.admission.lock().await)
        } else {
            None
        };
        let (client, successor) = if let Some(state) = &source {
            if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::BindingClosed,
                ));
            }
            if state.unsafe_history.load(Ordering::Acquire) {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::BindingInvalidated,
                ));
            }
            state
                .require_native_idle(ProviderOperation::ThreadFork)
                .await?;
            let session = state.session.read().await.clone();
            if session.id() != session_id.as_str() {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            session.ensure_healthy()?;
            let successor = if let Some(checkpoint) = &checkpoint {
                match session
                    .fork_cut(checkpoint, ProviderOperation::ThreadFork)
                    .await?
                    .ok_or_else(unavailable)?
                {
                    ForkCut::Before(successor) => Some(successor),
                    ForkCut::Tip => None,
                }
            } else {
                None
            };
            (session.client(), successor)
        } else {
            (self.runtime.client(&workspace).await?, persisted_successor)
        };
        let unknown = ProviderError::from(
            ProviderFailure::new(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::Transport,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        );
        self.forks.lock().await.insert(
            operation_id.clone(),
            RetainedFork {
                context: context.clone(),
                request: immutable_request,
                result: Err(unknown),
            },
        );
        let result = client
            .fork(
                session_id.as_str().to_owned(),
                successor.map(|id| id.as_str().to_owned()),
            )
            .await
            .and_then(|id| {
                Ok(forge_provider_api::ProviderForkResult::unprofiled(
                    id.try_into().map_err(|_| {
                        failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                    })?,
                ))
            });
        self.forks
            .lock()
            .await
            .get_mut(&operation_id)
            .expect("fork retains its admitted operation")
            .result = result.clone();
        result
    }

    async fn compact_history(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        let operation = super::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        request.validate_context(&context)?;
        let state = self
            .binding(binding, ProviderOperation::ThreadCompact)
            .await?;
        if !matches!(&request.scope, forge_provider_api::EventScope::SessionOperation { thread_id, .. } if thread_id == &state.owner)
        {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let weak_state = Arc::downgrade(&state);
        super::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadCompact)
            .await?;
        if let Some(result) = state.compactions.lock().await.get(&operation_id).cloned() {
            return result;
        }
        state.compactions.lock().await.insert(
            operation_id.clone(),
            Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Transport,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
            )),
        );
        let result = self
            .sessions
            .compact(&state.owner, operation_id.as_str().to_owned())
            .await
            .map(|compaction| CompactionResult {
                compaction,
                watermark: state.sink.watermark(),
            });
        state
            .compactions
            .lock()
            .await
            .insert(operation_id, result.clone());
        result
    }

    /// Rewind an idle binding's conversation to a recorded turn checkpoint.
    async fn rewind_conversation(
        &self,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let state = self
            .binding(binding, ProviderOperation::ThreadRewind)
            .await?;
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadRewind)
            .await?;
        let session = state.session.read().await.clone();
        session
            .rewind_after(request.after.as_ref().map(|checkpoint| checkpoint.as_str()))
            .await
    }

    async fn retract_input(
        &self,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let operation = super::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        let state = self
            .binding(binding, ProviderOperation::InputRetract)
            .await?;
        let weak_state = Arc::downgrade(&state);
        super::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if let Some(retained) = state.retractions.lock().await.get(&operation_id) {
            return retained.replay(&context, &request);
        }

        if !state
            .inputs
            .lock()
            .await
            .get(&request.submission_id)
            .is_some_and(|(scope, attempt)| {
                *scope == request.scope && *attempt == request.attempt_id
            })
        {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::WrongInvocation,
            ));
        }
        if let Some(previous) = state
            .retracted_inputs
            .lock()
            .await
            .get(&request.submission_id)
        {
            let outcome = state
                .retractions
                .lock()
                .await
                .get(previous)
                .map(|retained| retained.outcome.clone())
                .unwrap_or(InputRetractOutcome::Unknown);
            return Ok(if outcome == InputRetractOutcome::Unknown {
                outcome
            } else {
                InputRetractOutcome::Unavailable(
                    forge_provider_api::InputRetractUnavailable::HistoryBoundaryChanged,
                )
            });
        }
        if state
            .unconsumed
            .lock()
            .await
            .contains(&request.submission_id)
        {
            state.retractions.lock().await.insert(
                operation_id.clone(),
                RetainedRetraction {
                    context: context.clone(),
                    request: request.clone(),
                    outcome: InputRetractOutcome::NeverConsumed,
                },
            );
            return Ok(InputRetractOutcome::NeverConsumed);
        }
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::InputRetract)
            .await?;
        if !state
            .settlements
            .lock()
            .await
            .get(&request.scope)
            .is_some_and(|result| {
                result.as_ref().is_ok_and(|settlement| {
                    matches!(
                        settlement.result().outcome(),
                        forge_provider_api::turn::TurnOutcome::Interrupted
                    )
                })
            })
        {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::NotCancelled,
            ));
        }
        let target = state
            .turn
            .checked_retraction(&request.submission_id, request.boundary.as_str())
            .map_err(|_| {
                failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::Protocol,
                )
            })?;
        let Some(target) = target else {
            return Ok(InputRetractOutcome::Unavailable(
                forge_provider_api::InputRetractUnavailable::HistoryBoundaryChanged,
            ));
        };
        // Record uncertainty before polling a destructive RPC; a dropped awaiter cannot replay it.
        state.retractions.lock().await.insert(
            operation_id.clone(),
            RetainedRetraction {
                context: context.clone(),
                request: request.clone(),
                outcome: InputRetractOutcome::Unknown,
            },
        );
        state
            .retracted_inputs
            .lock()
            .await
            .insert(request.submission_id.clone(), operation_id.clone());
        state.unsafe_history.store(true, Ordering::Release);
        state.callbacks.revoke();
        let session = state.session.read().await.clone();
        match session.rewind(target).await {
            Ok(()) => {
                let outcome = InputRetractOutcome::Retracted {
                    boundary: request.boundary,
                };
                state
                    .retractions
                    .lock()
                    .await
                    .get_mut(&operation_id)
                    .expect("retraction retains its admitted operation")
                    .outcome = outcome.clone();
                state.unsafe_history.store(false, Ordering::Release);
                Ok(outcome)
            }
            Err(error) => {
                if !operation.dispatched() {
                    state
                        .retracted_inputs
                        .lock()
                        .await
                        .remove(&request.submission_id);
                    state.unsafe_history.store(false, Ordering::Release);
                    return Err(error);
                }
                state.closing.store(true, Ordering::Release);
                state.callbacks.retire_all(binding).await?;
                Ok(InputRetractOutcome::Unknown)
            }
        }
    }

    /// Resolve a read-only catalog context without creating a replacement binding.
    async fn query_workspace(
        &self,
        context: QueryContext,
        operation: ProviderOperation,
    ) -> Result<String, ProviderError> {
        match context {
            QueryContext::Workspace(context) => Ok(context.workspace),
            QueryContext::Binding(binding) => Ok(self
                .binding(&binding, operation)
                .await?
                .request
                .lock()
                .await
                .workspace
                .clone()),
        }
    }

    fn descriptor(&self) -> forge_provider_api::ProviderDescriptor {
        crate::REGISTRATION.registration().descriptor()
    }

    async fn submit(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        pending: &forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let state = self.binding(binding, ProviderOperation::TurnStart).await?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        super::operation::check()
            .map_err(|cause| ProviderError::PreparationFailed(Box::new(cause)))?;
        let weak_state = Arc::downgrade(&state);
        let target_scope = request.scope.clone();
        super::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                let _ = state.turn.request_stop_for(&target_scope);
            }
        });
        let _admission = tokio::select! {
            biased;
            _ = pending.cancelled() => {
                pending.check_admission(ProviderOperation::TurnStart)?;
                unreachable!("pending cancellation is sticky");
            }
            admission = state.admission.lock() => admission,
        };
        pending.check_admission(ProviderOperation::TurnStart)?;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        if state.settlements.lock().await.contains_key(&request.scope) {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let submission_id = request.submission_id.clone();
        let attempt_id = request.attempt_id.clone();
        let isolated_text = matches!(
            state.request.lock().await.history,
            SessionHistory::Temporary
        );
        if isolated_text && (!request.tools.is_empty() || request.tool_endpoint.is_some()) {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Policy,
            ));
        }
        let allowed_tools = request
            .tools
            .iter()
            .map(|tool| tool.name.to_owned())
            .collect::<HashSet<_>>();
        if request.scope.thread_id != state.owner
            || request.receipt.id().as_str() != request.submission_id.as_str()
            || request.receipt.attempt_id().map_err(|_| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        if state.stream.lock().await.is_some() {
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::BindingInvalidated,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            ));
        }
        let previous = {
            let mut active = state.active.lock().await;
            if active.as_ref().is_some_and(|task| !task.task.is_finished()) {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            active.take()
        };
        if let Some(previous) = previous {
            match previous.task.await {
                Ok(Ok(())) => {}
                Ok(Err(_)) => {}
                Err(_) => {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Runtime,
                    ));
                }
            }
        }
        let event_sink = state.sink.invocation_sink(&request.scope)?;
        let session = state.session.read().await.clone();
        // The SDK session's own workspace path is Copilot's session-state directory, so the
        // project directory comes from the request that opened this binding.
        let workspace = state.request.lock().await.workspace.clone();
        let client = state.runtime.client(&workspace).await?;
        let models = tokio::select! {
            biased;
            _ = pending.cancelled() => {
                pending.check_admission(ProviderOperation::TurnStart)?;
                unreachable!("pending cancellation is sticky");
            }
            models = client.models() => models?,
        };
        let (selected_model, reasoning) = resolve_model_selection(
            &request.configuration.model,
            &models,
            &self.descriptor().capability,
        )
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        session
            .set_model(
                selected_model.as_deref().unwrap_or("auto"),
                reasoning,
                request.configuration.model.context_window.as_deref(),
            )
            .await?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        let callbacks = InvocationCallbacks {
            scope: request.scope.clone(),
            generation: 0,
            permissions: request.permissions.clone(),
            tools: request.provider_tools.clone(),
            control: request.turn_control.clone(),
            allowed_tools,
            _resource_lease: request.resource_lease.clone(),
            session_directory: super::session_directory::SessionDirectory::from_session(&session),
        };
        state.callbacks.install(callbacks).await?;
        let callback_generation = state.callbacks.callbacks(&request.scope).await?.generation;
        let history_repaired = self.sessions.repair(&state.owner).await.is_some();
        if let Err(error) = pending.check_admission(ProviderOperation::TurnStart) {
            state.callbacks.retire_all(&state.binding.id).await?;
            return Err(error);
        }
        let (accepted, acceptance) = tokio::sync::oneshot::channel();
        let turn = state.turn.clone();
        let task_state = state.clone();
        let grant_scope = request.scope.clone();
        let invocation_scope = request.scope.clone();
        let collecting_submission = submission_id.clone();
        state
            .inputs
            .lock()
            .await
            .insert(submission_id.clone(), (request.scope.clone(), attempt_id));
        // A repaired history is reported as a typed notice on this input. Copilot has no
        // mid-session developer channel, so the turn's standing sections and elements travel as
        // one `<forge>` block at the start of the user message.
        let mut request = request;
        if history_repaired {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::HistoryRepaired);
        }
        let instructions = request.user_message_block();
        let delivery_trace = Arc::new(super::input::DeliveryTrace::new(
            &request.scope,
            Some(forge_provider_api::CoveredInput::new(
                submission_id.clone(),
                request.attempt_id.clone(),
            )),
            ProviderOperation::TurnStart,
        ));
        let options = super::prompt::TurnOptions {
            delivery_trace: delivery_trace.clone(),
            workspace,
            reported_event_types: state.reported_event_types.clone(),
            model: selected_model,
            capability: self.descriptor().capability,
            input: request.input,
            recovered: request.recovered_inputs,
            instructions,
            attachments: forge_provider_api::input::MessageInput {
                prompt: String::new(),
                attachments: request.attachments,
            },
            receipt: Some(request.receipt),
            dispatch: Some(request.dispatch),
            submission_id: Some(submission_id.clone()),
            scope: request.scope.clone(),
            accepted: Some(accepted),
        };
        let control: Arc<CallbackRouter> = state.callbacks.clone();
        let (activated, activation) = tokio::sync::oneshot::channel();
        let (registered, registration) = tokio::sync::oneshot::channel();
        let native_operation = super::operation::current();
        let dispatch_evidence = native_operation.clone();
        let (start_sender, start_receiver) = tokio::sync::oneshot::channel();
        let task = tokio::spawn(super::operation::scope(native_operation, async move {
            if registration.await.is_err() {
                return Err(ProviderError::Cancelled);
            }
            let native_start = start_receiver
                .await
                .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
            let guard = match turn.activate(Some(event_sink.clone()), None) {
                Ok(guard) => {
                    let _ = activated.send(Ok(()));
                    guard
                }
                Err(_) => {
                    let error = failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::ExecutionActive,
                    );
                    let _ = activated.send(Err(()));
                    return Err(error);
                }
            };
            let result = super::prompt::run(
                &session,
                &guard,
                &native_start,
                options,
                &event_sink,
                control.as_ref(),
                task_state.callbacks.clone(),
            )
            .await;
            let native_result = result;
            task_state
                .callbacks
                .finish_foreground_scope(&grant_scope, callback_generation)
                .await;
            drop(guard);
            native_result
        }));
        let collecting = state.clone();
        let history_sessions = self.sessions.clone();
        let history_session = state.session.read().await.clone();
        let collect_scope = invocation_scope.clone();
        let task = forge_provider_runtime::retained_task::RetainedTask::new(
            ProviderOperation::TurnStart,
            task,
        );
        let driver = Arc::new(CopilotTurnDriver {
            native: task,
            start: Mutex::new(Some(start_sender)),
            state: collecting.clone(),
            sessions: history_sessions,
            session: history_session,
            dispatch: dispatch_evidence,
            submission: collecting_submission.clone(),
        });
        let address = forge_provider_api::TurnAddress {
            scope: collect_scope.clone(),
            thread_id: collect_scope.thread_id.clone(),
            turn_id: collect_scope.turn_id().map_err(|_| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })?,
        };
        let retained = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            driver,
            collecting.sink.clone(),
            address,
        )?);
        let collecting_turn = retained.clone();
        let collector = tokio::spawn(async move {
            let result = collecting_turn.join().await;
            let rejected = result.as_ref().is_err_and(|error| {
                matches!(
                    error,
                    ProviderError::NotConsumed | ProviderError::PreparationFailed(_)
                )
            }) || collecting
                .unconsumed
                .lock()
                .await
                .contains(&collecting_submission);
            collecting
                .settlements
                .lock()
                .await
                .insert(collect_scope.clone(), result.clone());
            collecting.settled.notify_waiters();
            if rejected
                || result
                    .as_ref()
                    .is_err_and(ProviderError::is_clean_cancellation)
                    && collecting
                        .turn
                        .foreground_anchor()
                        .is_ok_and(|anchor| anchor.is_none())
            {
                Ok(())
            } else {
                result.map(|_| ())
            }
        });
        *state.active.lock().await = Some(ActiveExecution {
            scope: invocation_scope,
            task: collector,
        });
        // Native cancellation now has a stable collector; do not wait for activation or acceptance.
        pending.registered();
        let _ = registered.send(());
        match activation.await {
            Ok(Ok(())) => {}
            Ok(Err(())) => {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            Err(_) => {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Runtime,
                ));
            }
        }
        drop(_admission);
        match acceptance.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => return Err(error),
            Err(_) => {
                delivery_trace.failure(
                    super::input::DeliveryStage::AcceptanceChannel,
                    ProviderFailureKind::Runtime,
                    None,
                );
                return Err(retained
                    .join()
                    .await
                    .err()
                    .unwrap_or(ProviderError::Observation(
                        forge_provider_api::ObservationFailure::Disconnected,
                    )));
            }
        }
        retained.started().await?;
        Ok(InputAcceptance { submission_id })
    }
}

/// Register allocation ownership before any fallible binding or native preparation.
fn make_profile(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    root: &Path,
    request: &SessionRequest,
) -> Result<RetainedResources, ProviderError> {
    let operation = super::operation::current()
        .map_or(ProviderOperation::ThreadOpen, |operation| {
            operation.operation
        });
    prepare_profile(
        profiles,
        root,
        request.resource_lease.clone(),
        operation,
        |profile| profile.bind_skills(&request.configuration.resources.skills, "skills"),
    )
}

/// Keep failed preparation and independent cleanup causes without surrendering the allocation.
fn prepare_profile(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    root: &Path,
    lease: Option<Arc<dyn ResourceLease>>,
    operation: ProviderOperation,
    prepare: impl FnOnce(
        &mut forge_provider_runtime::profile::ResourceProfile,
    ) -> Result<(), forge_provider_runtime::profile::ProfileError>,
) -> Result<RetainedResources, ProviderError> {
    let profile = forge_provider_runtime::profile::ResourceProfile::create(root, "copilot")
        .map_err(|error| error.into_provider_error(operation))?;
    let slot = Arc::new(std::sync::Mutex::new(ProfileContents {
        profile: Some(profile),
        lease,
    }));
    {
        let mut profiles = profiles.lock_unpoisoned();
        profiles.retain(|slot| slot.lock_unpoisoned().profile.is_some());
        profiles.push(slot.clone());
    }
    let owner = RetainedProfile { slot };
    let prepared = {
        let mut retained = owner.slot.lock_unpoisoned();
        prepare(
            retained
                .profile
                .as_mut()
                .expect("allocated profile is registered before preparation"),
        )
    };
    if let Err(error) = prepared {
        let cause = error.into_provider_error(operation);
        return Err(match owner.close(operation) {
            Ok(()) => cause,
            Err(cleanup) => ProviderError::PreparationCleanup {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            },
        });
    }
    Ok(RetainedResources { _profile: owner })
}

/// Retry released native profiles without closing allocations still leased by a binding.
fn collect_profiles(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let mut retained = profiles.lock_unpoisoned();
    let mut failures = Vec::new();
    retained.retain(|slot| {
        if slot.lock_unpoisoned().profile.is_none() {
            return false;
        }
        if Arc::strong_count(slot) > 1 {
            failures.push(failure(operation, ProviderFailureKind::ResourceConflict));
            return true;
        }
        match close_profile_slot(slot, operation) {
            Ok(()) => false,
            Err(error) => {
                failures.push(error);
                true
            }
        }
    });
    if failures.is_empty() {
        return Ok(());
    }
    let primary = failures.remove(0);
    Err(if failures.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary: failures,
        }
    })
}

fn resolve_model_selection(
    selection: &ModelSelection,
    models: &[forge_provider_api::ProviderModel],
    capability: &forge_provider_api::ProviderCapability,
) -> Result<(Option<String>, Option<String>), ProviderError> {
    selection.service_tier.validate(capability).map_err(|_| {
        failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        )
    })?;
    let model = match selection.model.as_deref() {
        Some(selected) => models
            .iter()
            .find(|model| model.id == selected)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?,
        None => models.iter().find(|model| model.is_default).ok_or(
            forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::ModelDefaultReset,
            ),
        )?,
    };
    if selection.service_tier != forge_provider_api::ServiceTier::Standard
        && !model.service_tiers.contains(&selection.service_tier)
    {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        ));
    }
    let reasoning = match &selection.reasoning {
        ReasoningSelection::Default => None,
        ReasoningSelection::Lowest => model.reasoning.first().cloned(),
        ReasoningSelection::Level(level)
            if model.reasoning.iter().any(|choice| choice == level) =>
        {
            Some(level.clone())
        }
        ReasoningSelection::Level(_) => {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Rejected,
            ));
        }
    };
    if selection.context_window.as_ref().is_some_and(|selected| {
        !model
            .context_window
            .iter()
            .any(|window| window.id == *selected)
    }) {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok((selection.model.clone(), reasoning))
}

fn mcp_config(launch: &forge_provider_api::session::McpLaunch) -> (String, Map<String, Value>) {
    let mut payload = match &launch.transport {
        forge_provider_api::session::McpTransport::Stdio {
            command,
            arguments,
            environment,
        } => json!({
            "type":"stdio", "command":command, "args":arguments, "env":environment,
        }),
        forge_provider_api::session::McpTransport::Http { url, headers } => {
            json!({"type":"http","url":url,"headers":headers})
        }
        forge_provider_api::session::McpTransport::Sse { url, headers } => {
            json!({"type":"sse","url":url,"headers":headers})
        }
    };
    let object = payload
        .as_object_mut()
        .expect("MCP transport encodes as an object");
    if let Some(timeout) = launch.timeout {
        object.insert("timeout".into(), json!(timeout.as_millis()));
    }
    if let Some(directory) = &launch.working_directory {
        object.insert("cwd".into(), json!(directory));
    }
    if let Some(tools) = &launch.tools {
        let tools = match tools {
            forge_provider_api::session::McpToolSelection::All => vec!["*"],
            forge_provider_api::session::McpToolSelection::Only(names) => {
                names.iter().map(|name| name.as_str()).collect()
            }
        };
        object.insert("tools".into(), json!(tools));
    }
    (
        launch.name.clone(),
        payload.as_object().cloned().unwrap_or_default(),
    )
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
        github_copilot_sdk::hooks::HookEvent,
        github_copilot_sdk::hooks::HookActor,
    ) {
        let session = actor.unwrap_or("root-session");
        let input = serde_json::from_value(json!({
            "sessionId": session, "timestamp": 0.0, "cwd": ".",
            "toolName": "grep_search", "toolArgs": {"query": "InvoiceError"},
        }))
        .unwrap();
        let actor = serde_json::from_value(match actor {
            Some(agent) => json!({"agentId": agent, "agentType": "search-subagent"}),
            None => json!({}),
        })
        .unwrap();
        (
            github_copilot_sdk::hooks::HookEvent::PreToolUse {
                input,
                ctx: github_copilot_sdk::hooks::HookContext {
                    session_id: github_copilot_sdk::SessionId::new("root-session"),
                },
            },
            actor,
        )
    }

    /// Child hooks fail before permission lookup while the root retains its barrier.
    #[tokio::test]
    async fn native_child_pre_tool_hook_is_denied() {
        let router = Arc::new(CallbackRouter::default());
        let parent = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("child-hook"),
            "parent",
        );
        install_with(&router, &parent, Arc::new(RootHookAuthority)).await;
        let hooks = super::super::permission::checkpoint_hooks(router);
        let (event, actor) = pre_tool_hook(Some("call_search"));
        assert!(matches!(
            hooks.on_hook_with_actor(event, actor).await,
            github_copilot_sdk::hooks::HookOutput::PreToolUse(_)
        ));
        let (event, actor) = pre_tool_hook(None);
        assert!(matches!(
            hooks.on_hook_with_actor(event, actor).await,
            github_copilot_sdk::hooks::HookOutput::None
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
        let handler = super::super::permission::handler(router);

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
                    github_copilot_sdk::SessionId::new("native"),
                    github_copilot_sdk::RequestId::new("permission"),
                    serde_json::from_value(
                        json!({"kind": kind, "toolName": name, "toolCallId": "call"}),
                    )
                    .unwrap(),
                )
                .await;
            let github_copilot_sdk::handler::PermissionResult::Decision { decision, .. } = result
            else {
                panic!("native callback omitted its decision");
            };
            assert_eq!(
                serde_json::to_value(decision).unwrap(),
                json!({
                    "kind": "reject", "feedback": expected,
                })
            );
        }
    }
}

#[cfg(test)]
mod retained_recovery_tests {
    use super::*;
    use crate::support::{self, AcceptedReceipt, context, queued_request};
    use forge_provider_api::ProviderEvent;
    use forge_provider_api::provider::Provider;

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
            assert!(state.session.read().await.generation.failed().is_none());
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
                    .any(|request| request["method"] == "session.abort")
            );
        }
        .await;
    }
}
