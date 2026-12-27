//! Admit one turn's tool callbacks, run them once and wait for them to finish.

use std::sync::{Arc, Mutex};

use async_trait::async_trait;
use forge_provider_api::{
    BindingId, InvocationScope, ProviderError, ProviderId,
    error::{ProviderErrorKind, ProviderOperation, ProviderOperationError},
    host_tools::{ProviderTools, ToolCall, ToolReply},
    permissions::{
        PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
        ProviderPermissions,
    },
    session::CallbackError,
    turn_guard::TurnGuard,
};
use futures_util::{FutureExt, future};
use tokio::sync::{Notify, OnceCell};

use crate::session::tools::mcp_endpoint::BindingTools;
use crate::session::tools::{ToolContext, ToolExecutor, ToolInvocation};

use super::{ThreadScope, TurnReport, TurnUpdates};

/// Admit tool callbacks and retain their results for one provider invocation.
pub(crate) struct TurnCallbacks {
    provider_closed: Arc<std::sync::atomic::AtomicBool>,
    provider_id: ProviderId,
    binding: BindingId,
    scope: InvocationScope,
    pub(super) submission_scope: super::request::SubmissionScope,
    executor: ToolExecutor,
    child_executor: ToolExecutor,
    filesystem_authoring: bool,
    permissions: Arc<crate::session::approvals::provider::ProviderPermissionContext>,
    tools: std::collections::HashSet<String>,
    checkpoint: Option<crate::session::checkpoints::ToolGate>,
    turn_updates: Arc<TurnUpdates>,
    binding_tools: Option<Arc<BindingTools>>,
    events: super::HarnessEventSink,
    state: Mutex<CallbackState>,
    collected: OnceCell<()>,
    changed: Notify,
    tool_callbacks: Option<tokio::sync::mpsc::Sender<super::CallbackRequest>>,
    calls: Mutex<std::collections::HashMap<CallbackKey, Arc<HostCall>>>,
}

impl TurnCallbacks {
    /// Create immutable routing before native input admission can trigger callbacks.
    pub(crate) fn new(
        binding: BindingId,
        scope: InvocationScope,
        request: &super::ProviderRequest,
        context: ToolContext,
        tools: &[forge_provider_api::host_tools::ToolDefinition],
        resources: TurnCallbackResources,
    ) -> Self {
        let TurnCallbackResources {
            provider_closed,
            provider_id,
            permissions,
            binding_tools,
            events,
        } = resources;
        let turn_updates = Arc::clone(&context.turn_updates);
        let tool_callbacks = context.tool_callbacks.clone();
        let checkpoint = context.checkpoint.clone();
        // Keep access checks and the task's revocation fence, without handing a
        // child a check lease, task permissions or an endpoint for session changes.
        let child = ToolContext {
            checkpoint: checkpoint.clone(),
            permission_policy: context.permission_policy.clone(),
            session_permissions: context.session_permissions.clone(),
            tasks: context.tasks.clone(),
            task_generation: context.task_generation,
            callback_state: context.callback_state.clone(),
            submission_cancelled: context.submission_cancelled.clone(),
            question_discussion: context.question_discussion,
            workspace_root: context.workspace_root.clone(),
            repository: context.repository.clone(),
            lsp: context.lsp.clone(),
            ..ToolContext::inactive(context.mode)
        };
        Self {
            provider_closed,
            provider_id,
            binding,
            scope,
            submission_scope: request.submission_scope(),
            filesystem_authoring: context.plan_authoring.is_some(),
            executor: ToolExecutor::new(context),
            child_executor: ToolExecutor::new(child),
            permissions,
            tools: tools.iter().map(|tool| tool.name.to_owned()).collect(),
            checkpoint,
            turn_updates,
            binding_tools,
            events,
            state: Mutex::new(CallbackState::default()),
            collected: OnceCell::new(),
            changed: Notify::new(),
            tool_callbacks,
            calls: Mutex::new(std::collections::HashMap::new()),
        }
    }

    /// Require the exact invocation scope before acting on its work.
    pub(super) fn require_scope(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        if &self.scope != scope {
            return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
        }
        Ok(())
    }

    /// Cancel this invocation's tools without granting replacement callbacks its authority.
    pub(super) fn cancel(&self) -> NativeInputAdmission {
        let permission_failure = self.permissions.retire().err();
        let mut state = self.state.lock().expect("callback state is available");
        state.admission = Admission::Cancelled;
        if permission_failure.is_some() {
            state.failure.get_or_insert(CallbackError::Uncertain);
        }
        let native_input = state.native_input;
        drop(state);
        self.executor.cancel();
        self.child_executor.cancel();
        if let Some(tools) = &self.binding_tools {
            tools.unbind(self);
        }
        self.changed.notify_waiters();
        native_input
    }

    /// Keep settled invocations and their late background work outside call cleanup.
    pub(crate) fn call_pending(&self) -> bool {
        !self.collected.initialized()
    }

    /// Commit the native-call boundary while this turn still permits admission.
    pub(super) fn request_native_input(self: &Arc<Self>) -> Result<(), ProviderError> {
        let mut state = self.state.lock().map_err(|_| rejected())?;
        match state.admission {
            Admission::Open => {}
            Admission::Cancelled => {
                return Err(ProviderError::InputNotConsumed(Some(Box::new(
                    ProviderError::Cancelled,
                ))));
            }
            Admission::Finishing => {
                return Err(ProviderError::InputNotConsumed(Some(Box::new(rejected()))));
            }
        }
        state.native_input = NativeInputAdmission::Requested;
        if let Some(tools) = &self.binding_tools {
            tools.bind(&self.scope, self.clone());
        }
        Ok(())
    }

    /// Verify original invocation authority and get its immutable native generation.
    pub(super) fn binding_for(&self, scope: &InvocationScope) -> Result<&BindingId, ProviderError> {
        if &self.scope != scope {
            return Err(rejected());
        }
        Ok(&self.binding)
    }

    /// Close callback admission and drain admitted work and reply after native execution.
    pub(crate) async fn collect(&self) -> Result<(), CallbackError> {
        // Interrupt, terminal observation and binding close can collect the same turn.
        self.collected.get_or_try_init(|| self.finish_callbacks()).await?;
        let state = self.state.lock().map_err(|_| CallbackError::Uncertain)?;
        state.failure.map_or(Ok(()), Err)
    }

    /// Admit a callback only while its immutable invocation retains authority.
    fn admit(&self, scope: &InvocationScope) -> Result<CallbackPermit<'_>, ProviderError> {
        if scope != &self.scope {
            return Err(rejected());
        }
        let mut state = self.state.lock().map_err(|_| rejected())?;
        if matches!(state.admission, Admission::Cancelled) {
            return Err(ProviderError::Cancelled);
        }
        if self
            .provider_closed
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(ProviderOperationError::new(
                ProviderOperation::TurnStart,
                ProviderErrorKind::BindingClosed,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Invalidated,
            )
            .into());
        }
        if !matches!(state.admission, Admission::Open) {
            return Err(rejected());
        }
        state.pending = state.pending.checked_add(1).ok_or_else(rejected)?;
        Ok(CallbackPermit {
            callbacks: self,
            uncertain: false,
        })
    }

    async fn finish_callbacks(&self) -> Result<(), CallbackError> {
        {
            let mut state = self.state.lock().map_err(|_| CallbackError::Uncertain)?;
            if matches!(state.admission, Admission::Open) {
                state.admission = Admission::Finishing;
            }
        }
        if let Some(tools) = &self.binding_tools {
            tools.unbind(self);
        }
        self.executor.close();
        self.child_executor.close();
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.state.lock().map_err(|_| CallbackError::Uncertain)?;
                if state.pending == 0 {
                    break;
                }
            }
            changed.await;
        }
        self.executor.finish_mutations().await;
        self.child_executor.finish_mutations().await;
        let events = self.events.close();
        if self.executor.mutation_failed() || self.child_executor.mutation_failed() {
            return Err(CallbackError::Uncertain);
        }
        let state = self.state.lock().map_err(|_| CallbackError::Uncertain)?;
        if let Some(failure) = state.failure {
            return Err(failure);
        }
        match events {
            Ok(()) => {}
            Err(forge_provider_api::events::EventSendError::Closed) => {
                if !matches!(state.admission, Admission::Cancelled) {
                    return Err(CallbackError::Retired);
                }
            }
            Err(_) => return Err(CallbackError::Uncertain),
        }
        Ok(())
    }

    /// Correlate provider callbacks with replies without logging arguments or reply text.
    #[tracing::instrument(level = "trace", skip_all, fields(
        session_id = self.scope.thread().session_id().as_str(),
        provider = self.provider_id.as_str(),
        binding_id = self.binding.as_str(),
        exchange_id = scope.exchange_id.as_str(),
        turn_id = child.map_or(scope, |child| &child.scope).turn_id.as_str(),
        tool_id = call.id.as_str(),
        item_id = call.item_id.as_ref().map(|item| item.as_str()),
        method = call.name.as_str(),
    ))]
    async fn call_with_trace(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
        transport: HostCallTransport,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        tracing::trace!(event_name = "adapter.tool.request", direction = "incoming");
        let started = std::time::Instant::now();
        let result = self.run_call(scope, call, transport, child).await;
        tracing::trace!(
            event_name = "adapter.tool.response",
            direction = "outgoing",
            duration_ms = started.elapsed().as_millis() as u64,
            succeeded = result.as_ref().is_ok_and(|reply| !reply.is_failure()),
            error = result.as_ref().err().map(tracing::field::display),
        );
        result
    }

    /// Execute one admitted call, sharing its decision and result with duplicate deliveries.
    async fn run_call(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
        transport: HostCallTransport,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        if scope != &self.scope || !self.tools.contains(&call.name) {
            return Err(rejected());
        }
        let address = CallbackKey {
            actor: child.map_or(scope, |child| &child.scope).clone(),
            id: call.id.clone(),
        };
        let record = self
            .calls
            .lock()
            .map_err(|_| rejected())?
            .entry(address)
            .or_insert_with(|| {
                Arc::new(HostCall {
                    transport,
                    call: call.clone(),
                    reply: OnceCell::new(),
                    abandoned_reply: Mutex::new(None),
                })
            })
            .clone();
        if !record.matches(&call, transport) {
            return Err(rejected());
        }
        record
            .reply
            .get_or_init(|| self.admit_and_execute(scope, &record, child))
            .await
            .clone()
    }

    /// Admit, authorize and execute a call, or settle one whose running caller was dropped.
    async fn admit_and_execute(
        &self,
        scope: &InvocationScope,
        record: &HostCall,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        let abandoned = record
            .abandoned_reply
            .lock()
            .map_err(|_| rejected())?
            .clone();
        if let Some(reply) = abandoned {
            return reply.await;
        }
        let mut admitted = match self.admit(scope) {
            Ok(admitted) => admitted,
            Err(ProviderError::Cancelled) => return Ok(cancelled_reply()),
            Err(error) => return Err(error),
        };
        record.retain_reply(future::ready(Ok(cancelled_reply())).boxed().shared());
        if let Some(refusal) = self.authorize_call(scope, record, child).await? {
            return Ok(refusal);
        }
        // A dropped inspection cannot abandon a mutation. The owner retires questions
        // independently of their native reply.
        if !forge_tools::is_read_only(&record.call.name) && record.call.name != "question_ask" {
            let unconfirmed = future::ready(Err(ProviderError::MutationUnconfirmed));
            record.retain_reply(unconfirmed.boxed().shared());
            admitted.uncertain = true;
        }
        self.execute_call(record, &mut admitted, child).await
    }

    /// Apply the current policy to a tool call and get the reply that refuses it, if any.
    ///
    /// Direct native callbacks were already authorized by their adapter.
    async fn authorize_call(
        &self,
        scope: &InvocationScope,
        record: &HostCall,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<Option<ToolReply>, ProviderError> {
        if record.transport == HostCallTransport::Direct {
            return Ok(None);
        }
        let request = |subject| PermissionRequest {
            id: uuid::Uuid::new_v4().to_string(),
            provider: self.provider_id.clone(),
            subject,
            reason: None,
            target_list: vec![PermissionTarget::HostTool {
                name: record.call.name.clone(),
            }],
        };
        let response = if let Some(child) = child {
            let item = record.call.item_id.clone();
            let subject = item.map_or(PermissionSubject::Unattached, PermissionSubject::Tool);
            self.permissions
                .authorize_child_tool(scope, child, request(subject))
                .await
        } else {
            match self.permissions.before_tool(scope).await {
                Ok(()) => {}
                Err(ProviderError::Cancelled) => return Ok(Some(cancelled_reply())),
                Err(error) => return Err(error),
            }
            // HTTP MCP uses a transport request ID independent of ACP's tool item ID.
            self.permissions
                .authorize(scope, request(PermissionSubject::Unattached))
                .await
        };
        Ok(match response {
            PermissionResponse::Allow => None,
            PermissionResponse::Cancelled => Some(cancelled_reply()),
            PermissionResponse::Deny { reason } => Some(ToolReply::failed(
                reason.unwrap_or_else(|| "Harness denied the tool call.".into()),
            )),
        })
    }

    /// Run a tool and wait for the session to record its result when required.
    async fn execute_call(
        &self,
        record: &HostCall,
        admitted: &mut CallbackPermit<'_>,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        let mut invocation = ToolInvocation::from(record.call.clone());
        if let Some(child) = child {
            invocation.child = Some(crate::session::tools::ChildToolTarget {
                address: child.clone(),
                binding: self.binding.clone(),
                sink: self
                    .permissions
                    .child_sink(&self.scope, child)
                    .ok_or_else(rejected)?,
            });
        }
        let executor = match record.transport {
            // Serialize draft operations with Main under the same task permit.
            HostCallTransport::Child if forge_tools::plan::allows_child(&record.call.name) => {
                &self.executor
            }
            HostCallTransport::Child => &self.child_executor,
            HostCallTransport::Direct | HostCallTransport::Http => &self.executor,
        };
        let outcome = executor.execute(invocation).await;
        // A call that fails before producing its batch, such as a question wait retired by
        // cancellation, produces no pending tool update that would block collection.
        let outcome = match outcome {
            Ok(outcome) => outcome,
            Err(error) => {
                admitted.uncertain = false;
                return Ok(refused_before_execution(&record.call.name, error));
            }
        };
        let mut report = TurnReport::default();
        let message = match outcome.result {
            Ok(result) => ToolReply::succeeded(result.into_message(&mut report)),
            Err(error) => ToolReply::failed(crate::session::tools::tool_failure_text(
                &record.call.name,
                &error,
                outcome.rejected_plan.as_ref(),
                self.filesystem_authoring,
            )),
        };
        let batch = self.turn_updates.record_for_commit(report)?;
        let commit = commit_update(
            self.tool_callbacks.clone(),
            self.scope.clone(),
            record.call.id.clone(),
            batch,
            message,
        )
        .boxed()
        .shared();
        record.retain_reply(commit.clone());
        admitted.uncertain = false;
        commit.await
    }
}

#[async_trait]
impl ProviderTools for TurnCallbacks {
    /// Name the toolset or task that enables a tool, matching its advertised requirement.
    fn unavailable_reason(&self, name: &str) -> String {
        forge_tools::toolsets::unavailable_reason(name)
    }

    /// Execute one call and report whether Harness refused it, with the refusal's reason.
    async fn call(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        self.call_with_trace(scope, call, HostCallTransport::Direct, None)
            .await
    }

    async fn call_child_tool(
        &self,
        parent: &InvocationScope,
        child: &forge_provider_api::TurnAddress,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        if parent != &self.scope || !self.permissions.live_child(parent, child) {
            return Err(rejected());
        }
        if !self.permissions.child_tool(&call.name) {
            return Ok(ToolReply::failed("This tool requires the main agent."));
        }
        self.call_with_trace(parent, call, HostCallTransport::Child, Some(child))
            .await
    }

    /// Gate the actual HTTP call under the invocation selected by the binding endpoint.
    async fn call_http_reply(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        self.call_with_trace(scope, call, HostCallTransport::Http, None)
            .await
    }
}

#[async_trait]
impl TurnGuard for TurnCallbacks {
    async fn before_send(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        let _admitted = self.admit(scope)?;
        if let Some(gate) = &self.checkpoint {
            loop {
                let changed = self.changed.notified();
                tokio::pin!(changed);
                changed.as_mut().enable();
                if matches!(
                    self.state.lock().map_err(|_| rejected())?.admission,
                    Admission::Cancelled
                ) {
                    return Err(ProviderError::Cancelled);
                }
                tokio::select! {
                    result = gate.wait() => return result.map_err(|cause| {
                        match cause {
                            crate::session::checkpoints::CheckpointGateError::TimedOut => {
                                ProviderError::InputNotConsumed(Some(Box::new(ProviderError::from_failure(
                                    ProviderOperationError::new(
                                        ProviderOperation::TurnStart,
                                        ProviderErrorKind::Timeout,
                                    ),
                                    Some("Workspace checkpoint timed out after 25 seconds. Your prompt was not sent, and Forge made no edits.".into()),
                                ))))
                            }
                            crate::session::checkpoints::CheckpointGateError::Persistence
                            | crate::session::checkpoints::CheckpointGateError::GateClosed => rejected(),
                        }
                    }),
                    _ = changed => {}
                }
            }
        }
        Ok(())
    }

    fn is_cancelled(&self, scope: &InvocationScope) -> Result<bool, ProviderError> {
        if scope != &self.scope {
            return Err(rejected());
        }
        let state = self.state.lock().map_err(|_| rejected())?;
        Ok(matches!(state.admission, Admission::Cancelled))
    }
}

#[derive(Eq, Hash, PartialEq)]
struct CallbackKey {
    actor: InvocationScope,
    id: forge_provider_api::host_tools::ToolCallId,
}

/// Report a refusal without turning a cancelled tool into a failed native interrupt.
fn refused_before_execution(name: &str, error: crate::error::HarnessError) -> ToolReply {
    if matches!(
        error.kind(),
        crate::error::HarnessError::TurnCancelledError(_)
    ) {
        tracing::trace!(
            target: "forge::record",
            event_name = "adapter.tool.cancelled",
            stage = "before_publication",
            outcome = "failed_reply",
        );
        return cancelled_reply();
    }
    ToolReply::failed(crate::session::tools::tool_failure_text(
        name,
        &crate::session::tools::ToolError::Operation(error.into()),
        None,
        false,
    ))
}

/// Run one tool call once and share its reply with every delivery of the same call.
struct HostCall {
    transport: HostCallTransport,
    call: ToolCall,
    reply: OnceCell<Result<ToolReply, ProviderError>>,
    /// Reply for the next waiter when the caller running this call is dropped.
    abandoned_reply: Mutex<Option<HostCallReply>>,
}

type HostCallReply = future::Shared<future::BoxFuture<'static, Result<ToolReply, ProviderError>>>;

impl HostCall {
    /// Bind a replay to the same transport, tool name, and arguments.
    fn matches(&self, call: &ToolCall, transport: HostCallTransport) -> bool {
        self.transport == transport && self.call.same_input(call)
    }

    /// Set what the next waiter receives if the running caller is dropped from here on.
    fn retain_reply(&self, reply: HostCallReply) {
        *self
            .abandoned_reply
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(reply);
    }
}

/// Distinguish native callbacks from HTTP calls that require host authorization.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HostCallTransport {
    Direct,
    Http,
    Child,
}

/// Own the callback transports and policy leases retained by one invocation.
pub(crate) struct TurnCallbackResources {
    pub(crate) provider_closed: Arc<std::sync::atomic::AtomicBool>,
    pub(crate) provider_id: ProviderId,
    pub(crate) permissions: Arc<crate::session::approvals::provider::ProviderPermissionContext>,
    pub(crate) binding_tools: Option<Arc<BindingTools>>,
    pub(crate) events: super::HarnessEventSink,
}

#[derive(Default)]
struct CallbackState {
    admission: Admission,
    native_input: NativeInputAdmission,
    pending: usize,
    failure: Option<CallbackError>,
}

/// Distinguish host-only preparation from an input request handed to the adapter.
#[derive(Clone, Copy, Default)]
pub(super) enum NativeInputAdmission {
    #[default]
    Preparing,
    Requested,
}

#[derive(Default)]
enum Admission {
    #[default]
    Open,
    Finishing,
    Cancelled,
}

struct CallbackPermit<'turn> {
    callbacks: &'turn TurnCallbacks,
    /// Set while dropping the callback could leave a mutation unfinished.
    uncertain: bool,
}

impl Drop for CallbackPermit<'_> {
    /// Mark an abandoned mutation uncertain before releasing the callback count.
    fn drop(&mut self) {
        let mut state = self
            .callbacks
            .state
            .lock()
            .expect("callback state is available");
        state.pending -= 1;
        if self.uncertain {
            state.failure = Some(CallbackError::Uncertain);
        }
        drop(state);
        self.callbacks.changed.notify_waiters();
    }
}

/// Wait for the session to apply a plan or goal request, then settle the reply text.
async fn commit_update(
    session: Option<tokio::sync::mpsc::Sender<super::CallbackRequest>>,
    scope: InvocationScope,
    call_id: forge_provider_api::host_tools::ToolCallId,
    update: super::TurnUpdate,
    mut message: ToolReply,
) -> Result<ToolReply, ProviderError> {
    let report = update.report();
    if report.plan_submit.is_none() && report.goal_request.is_none() {
        return Ok(message);
    }
    let session = session.ok_or_else(rejected)?;
    // The session adopts the new task revision before acknowledging the commit.
    match super::CallbackRequest::send(&session, scope, call_id, update).await? {
        super::CallbackReply::Applied => {}
        super::CallbackReply::PlanApproved(revision) => {
            let (_, warnings) = message.text.split_once('\n').unwrap_or(("", ""));
            message.text = if warnings.is_empty() {
                format!("Approved revision {revision}. End this turn.")
            } else {
                format!("Approved revision {revision}. End this turn.\n{warnings}")
            };
        }
        super::CallbackReply::PlanRejected(reason) => return Ok(ToolReply::failed(reason)),
    }
    Ok(message)
}

/// Reject callbacks without exposing host storage or provider implementation state.
fn rejected() -> ProviderError {
    ProviderError::from(ProviderOperationError::new(
        ProviderOperation::TurnStart,
        ProviderErrorKind::Rejected,
    ))
}

fn cancelled_reply() -> ToolReply {
    ToolReply::failed("Tool call cancelled.")
}
