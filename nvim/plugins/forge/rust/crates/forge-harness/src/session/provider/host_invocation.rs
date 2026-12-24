use std::sync::{Arc, Mutex};

use async_trait::async_trait;
use forge_provider_api::{
    BindingId, InvocationScope, ProviderError, ProviderId,
    control::{ProviderTools, ToolCall, ToolReply},
    error::{ProviderOperationError, ProviderErrorKind, ProviderOperation},
    permissions::{
        PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
        ProviderPermissions,
    },
    session::CallbackError,
    turn_control::TurnControl,
};
use futures_util::FutureExt;
use tokio::sync::Notify;

use crate::session::tools::{ControlToolExecutor, ControlToolInvocation, ControlTurnContext};
use crate::session::tools::control_endpoint::BindingControl;

use super::{TurnUpdates, TurnReport, ThreadScope};

/// Admit tool callbacks and retain their results for one provider invocation.
pub(crate) struct HostInvocation {
    provider_closed: Arc<std::sync::atomic::AtomicBool>,
    provider_id: ProviderId,
    binding: BindingId,
    scope: InvocationScope,
    pub(super) submission_scope: super::request::SubmissionScope,
    executor: ControlToolExecutor,
    child_executor: ControlToolExecutor,
    filesystem_authoring: bool,
    permissions: Arc<crate::session::approvals::provider::ProviderPermissionContext>,
    directories: Mutex<Option<super::approval::DirectoryPolicyGuard>>,
    tools: std::collections::HashSet<String>,
    checkpoint: Option<crate::session::checkpoints::ToolGate>,
    turn_updates: Arc<TurnUpdates>,
    binding_control: Option<Arc<BindingControl>>,
    collection_published: std::sync::OnceLock<Result<(), CallbackError>>,
    events: super::HarnessEventSink,
    skills: Mutex<Option<super::approval::SkillPermissions>>,
    /// Keep correlating late tool results after temporary skill permissions expire.
    pub(super) skill_reads: Option<Mutex<crate::skill::SkillReads>>,
    state: Mutex<InvocationState>,
    changed: Notify,
    tool_callbacks: Option<tokio::sync::mpsc::Sender<super::CallbackRequest>>,
    calls: Mutex<std::collections::HashMap<CallbackKey, Arc<HostCall>>>,
}

#[derive(Eq, Hash, PartialEq)]
struct CallbackKey {
    actor: InvocationScope,
    id: forge_provider_api::control::ToolCallId,
}

/// Report a refusal without turning a cancelled tool into a failed native interrupt.
fn refused_before_execution(name: &str, error: crate::error::HarnessError) -> ToolReply {
    if matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_)) {
        tracing::trace!(
            target: "forge::record",
            event_name = "adapter.tool.cancelled",
            stage = "before_publication",
            outcome = "failed_reply",
        );
        return cancelled_reply();
    }
    ToolReply::failed(crate::session::tools::control_tool_failure_text(
        name,
        &crate::session::tools::ToolError::Operation(error.into()),
        None,
        false,
    ))
}

struct HostCall {
    transport: HostCallTransport,
    call: ToolCall,
    state: Mutex<HostCallState>,
    changed: Notify,
}

impl HostCall {
    /// Bind a replay to the same transport, tool name, and arguments.
    fn matches(&self, call: &ToolCall, transport: HostCallTransport) -> bool {
        self.transport == transport && self.call.same_input(call)
    }
}

/// Distinguish native callbacks from HTTP calls that require host authorization.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HostCallTransport {
    Direct,
    Http,
    Child,
}

#[derive(Clone)]
enum HostCallState {
    Running,
    Published(HostCallReply),
    Complete(Result<ToolReply, ProviderError>),
}

type HostCallReply = futures_util::future::Shared<
        futures_util::future::BoxFuture<'static, Result<ToolReply, ProviderError>>,
    >;

struct RunningHostCall<'call, 'invocation> {
    record: &'call HostCall,
    admitted: &'call mut CallbackPermit<'invocation>,
}

impl Drop for RunningHostCall<'_, '_> {
    /// Mark the result uncertain when a dropped caller could leave a mutation unfinished.
    fn drop(&mut self) {
        let mut state = self
            .record
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if matches!(*state, HostCallState::Running) {
            let result = if self.admitted.resolved {
                Ok(cancelled_reply())
            } else {
                Err(ProviderError::MutationUnconfirmed)
            };
            *state = HostCallState::Complete(result);
        }
        self.record.changed.notify_waiters();
    }
}

/// Own the callback transports and policy leases retained by one invocation.
pub(crate) struct HostInvocationResources {
    pub(crate) provider_closed: Arc<std::sync::atomic::AtomicBool>,
    pub(crate) provider_id: ProviderId,
    pub(crate) permissions: Arc<crate::session::approvals::provider::ProviderPermissionContext>,
    pub(crate) directories: Option<super::approval::DirectoryPolicyGuard>,
    pub(crate) binding_control: Option<Arc<BindingControl>>,
    pub(crate) events: super::HarnessEventSink,
    pub(crate) skills: Option<super::approval::SkillPermissions>,
}

#[derive(Default)]
struct InvocationState {
    admission: Admission,
    native_input: NativeInputAdmission,
    pending: usize,
    failure: Option<CallbackError>,
    foreground_settled: bool,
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

struct CallbackPermit<'invocation> {
    invocation: &'invocation HostInvocation,
    resolved: bool,
}

impl HostInvocation {
    /// Create immutable routing before native input admission can trigger callbacks.
    pub(crate) fn new(
        binding: BindingId,
        scope: InvocationScope,
        request: &super::ProviderRequest,
        context: ControlTurnContext,
        tools: &[forge_provider_api::control::ControlToolDefinition],
        resources: HostInvocationResources,
    ) -> Self {
        let HostInvocationResources {
            provider_closed,
            provider_id,
            permissions,
            directories,
            binding_control,
            events,
            skills,
        } = resources;
        let turn_updates = Arc::clone(&context.turn_updates);
        let tool_callbacks = context.tool_callbacks.clone();
        let skill_reads = skills.as_ref()
            .and_then(|skills| crate::skill::SkillReads::new(&skills.access))
            .map(Mutex::new);
        let checkpoint = context.checkpoint.clone();
        // Keep access checks and the task's revocation fence, without handing a
        // child a check lease, task controls or an endpoint for session changes.
        let child = ControlTurnContext {
            checkpoint: checkpoint.clone(),
            permission_policy: context.permission_policy.clone(),
            permission_required: context.permission_required,
            session_permissions: context.session_permissions.clone(),
            tasks: context.tasks.clone(),
            task_generation: context.task_generation,
            callback_state: context.callback_state.clone(),
            submission_cancelled: context.submission_cancelled.clone(),
            question_discussion: context.question_discussion,
            workspace_root: context.workspace_root.clone(),
            repository_access: context.repository_access.clone(),
            repository_process: context.repository_process.clone(),
            repository: context.repository.clone(),
            lsp: context.lsp.clone(),
            ..ControlTurnContext::inactive(context.mode)
        };
        Self {
            provider_closed,
            provider_id,
            binding,
            scope,
            submission_scope: request.submission_scope(),
            filesystem_authoring: context.plan_authoring.is_some(),
            executor: ControlToolExecutor::new(context),
            child_executor: ControlToolExecutor::new(child),
            permissions,
            directories: Mutex::new(directories),
            tools: tools.iter().map(|tool| tool.name.to_owned()).collect(),
            checkpoint,
            turn_updates,
            binding_control,
            collection_published: std::sync::OnceLock::new(),
            events,
            skills: Mutex::new(skills),
            skill_reads,
            state: Mutex::new(InvocationState::default()),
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
        let mut state = self
            .state
            .lock()
            .expect("host invocation state is available");
        state.admission = Admission::Cancelled;
        if permission_failure.is_some() {
            state.failure.get_or_insert(CallbackError::Uncertain);
        }
        let native_input = state.native_input;
        drop(state);
        self.executor.cancel();
        self.child_executor.cancel();
        self.directories
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        if let Some(control) = &self.binding_control {
            control.unbind(self);
        }
        self.skills
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        self.changed.notify_waiters();
        native_input
    }

    /// Keep settled invocations and their late background observers outside foreground cleanup.
    pub(crate) fn foreground_pending(&self) -> bool {
        self.state
            .lock()
            .map_or(true, |state| !state.foreground_settled)
    }

    /// Commit the native-call boundary while this exact host invocation still permits admission.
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
        if let Some(control) = &self.binding_control {
            control.bind(&self.scope, self.clone());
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
            invocation: self,
            resolved: false,
        })
    }

    /// Close callback admission and drain admitted work and publication after native execution.
    pub(crate) async fn collect(&self) -> Result<(), CallbackError> {
        {
            let mut state = self
                .state
                .lock()
                .map_err(|_| CallbackError::Uncertain)?;
            if matches!(state.admission, Admission::Open) {
                state.admission = Admission::Finishing;
            }
        }
        if let Some(control) = &self.binding_control {
            control.unbind(self);
        }
        // Native-only goal evidence needs a retained batch revision even without a tool call.
        let collection_result = self.collection_published.get_or_init(|| {
            self.turn_updates
                .record(TurnReport::default())
                .map_err(|_| CallbackError::Uncertain)
        });
        self.executor.finish().await;
        self.child_executor.finish().await;
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self
                    .state
                    .lock()
                    .map_err(|_| CallbackError::Uncertain)?;
                if state.pending == 0 {
                    break;
                }
            }
            changed.await;
        }
        let events = self.events.close();
        self.skills
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        (*collection_result)?;
        if self.executor.mutation_failed() || self.child_executor.mutation_failed() {
            return Err(CallbackError::Uncertain);
        }
        let mut state = self
            .state
            .lock()
            .map_err(|_| CallbackError::Uncertain)?;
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
        state.foreground_settled = true;
        Ok(())
    }
}

impl Drop for CallbackPermit<'_> {
    /// Mark an abandoned mutation uncertain before releasing the callback count.
    fn drop(&mut self) {
        let mut state = self
            .invocation
            .state
            .lock()
            .expect("host invocation state is available");
        state.pending -= 1;
        if !self.resolved {
            state.failure = Some(CallbackError::Uncertain);
        }
        drop(state);
        self.invocation.changed.notify_waiters();
    }
}

impl HostInvocation {
    /// Retain the reply future so a repeated callback shares the same commit.
    fn commit_reply(
        &self,
        call_id: forge_provider_api::control::ToolCallId,
        batch: super::TurnUpdate,
        mut message: ToolReply,
    ) -> HostCallReply {
        let commit = self.tool_callbacks.clone();
        let scope = self.scope.clone();
        async move {
            let report = batch.report();
            if report.plan_submit.is_some() || report.goal_control.is_some() {
                let sender = commit.ok_or_else(|| {
                    ProviderError::from(ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Rejected,
                    ))
                })?;
                // The session adopts the new task revision before acknowledging the commit.
                match super::CallbackRequest::send(&sender, scope, call_id, batch).await? {
                    super::CallbackReply::Applied => {}
                    super::CallbackReply::PlanApproved(revision) => {
                        let (_, warnings) = message.text.split_once('\n').unwrap_or(("", ""));
                        message.text = if warnings.is_empty() {
                            format!("Approved revision {revision}. End this turn.")
                        } else {
                            format!("Approved revision {revision}. End this turn.\n{warnings}")
                        };
                    }
                    super::CallbackReply::PlanRejected(reason) => {
                        return Ok(ToolReply::failed(reason));
                    }
                }
            }
            Ok(message)
        }
        .boxed()
        .shared()
    }

    /// Run a tool once and wait for the session to record its result when required.
    async fn execute_call(
        &self,
        call_id: forge_provider_api::control::ToolCallId,
        record: &HostCall,
        admitted: &mut CallbackPermit<'_>,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        let mut invocation = ControlToolInvocation::from(record.call.clone());
        if let Some(child) = child {
            invocation.child = Some(crate::session::tools::ChildPublication {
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
                admitted.resolved = true;
                return Ok(refused_before_execution(&record.call.name, error));
            }
        };
        let mut report = TurnReport::default();
        let message = match outcome.result {
            Ok(result) => ToolReply::succeeded(result.into_message(&mut report)),
            Err(error) => ToolReply::failed(crate::session::tools::control_tool_failure_text(
                &record.call.name,
                &error,
                outcome.rejected_plan.as_ref(),
                self.filesystem_authoring,
            )),
        };
        let batch = self.turn_updates.record_for_commit(report)?;
        let publication = self.commit_reply(call_id, batch, message);
        *record.state.lock().map_err(|_| rejected())? =
            HostCallState::Published(publication.clone());
        record.changed.notify_waiters();
        admitted.resolved = true;
        publication.await
    }
}

#[async_trait]
impl ProviderTools for HostInvocation {
    /// Name the toolset or task that enables a tool, matching its advertised requirement.
    fn unavailable_reason(&self, name: &str) -> String {
        forge_tools::toolsets::unavailable_reason(name)
    }

    async fn call(&self, scope: &InvocationScope, call: ToolCall) -> Result<String, ProviderError> {
        self.call_reply(scope, call).await.map(|reply| reply.text)
    }

    /// Execute one call and report whether Harness refused it, with the refusal's reason.
    async fn call_reply(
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
    ) -> Result<String, ProviderError> {
        self.call_child_tool_reply(parent, child, call)
            .await
            .map(|reply| reply.text)
    }

    async fn call_child_tool_reply(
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

impl HostInvocation {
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
        // Replay the recorded reply even if the tool changed the active task.
        let retained = {
            let calls = self.calls.lock().map_err(|_| rejected())?;
            calls
                .get(&address)
                .map(|record| {
                    if !record.matches(&call, transport) {
                        return Err(rejected());
                    }
                    Ok(record.state.lock().map_err(|_| rejected())?.clone())
                })
                .transpose()?
        };
        match retained {
            Some(HostCallState::Complete(result)) => return result,
            Some(HostCallState::Published(publication)) => return publication.await,
            Some(HostCallState::Running) | None => {}
        }
        let mut admitted = match self.admit(scope) {
            Ok(admitted) => admitted,
            Err(ProviderError::Cancelled) => return Ok(cancelled_reply()),
            Err(error) => return Err(error),
        };
        // Replay, permission waits and refusals leave no pending tool updates.
        admitted.resolved = true;
        let (record, fresh) = {
            let mut calls = self.calls.lock().map_err(|_| rejected())?;
            if let Some(record) = calls.get(&address) {
                if !record.matches(&call, transport) {
                    return Err(rejected());
                }
                (record.clone(), false)
            } else {
                let record = Arc::new(HostCall {
                    transport,
                    call,
                    state: Mutex::new(HostCallState::Running),
                    changed: Notify::new(),
                });
                calls.insert(address, record.clone());
                (record, true)
            }
        };
        if fresh {
            let running = RunningHostCall {
                record: &record,
                admitted: &mut admitted,
            };
            let result = async {
                if let Some(child) = child {
                    let decision =
                        self.permissions
                            .authorize_child_tool(
                                scope,
                                child,
                                PermissionRequest {
                                    id: uuid::Uuid::new_v4().to_string(),
                                    provider: self.provider_id.clone(),
                                    subject: record.call.item_id.clone().map_or(
                                        PermissionSubject::Unattached,
                                        PermissionSubject::Tool,
                                    ),
                                    reason: None,
                                    target_list: vec![PermissionTarget::HostTool {
                                        name: record.call.name.clone(),
                                    }],
                                },
                            )
                            .await;
                    match decision {
                        PermissionResponse::Allow => {}
                        PermissionResponse::Cancelled => return Ok(cancelled_reply()),
                        PermissionResponse::Deny { reason } => {
                            return Ok(ToolReply::failed(
                                reason.unwrap_or_else(|| {
                                    "Harness denied the child tool call.".into()
                                }),
                            ));
                        }
                    }
                }
                if transport == HostCallTransport::Http
                    && let Some(denial) = self.authorize_http_tool(scope, &record.call.name).await?
                {
                    return Ok(denial);
                }
                // A dropped inspection cannot abandon a mutation. The owner retires questions
                // independently of their native reply.
                running.admitted.resolved = forge_tools::is_read_only(&record.call.name)
                    || record.call.name == "question_ask";
                self.execute_call(
                    record.call.id.clone(),
                    &record,
                    &mut *running.admitted,
                    child,
                )
                .await
            }
            .await;
            *record.state.lock().map_err(|_| rejected())? = HostCallState::Complete(result.clone());
            record.changed.notify_waiters();
            return result;
        }
        loop {
            let changed = record.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            let state = record.state.lock().map_err(|_| rejected())?.clone();
            match state {
                HostCallState::Running => changed.await,
                HostCallState::Published(publication) => {
                    let result = publication.await;
                    *record.state.lock().map_err(|_| rejected())? =
                        HostCallState::Complete(result.clone());
                    record.changed.notify_waiters();
                    return result;
                }
                HostCallState::Complete(result) => return result,
            }
        }
    }

    /// Apply the current policy to the actual HTTP tool and retain any refusal as its reply.
    async fn authorize_http_tool(
        &self,
        scope: &InvocationScope,
        name: &str,
    ) -> Result<Option<ToolReply>, ProviderError> {
        match self.permissions.before_tool(scope).await {
            Ok(()) => {}
            Err(ProviderError::Cancelled) => return Ok(Some(cancelled_reply())),
            Err(error) => return Err(error),
        }
        let response = self
            .permissions
            .authorize(
                scope,
                PermissionRequest {
                    id: uuid::Uuid::new_v4().to_string(),
                    provider: self.provider_id.clone(),
                    // HTTP MCP uses a transport request ID independent of ACP's tool item ID.
                    subject: PermissionSubject::Unattached,
                    reason: None,
                    target_list: vec![PermissionTarget::HostTool {
                        name: name.to_owned(),
                    }],
                },
            )
            .await;
        match response {
            PermissionResponse::Allow => Ok(None),
            PermissionResponse::Deny { reason } => {
                Ok(Some(ToolReply::failed(reason.unwrap_or_else(|| {
                    "Harness denied the host tool call.".into()
                }))))
            }
            PermissionResponse::Cancelled => Ok(Some(cancelled_reply())),
        }
    }
}

#[async_trait]
impl TurnControl for HostInvocation {
    async fn before_send(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        let mut admitted = self.admit(scope)?;
        admitted.resolved = true;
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
