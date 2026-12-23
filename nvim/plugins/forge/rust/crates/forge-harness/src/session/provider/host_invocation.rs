use std::sync::{Arc, Mutex};

use async_trait::async_trait;
use forge_provider_api::{
    BindingId, InvocationScope, ProviderError, ProviderId,
    control::{ProviderTools, ToolCall, ToolReply},
    error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
    permissions::{
        PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
        ProviderPermissions,
    },
    session::{HostEffectFailure, ProviderHostEffects},
    turn_control::{HostTurnStatus, TurnControl},
};
use futures_util::FutureExt;
use tokio::sync::Notify;

use crate::session::tools::{ControlToolExecutor, ControlToolInvocation, ControlTurnContext};

use super::{CompletionSlot, ProviderCompletion, ScopeOwner};

/// Retain host callback authority and effects for exactly one normalized invocation.
pub(crate) struct HostInvocation {
    provider_closed: Arc<std::sync::atomic::AtomicBool>,
    provider_id: ProviderId,
    binding: BindingId,
    scope: InvocationScope,
    submission_invocation: super::contract::SubmissionInvocation,
    executor: ControlToolExecutor,
    child_executor: ControlToolExecutor,
    filesystem_authoring: bool,
    permissions: Arc<crate::session::approvals::provider::ProviderPermissionContext>,
    directories: Mutex<Option<super::approval::DirectoryExecution>>,
    tools: std::collections::HashSet<String>,
    checkpoint: Option<crate::session::checkpoints::ToolGate>,
    completion: Arc<CompletionSlot>,
    endpoint: Arc<crate::session::tools::control_session::ControlSession>,
    binding_control: Option<Arc<crate::session::tools::control_session::BindingControl>>,
    endpoint_collected: tokio::sync::OnceCell<Result<(), HostEffectFailure>>,
    relay: tokio::sync::Mutex<HostEventRelay>,
    skills: Mutex<Option<crate::skill::SkillExecution>>,
    skill_observer: Option<Arc<dyn super::events::EventObserver>>,
    state: Mutex<InvocationState>,
    changed: Notify,
    live_host_effects: Option<super::LiveHostEffectSender>,
    calls: Mutex<std::collections::HashMap<CallAddress, Arc<HostCall>>>,
}

#[derive(Eq, Hash, PartialEq)]
struct CallAddress {
    actor: InvocationScope,
    id: forge_provider_api::control::ToolCallId,
}

/// Report a refusal without turning a cancelled tool into a failed native interrupt.
fn refused_before_execution(name: &str, error: crate::error::HarnessError) -> ToolReply {
    if matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_)) {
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
    Published(HostCallPublication),
    Complete(Result<ToolReply, ProviderError>),
}

#[derive(Clone)]
struct HostCallPublication {
    result: futures_util::future::Shared<
        futures_util::future::BoxFuture<'static, Result<ToolReply, ProviderError>>,
    >,
}

struct RunningHostCall<'call, 'owner> {
    record: &'call HostCall,
    admitted: &'call mut AdmittedEffect<'owner>,
}

impl Drop for RunningHostCall<'_, '_> {
    /// Preserve ambiguity only when a dropped requester could abandon an effect.
    fn drop(&mut self) {
        let mut state = self
            .record
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if matches!(*state, HostCallState::Running) {
            let result = if self.admitted.published {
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
    pub(crate) directories: Option<super::approval::DirectoryExecution>,
    pub(crate) endpoint: Arc<crate::session::tools::control_session::ControlSession>,
    pub(crate) binding_control: Option<Arc<crate::session::tools::control_session::BindingControl>>,
    pub(crate) relay: HostEventRelay,
    pub(crate) skills: Option<crate::skill::SkillExecution>,
}

/// Retain host event publication until the foreground barrier has drained it.
pub(crate) struct HostEventRelay {
    stop: Option<tokio::sync::oneshot::Sender<()>>,
    worker: Option<tokio::task::JoinHandle<Result<(), HostEffectFailure>>>,
    result: Option<Result<(), HostEffectFailure>>,
}

impl HostEventRelay {
    pub(crate) fn start(
        _binding: BindingId,
        mut events: super::events::HarnessEventStream,
        sender: tokio::sync::mpsc::UnboundedSender<
            Result<
                super::bridge::ProviderObservation,
                forge_provider_api::events::EventDeliveryError,
            >,
        >,
    ) -> Self {
        let (stop, mut stopping) = tokio::sync::oneshot::channel();
        let worker = tokio::spawn(async move {
            let forward = |event: super::session_execution::QueueItem| {
                sender
                    .send(Ok(super::bridge::ProviderObservation {
                        event,
                        native: None,
                    }))
                    .map_err(|_| HostEffectFailure::Retired)
            };
            loop {
                tokio::select! {
                    _ = &mut stopping => break,
                    event = events.recv() => match event {
                        Ok(Some(event)) => forward(event)?,
                        Ok(None) => return Ok(()),
                        Err(error) => {
                            let _ = sender.send(Err(error));
                            return Err(HostEffectFailure::Uncertain);
                        }
                    }
                }
            }
            loop {
                match events.try_recv() {
                    Ok(event) => forward(event)?,
                    Err(
                        forge_provider_api::events::EventDeliveryError::Empty
                        | forge_provider_api::events::EventDeliveryError::Closed,
                    ) => return Ok(()),
                    Err(error) => {
                        let _ = sender.send(Err(error));
                        return Err(HostEffectFailure::Uncertain);
                    }
                }
            }
        });
        Self {
            stop: Some(stop),
            worker: Some(worker),
            result: None,
        }
    }

    /// Stop after producers settle, then collect every already-published event.
    async fn finish(&mut self) -> Result<(), HostEffectFailure> {
        if let Some(result) = self.result {
            return result;
        }
        if let Some(stop) = self.stop.take() {
            let _ = stop.send(());
        }
        let result = match self.worker.as_mut() {
            Some(worker) => worker.await.unwrap_or(Err(HostEffectFailure::Uncertain)),
            None => Err(HostEffectFailure::Uncertain),
        };
        self.worker.take();
        self.result = Some(result);
        result
    }
}

#[derive(Default)]
struct InvocationState {
    admission: Admission,
    native_input: NativeInputAdmission,
    pending: usize,
    failure: Option<HostEffectFailure>,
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

struct AdmittedEffect<'owner> {
    owner: &'owner HostInvocation,
    published: bool,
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
            endpoint,
            binding_control,
            relay,
            skills,
        } = resources;
        let completion = context.provider_completion.clone();
        let live_host_effects = context.live_host_effects.clone();
        let skill_observer = skills
            .as_ref()
            .map(crate::skill::SkillExecution::event_observer);
        let checkpoint = context.checkpoint.clone();
        // Keep access checks and the task's revocation fence, without handing a
        // child a check lease, task controls or an endpoint for session changes.
        let child = ControlTurnContext {
            checkpoint: checkpoint.clone(),
            permission_policy: context.permission_policy.clone(),
            permission_required: context.permission_required,
            session_permissions: context.session_permissions.clone(),
            task_controller: context.task_controller.clone(),
            task_generation: context.task_generation,
            task_authority_progress: context.task_authority_progress.clone(),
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
            submission_invocation: request.submission_invocation(),
            filesystem_authoring: context.plan_authoring.is_some(),
            executor: ControlToolExecutor::new(context),
            child_executor: ControlToolExecutor::new(child),
            permissions,
            directories: Mutex::new(directories),
            tools: tools.iter().map(|tool| tool.name.to_owned()).collect(),
            checkpoint,
            completion,
            endpoint,
            binding_control,
            endpoint_collected: tokio::sync::OnceCell::new(),
            relay: tokio::sync::Mutex::new(relay),
            skills: Mutex::new(skills),
            skill_observer,
            state: Mutex::new(InvocationState::default()),
            changed: Notify::new(),
            live_host_effects,
            calls: Mutex::new(std::collections::HashMap::new()),
        }
    }

    /// Get immutable invocation preferences only for the fully matching invocation scope.
    pub(crate) fn submission_invocation(
        &self,
        scope: &InvocationScope,
    ) -> Result<&super::contract::SubmissionInvocation, ProviderError> {
        if &self.scope != scope {
            return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
        }
        Ok(&self.submission_invocation)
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
            state.failure.get_or_insert(HostEffectFailure::Uncertain);
        }
        let native_input = state.native_input;
        drop(state);
        self.executor.cancel();
        self.child_executor.cancel();
        self.directories
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        self.endpoint.cancel_admission();
        if let Some(control) = &self.binding_control {
            control.unbind(&self.endpoint);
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
    pub(crate) fn request_native_input(&self) -> Result<(), ProviderError> {
        let mut state = self.state.lock().map_err(|_| rejected())?;
        match state.admission {
            Admission::Open => {}
            Admission::Cancelled => {
                return Err(ProviderError::PreparationFailed(Box::new(
                    ProviderError::Cancelled,
                )));
            }
            Admission::Finishing => {
                return Err(ProviderError::PreparationFailed(Box::new(rejected())));
            }
        }
        state.native_input = NativeInputAdmission::Requested;
        Ok(())
    }

    /// Verify original invocation authority and get its immutable native generation.
    pub(super) fn binding_for(&self, scope: &InvocationScope) -> Result<&BindingId, ProviderError> {
        if &self.scope != scope {
            return Err(rejected());
        }
        Ok(&self.binding)
    }

    /// Append host-owned skill-read observations after their normalized source event.
    pub(crate) fn observe(
        &self,
        event: &forge_provider_api::ProviderEvent,
    ) -> Result<Vec<super::events::HarnessEvent>, forge_provider_api::events::EventDeliveryError>
    {
        let additional = self
            .skill_observer
            .as_ref()
            .map_or_else(
                || Ok(Vec::new()),
                |observer| observer.additional_events(&self.scope.clone().into(), event),
            )?
            .into_iter()
            .map(|event| super::events::HarnessEvent::Host {
                scope: self.scope.clone().into(),
                event,
            })
            .collect::<Vec<_>>();
        Ok(additional)
    }

    /// Collect retained callback delivery after native execution has relinquished authority.
    pub(crate) async fn collect(&self) -> Result<(), HostEffectFailure> {
        self.settle(&self.scope).await
    }

    /// Route future HTTP requests only after native input is admitted.
    pub(super) fn bind_control_endpoint(&self) {
        if let Some(control) = &self.binding_control {
            control.bind(&self.endpoint);
        }
    }

    /// Admit a callback only while its immutable invocation retains authority.
    fn admit(&self, scope: &InvocationScope) -> Result<AdmittedEffect<'_>, ProviderError> {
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
            return Err(ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::BindingClosed,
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
        Ok(AdmittedEffect {
            owner: self,
            published: false,
        })
    }

    /// Close callback admission and await publication without depending on terminal delivery.
    async fn settle(&self, scope: &InvocationScope) -> Result<(), HostEffectFailure> {
        if scope != &self.scope {
            return Err(HostEffectFailure::Retired);
        }
        {
            let mut state = self
                .state
                .lock()
                .map_err(|_| HostEffectFailure::Uncertain)?;
            if matches!(state.admission, Admission::Open) {
                state.admission = Admission::Finishing;
            }
        }
        if let Some(control) = &self.binding_control {
            control.unbind(&self.endpoint);
        }
        let endpoint_result = *self
            .endpoint_collected
            .get_or_init(|| async {
                self.endpoint.finish().await;
                let completion = self.endpoint.take_output().await;
                self.completion
                    .publish(completion)
                    .map_err(|_| HostEffectFailure::Uncertain)
            })
            .await;
        self.executor.finish().await;
        self.child_executor.finish().await;
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let mut state = self
                    .state
                    .lock()
                    .map_err(|_| HostEffectFailure::Uncertain)?;
                if matches!(state.admission, Admission::Open) {
                    state.admission = Admission::Finishing;
                }
                if state.pending == 0 {
                    break;
                }
            }
            changed.await;
        }
        let relay_result = self.relay.lock().await.finish().await;
        self.skills
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        endpoint_result?;
        if self.executor.mutation_failed()
            || self.child_executor.mutation_failed()
            || self.endpoint.mutation_failed()
        {
            return Err(HostEffectFailure::Uncertain);
        }
        let mut state = self
            .state
            .lock()
            .map_err(|_| HostEffectFailure::Uncertain)?;
        if let Some(failure) = state.failure {
            return Err(failure);
        }
        if !(matches!(state.admission, Admission::Cancelled)
            && relay_result == Err(HostEffectFailure::Retired))
        {
            relay_result?;
        }
        state.foreground_settled = true;
        Ok(())
    }
}

impl Drop for AdmittedEffect<'_> {
    /// Keep cancellation during host publication visible to the terminal barrier.
    fn drop(&mut self) {
        let mut state = self
            .owner
            .state
            .lock()
            .expect("host invocation state is available");
        state.pending -= 1;
        if !self.published {
            state.failure = Some(HostEffectFailure::Uncertain);
        }
        drop(state);
        self.owner.changed.notify_waiters();
    }
}

impl HostInvocation {
    /// Request the live logical commit while retaining the exact batch for replay after a lost waiter.
    fn publication(
        &self,
        call_id: forge_provider_api::control::ToolCallId,
        batch: super::HostEffectBatch,
        mut message: ToolReply,
    ) -> HostCallPublication {
        let owner = self.live_host_effects.clone();
        let scope = self.scope.clone();
        let result = async move {
            let completion = &batch.completion;
            if !completion.plan_edit.is_empty()
                || !completion.design_patch.is_empty()
                || completion.plan_submit.is_some()
                || completion.goal_control.is_some()
                || completion.plan_question.is_some()
                || completion.question_withdrawal.is_some()
            {
                let owner = owner.ok_or_else(|| {
                    ProviderError::from(ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Rejected,
                    ))
                })?;
                // The owner adopts any task revision the commit produced in the commit
                // step itself, before this reply can be observed.
                match owner.commit(scope, call_id, batch).await? {
                    super::LiveHostCommit::Committed => {}
                    super::LiveHostCommit::PlanApproved(revision) => {
                        let (_, warnings) = message.text.split_once('\n').unwrap_or(("", ""));
                        message.text = if warnings.is_empty() {
                            format!("Approved revision {revision}. End this turn.")
                        } else {
                            format!("Approved revision {revision}. End this turn.\n{warnings}")
                        };
                    }
                    super::LiveHostCommit::PlanRejected(reason) => {
                        return Ok(ToolReply::failed(reason));
                    }
                }
            }
            Ok(message)
        }
        .boxed()
        .shared();
        HostCallPublication { result }
    }

    /// Execute once, publish stable batch identity, and await any required live owner commit.
    async fn execute_call(
        &self,
        call_id: forge_provider_api::control::ToolCallId,
        record: &HostCall,
        admitted: &mut AdmittedEffect<'_>,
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
        // cancellation, publishes no host effect. Its absence is certain, so it must not leave
        // the invocation's collection uncertain and fail the owner's observation.
        let outcome = match outcome {
            Ok(outcome) => outcome,
            Err(error) => {
                admitted.published = true;
                return Ok(refused_before_execution(&record.call.name, error));
            }
        };
        let mut completion = ProviderCompletion::default();
        let message = match &outcome.result {
            Ok(result) => {
                result.apply(&mut completion);
                ToolReply::succeeded(result.message.clone())
            }
            Err(error) => ToolReply::failed(crate::session::tools::control_tool_failure_text(
                &record.call.name,
                error,
                outcome.plan_document.as_ref(),
                self.filesystem_authoring,
            )),
        };
        let batch = self.completion.publish_batch(completion)?;
        let publication = self.publication(call_id, batch, message);
        *record.state.lock().map_err(|_| rejected())? =
            HostCallState::Published(publication.clone());
        record.changed.notify_waiters();
        admitted.published = true;
        publication.result.await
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
        self.dispatch_tool(scope, call, HostCallTransport::Direct, None)
            .await
    }

    async fn call_observed_child(
        &self,
        parent: &InvocationScope,
        child: &forge_provider_api::TurnAddress,
        call: ToolCall,
    ) -> Result<String, ProviderError> {
        self.call_observed_child_reply(parent, child, call)
            .await
            .map(|reply| reply.text)
    }

    async fn call_observed_child_reply(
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
        self.dispatch_tool(parent, call, HostCallTransport::Child, Some(child))
            .await
    }

    /// Gate the actual HTTP call under the invocation selected by the binding endpoint.
    async fn call_http_reply(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        self.dispatch_tool(scope, call, HostCallTransport::Http, None)
            .await
    }
}

impl HostInvocation {
    /// Correlate provider callbacks with replies without logging arguments or reply text.
    #[tracing::instrument(level = "trace", skip_all, fields(
        session_id = self.scope.owner().session_id().as_str(),
        provider = self.provider_id.as_str(),
        binding_id = self.binding.as_str(),
        exchange_id = scope.exchange_id.as_str(),
        turn_id = child.map_or(scope, |child| &child.scope).turn_id.as_str(),
        tool_id = call.id.as_str(),
        item_id = call.item_id.as_ref().map(|item| item.as_str()),
        method = call.name.as_str(),
    ))]
    async fn dispatch_tool(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
        transport: HostCallTransport,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        tracing::trace!(event_name = "adapter.tool.request", direction = "incoming");
        let started = std::time::Instant::now();
        let result = self.dispatch_call(scope, call, transport, child).await;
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
    async fn dispatch_call(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
        transport: HostCallTransport,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> Result<ToolReply, ProviderError> {
        if scope != &self.scope || !self.tools.contains(&call.name) {
            return Err(rejected());
        }
        let address = CallAddress {
            actor: child.map_or(scope, |child| &child.scope).clone(),
            id: call.id.clone(),
        };
        // A committed reply remains deliverable after its own effect retires task authority.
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
            Some(HostCallState::Published(publication)) => return publication.result.await,
            Some(HostCallState::Running) | None => {}
        }
        let mut admitted = match self.admit(scope) {
            Ok(admitted) => admitted,
            Err(ProviderError::Cancelled) => return Ok(cancelled_reply()),
            Err(error) => return Err(error),
        };
        // Replay, permission waits, and refusals cannot leave an unpublished effect.
        admitted.published = true;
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
                            .authorize_observed_child(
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
                running.admitted.published = forge_tools::is_read_only(&record.call.name)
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
                    let result = publication.result.await;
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
impl ProviderHostEffects for HostInvocation {
    async fn settle_foreground(
        &self,
        binding: &BindingId,
        scope: &InvocationScope,
    ) -> Result<(), HostEffectFailure> {
        if binding != &self.binding {
            return Err(HostEffectFailure::Retired);
        }
        self.settle(scope).await
    }
}

#[async_trait]
impl TurnControl for HostInvocation {
    async fn before_send(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        let mut admitted = self.admit(scope)?;
        admitted.published = true;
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
                                ProviderError::PreparationFailed(Box::new(ProviderError::from_failure(
                                    ProviderFailure::new(
                                        ProviderOperation::TurnStart,
                                        ProviderFailureKind::Timeout,
                                    ),
                                    Some("Workspace checkpoint timed out after 25 seconds. Your prompt was not sent, and Forge made no edits.".into()),
                                )))
                            }
                            crate::session::checkpoints::CheckpointGateError::Persistence
                            | crate::session::checkpoints::CheckpointGateError::OwnerEnded => rejected(),
                        }
                    }),
                    _ = changed => {}
                }
            }
        }
        Ok(())
    }

    async fn receive(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        if scope != &self.scope {
            return Err(rejected());
        }
        std::future::pending().await
    }

    async fn close(&self, scope: &InvocationScope) -> Result<(), ProviderError> {
        self.settle(scope).await.map_err(|_| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Unknown,
            ))
        })
    }

    async fn status(&self, scope: &InvocationScope) -> Result<HostTurnStatus, ProviderError> {
        if scope != &self.scope {
            return Err(rejected());
        }
        let preview = self.completion.preview()?;
        let completion = preview.completion.unwrap_or_default();
        let state = self.state.lock().map_err(|_| rejected())?;
        Ok(HostTurnStatus {
            replay_safe: super::retry::replay_safe(&completion),
            cancelled: matches!(state.admission, Admission::Cancelled),
            error: completion.control_error.map(|_| {
                ProviderError::from(ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ))
            }),
        })
    }
}

/// Reject callbacks without exposing host storage or provider implementation state.
fn rejected() -> ProviderError {
    ProviderError::from(ProviderFailure::new(
        ProviderOperation::TurnStart,
        ProviderFailureKind::Rejected,
    ))
}

fn cancelled_reply() -> ToolReply {
    ToolReply::failed("Tool call cancelled.")
}
