use crate::provider::ScopeOwner;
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

use crate::tools::{ControlToolExecutor, ControlToolInvocation, ControlTurnContext};

use super::{CompletionSlot, ProviderCompletion};

/// Retain host callback authority and effects for exactly one normalized invocation.
pub(crate) struct HostInvocation {
    provider_closed: Arc<std::sync::atomic::AtomicBool>,
    provider_id: ProviderId,
    binding: BindingId,
    scope: InvocationScope,
    submission_invocation: super::contract::SubmissionInvocation,
    executor: ControlToolExecutor,
    template: ControlTurnContext,
    observed_authority: Arc<super::bridge::ObservedPermissionAuthority>,
    observed_tools: tokio::sync::Mutex<
        std::collections::HashMap<forge_provider_api::TurnId, Arc<ObservedTools>>,
    >,
    permissions: Arc<crate::permissions::provider::ProviderPermissionContext>,
    directories: Mutex<Option<super::approval::DirectoryExecution>>,
    tools: std::collections::HashSet<String>,
    checkpoint: Option<crate::checkpoint::ToolGate>,
    completion: Arc<CompletionSlot>,
    endpoint: Arc<crate::tools::control_session::ControlSession>,
    binding_control: Option<Arc<crate::tools::control_session::BindingControl>>,
    endpoint_collected: tokio::sync::OnceCell<Result<(), HostEffectFailure>>,
    relay: tokio::sync::Mutex<HostEventRelay>,
    skills: Mutex<Option<crate::skill::SkillExecution>>,
    skill_observer: Option<Arc<dyn super::events::EventObserver>>,
    state: Mutex<InvocationState>,
    changed: Notify,
    live_host_effects: Option<super::LiveHostEffectSender>,
    calls: Mutex<std::collections::HashMap<forge_provider_api::control::ToolCallId, Arc<HostCall>>>,
}

/// Retain a native child's executor and physical receipts independently from its parent's settlement.
struct ObservedTools {
    scope: InvocationScope,
    template: ControlTurnContext,
    executor: ControlToolExecutor,
    completion: Arc<CompletionSlot>,
    sink: super::HarnessEventSink,
    calls: Mutex<std::collections::HashMap<forge_provider_api::control::ToolCallId, Arc<HostCall>>>,
}
impl ObservedTools {
    /// Replay the original response and physical receipts without repeating committed file writes.
    async fn call(&self, call: ToolCall) -> Result<ToolReply, ProviderError> {
        let (record, fresh) = {
            let mut calls = self.calls.lock().map_err(|_| rejected())?;
            if let Some(record) = calls.get(&call.id) {
                if !record.matches(&call, HostCallTransport::Direct) {
                    return Err(rejected());
                }
                (record.clone(), false)
            } else {
                let record = Arc::new(HostCall {
                    transport: HostCallTransport::Direct,
                    name: call.name,
                    arguments: call.arguments,
                    state: Mutex::new(HostCallState::Running),
                    changed: Notify::new(),
                });
                calls.insert(call.id.clone(), record.clone());
                (record, true)
            }
        };
        if fresh {
            let _running = RunningHostCall(record.clone());
            let invocation = ControlToolInvocation {
                call_id: Some(call.id),
                task_permit: None,
                name: record.name.clone(),
                arguments: Arc::clone(&record.arguments),
            };
            let result = match self.executor.execute(invocation).await {
                Ok(outcome) => match outcome.result {
                    Ok(result) => Ok(ToolReply::succeeded(result.message)),
                    Err(error) => Ok(ToolReply::failed(crate::tools::control_tool_failure_text(
                        &record.name,
                        &error,
                        outcome.plan_document.as_ref(),
                        None,
                    ))),
                },
                Err(error) => refused_before_execution(&record.name, error),
            };
            *record.state.lock().map_err(|_| rejected())? = HostCallState::Complete(result);
            record.changed.notify_waiters();
        }
        loop {
            let changed = record.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            let state = record.state.lock().map_err(|_| rejected())?.clone();
            match state {
                HostCallState::Running => changed.await,
                HostCallState::Complete(result) => {
                    for change in self.completion.collected_file_changes() {
                        self.sink.send_host_file_change(change)?;
                    }
                    return result;
                }
                HostCallState::Published(_) => return Err(rejected()),
            }
        }
    }
}

/// Answer a call that the host refused before it produced any effect.
///
/// A cancelled turn stays a cancellation. Any other admission failure, such as a task that
/// changed or stopped during the call, returns its reason to the model as a failed call, so the
/// provider and the timeline show why instead of a bare failure or a success.
fn refused_before_execution(name: &str, error: anyhow::Error) -> Result<ToolReply, ProviderError> {
    if error.is::<crate::broker::TurnCancelled>() {
        return Err(ProviderError::Cancelled);
    }
    Ok(ToolReply::failed(crate::tools::control_tool_failure_text(
        name,
        &crate::tools::ToolError::Operation(error.into()),
        None,
        None,
    )))
}

struct HostCall {
    transport: HostCallTransport,
    name: String,
    arguments: Arc<serde_json::Value>,
    state: Mutex<HostCallState>,
    changed: Notify,
}

impl HostCall {
    /// Bind a replay to the same transport, tool name, and arguments.
    fn matches(&self, call: &ToolCall, transport: HostCallTransport) -> bool {
        self.transport == transport
            && self.name == call.name
            && self.arguments == call.arguments
    }
}

/// Distinguish native callbacks from HTTP calls that require host authorization.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HostCallTransport {
    Direct,
    Http,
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

struct RunningHostCall(Arc<HostCall>);

impl Drop for RunningHostCall {
    /// Preserve ambiguity if a callback disappears before publishing a replayable batch.
    fn drop(&mut self) {
        let mut state = self
            .0
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if matches!(*state, HostCallState::Running) {
            *state = HostCallState::Complete(Err(ProviderError::DeliveryUncertain));
        }
        self.0.changed.notify_waiters();
    }
}

/// Own the callback transports and policy leases retained by one invocation.
pub(crate) struct HostInvocationResources {
    pub(crate) observed_authority: Arc<super::bridge::ObservedPermissionAuthority>,
    pub(crate) provider_closed: Arc<std::sync::atomic::AtomicBool>,
    pub(crate) provider_id: ProviderId,
    pub(crate) permissions: Arc<crate::permissions::provider::ProviderPermissionContext>,
    pub(crate) directories: Option<super::approval::DirectoryExecution>,
    pub(crate) endpoint: Arc<crate::tools::control_session::ControlSession>,
    pub(crate) binding_control: Option<Arc<crate::tools::control_session::BindingControl>>,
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
            let forward = |event: super::session_execution::OwnerObservation| {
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
            observed_authority,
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
        Self {
            provider_closed,
            provider_id,
            binding,
            scope,
            submission_invocation: request.submission_invocation(),
            template: context.clone(),
            observed_authority,
            observed_tools: Default::default(),
            executor: ControlToolExecutor::new(context),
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

    /// Retain host replay risk for this original delegation subtree without absorbing child results.
    pub(crate) fn mark_descendant_work(
        &self,
        parent: &InvocationScope,
    ) -> Result<(), ProviderError> {
        if self.observed_authority.owns_parent(parent) {
            self.completion.record_descendant_work()?;
        }
        Ok(())
    }
    /// Retire only independently owned child executors at their actual native lifecycle boundary.
    pub(crate) async fn retire_observed(
        &self,
        thread: Option<&forge_provider_api::ThreadId>,
        turn: Option<&forge_provider_api::TurnId>,
    ) -> Result<(), ProviderError> {
        let children = self.observed_tools.lock().await;
        for (id, child) in children.iter() {
            if turn.is_some_and(|turn| turn != id)
                || thread.is_some_and(|thread| thread != &child.scope.owner().thread_id())
            {
                continue;
            }
            child.executor.cancel();
            for change in child.completion.collected_file_changes() {
                child.sink.send_host_file_change(change)?;
            }
        }
        Ok(())
    }
    /// Collect every independently retained child callback after binding fencing wakes pending proof admission.
    pub(crate) async fn collect_observed(&self) -> Result<(), ProviderError> {
        let children = self
            .observed_tools
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        let mut mutation_failed = false;
        for child in children {
            child.executor.close().await;
            mutation_failed |= child.executor.mutation_failed();
            for change in child.completion.collected_file_changes() {
                child.sink.send_host_file_change(change)?;
            }
        }
        if mutation_failed {
            return Err(ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Runtime,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            )
            .into());
        }
        Ok(())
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
        if self.executor.mutation_failed() || self.endpoint.mutation_failed() {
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
        message: ToolReply,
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
                    ProviderError::Failure(ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Rejected,
                    ))
                })?;
                // The owner adopts any task revision the commit produced in the commit
                // step itself, before this reply can be observed.
                match owner.commit(scope, call_id, batch).await? {
                    super::LiveHostCommit::Committed => {}
                    super::LiveHostCommit::ResolutionTimedOut => {
                        return Ok(ToolReply::failed(
                            crate::plan::resolution_deadline::ResolutionTimeout.to_string(),
                        ));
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
    ) -> Result<ToolReply, ProviderError> {
        let invocation = ControlToolInvocation {
            call_id: Some(call_id.clone()),
            task_permit: None,
            name: record.name.clone(),
            arguments: Arc::clone(&record.arguments),
        };
        let outcome = self.executor.execute(invocation).await;
        // A call that fails before producing its batch, such as a question wait retired by
        // cancellation, publishes no host effect. Its absence is certain, so it must not leave
        // the invocation's collection uncertain and fail the owner's observation.
        if outcome.is_err() {
            admitted.published = true;
        }
        let outcome = match outcome {
            Ok(outcome) => outcome,
            Err(error) => return refused_before_execution(&record.name, error),
        };
        let mut completion = ProviderCompletion::default();
        let message = match &outcome.result {
            Ok(result) => {
                if let Some(effect) = &result.invocation {
                    crate::tools::apply_invocation(effect, &mut completion).map_err(|_| {
                        ProviderError::Failure(ProviderFailure::new(
                            ProviderOperation::TurnStart,
                            ProviderFailureKind::Rejected,
                        ))
                    })?;
                }
                ToolReply::succeeded(result.message.clone())
            }
            Err(error) => ToolReply::failed(crate::tools::control_tool_failure_text(
                &record.name,
                error,
                outcome.plan_document.as_ref(),
                self.template
                    .plan_authoring
                    .as_ref()
                    .map(|authoring| authoring.directory())
                    .as_deref(),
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
        crate::tools::unavailable_tool_reason(name)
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

    async fn call(&self, scope: &InvocationScope, call: ToolCall) -> Result<String, ProviderError> {
        self.call_reply(scope, call).await.map(|reply| reply.text)
    }

    /// Execute only a positively registered native child's independently forked host context.
    async fn call_observed_child_reply(
        &self,
        parent: &InvocationScope,
        child: &forge_provider_api::TurnAddress,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        if self
            .provider_closed
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(ProviderError::Cancelled);
        }
        if !self.tools.contains(&call.name) {
            return Err(rejected());
        }
        let (proof, sink) = self.observed_authority.resolve(parent, child).await?;
        self.mark_descendant_work(parent)?;
        let tools = {
            let mut children = self.observed_tools.lock().await;
            for ancestor in self.observed_authority.ancestry(&proof)? {
                let scope = ancestor.turn().ok_or_else(rejected)?;
                let id = scope.turn_id().map_err(|_| rejected())?;
                if children.contains_key(&id) {
                    continue;
                }
                let template = if ancestor.parent() == &self.scope {
                    self.template.clone()
                } else {
                    children
                        .values()
                        .find(|tools| &tools.scope == ancestor.parent())
                        .ok_or_else(rejected)?
                        .template
                        .clone()
                };
                let sink = if scope == &child.scope {
                    sink.clone()
                } else {
                    self.observed_authority.tool_sink(&ancestor)?
                };
                let context = template.fork_observed(&ancestor, sink.clone())?;
                children.insert(
                    id,
                    Arc::new(ObservedTools {
                        scope: scope.clone(),
                        completion: context.provider_completion.clone(),
                        template: context.clone(),
                        executor: ControlToolExecutor::new(context),
                        sink,
                        calls: Default::default(),
                    }),
                );
            }
            children.get(&child.turn_id).cloned().ok_or_else(rejected)?
        };
        tools.call(call).await
    }

    /// Execute one call and report whether Harness refused it, with the refusal's reason.
    async fn call_reply(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        self.dispatch_tool(scope, call, HostCallTransport::Direct)
            .await
    }

    /// Gate the actual HTTP call under the invocation selected by the binding endpoint.
    async fn call_http_reply(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
    ) -> Result<ToolReply, ProviderError> {
        self.dispatch_tool(scope, call, HostCallTransport::Http)
            .await
    }
}

impl HostInvocation {
    /// Execute one admitted call, sharing its decision and result with duplicate deliveries.
    async fn dispatch_tool(
        &self,
        scope: &InvocationScope,
        call: ToolCall,
        transport: HostCallTransport,
    ) -> Result<ToolReply, ProviderError> {
        if scope != &self.scope || !self.tools.contains(&call.name) {
            return Err(rejected());
        }
        // A committed reply remains deliverable after its own effect retires task authority.
        let retained = {
            let calls = self.calls.lock().map_err(|_| rejected())?;
            calls
                .get(&call.id)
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
        let mut admitted = self.admit(scope)?;
        // Replay, permission waits, and refusals cannot leave an unpublished effect.
        admitted.published = true;
        let (record, fresh) = {
            let mut calls = self.calls.lock().map_err(|_| rejected())?;
            if let Some(record) = calls.get(&call.id) {
                if !record.matches(&call, transport) {
                    return Err(rejected());
                }
                (record.clone(), false)
            } else {
                let record = Arc::new(HostCall {
                    transport,
                    name: call.name,
                    arguments: call.arguments,
                    state: Mutex::new(HostCallState::Running),
                    changed: Notify::new(),
                });
                calls.insert(call.id.clone(), record.clone());
                (record, true)
            }
        };
        if fresh {
            let _running = RunningHostCall(record.clone());
            let result = async {
                if transport == HostCallTransport::Http
                    && let Some(denial) = self.authorize_http_tool(scope, &record.name).await?
                {
                    return Ok(denial);
                }
                // The exchange owner records and retires questions independently of their native reply.
                admitted.published = record.name == "question_ask";
                self.execute_call(call.id, &record, &mut admitted).await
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
        self.permissions.before_tool(scope).await?;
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
            PermissionResponse::Cancelled => Err(ProviderError::Cancelled),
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
            let started = std::time::Instant::now();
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
                        tracing::warn!(target: "forge::provider", event_name = "provider.checkpoint_wait_failed",
                            session_id = scope.thread_id.host_parts().ok().map(|(session, _)| session),
                            exchange_id = scope.exchange_id.as_str(), turn_id = scope.turn_id.as_str(),
                            stage = "checkpoint_wait", kind = ?cause,
                            elapsed_ms = u64::try_from(started.elapsed().as_millis()).unwrap_or(u64::MAX));
                        match cause {
                            crate::checkpoint::CheckpointGateError::TimedOut => {
                                ProviderError::PreparationFailed(Box::new(ProviderError::Explained {
                                    cause: Box::new(ProviderFailure::new(
                                        ProviderOperation::TurnStart,
                                        ProviderFailureKind::Timeout,
                                    ).into()),
                                    explanation: forge_provider_api::SanitizedMessage::new(
                                        "Workspace checkpoint timed out after 25 seconds. Your prompt was not sent, and Forge made no edits.",
                                    ).expect("static checkpoint diagnostic is nonempty"),
                                }))
                            }
                            crate::checkpoint::CheckpointGateError::Persistence
                            | crate::checkpoint::CheckpointGateError::OwnerEnded => rejected(),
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
            ProviderError::Failure(ProviderFailure::new(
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
                ProviderError::Failure(ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ))
            }),
        })
    }
}

/// Reject callbacks without exposing host storage or provider implementation state.
fn rejected() -> ProviderError {
    ProviderError::Failure(ProviderFailure::new(
        ProviderOperation::TurnStart,
        ProviderFailureKind::Rejected,
    ))
}
