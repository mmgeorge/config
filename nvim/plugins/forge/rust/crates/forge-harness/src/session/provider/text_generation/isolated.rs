//! Compose temporary text work from the ordinary provider lifecycle.
use crate::session::provider::ScopeOwner;

use crate::session::provider::operation::OperationControl;
use forge_provider_api::{
    self as api, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
};
use futures_util::{
    FutureExt,
    future::{BoxFuture, Shared},
};
use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
};

use tokio::sync::oneshot;

type Collection = Shared<BoxFuture<'static, Result<(), ProviderError>>>;

enum ReceiptObservation {
    Sending {
        _token: Option<api::RecoveryToken>,
    },
    Accepted {
        _receipt: Option<api::RecoveryToken>,
    },
    Rejected {
        _reason: ProviderError,
    },
    Failed {
        _reason: ProviderError,
    },
}

/// Retain temporary generation and cleanup after individual result waiters disappear.
#[derive(Default)]
pub(crate) struct TextGenerationJobs {
    state: Mutex<JobState>,
}

/// Hold sole input admission while a retained worker prepares a temporary conversation.
pub(crate) struct PreparedGeneration {
    input: Option<oneshot::Sender<GenerationInput>>,
    result: Option<oneshot::Receiver<Result<String, ProviderError>>>,
    cancellation: api::OperationCancellationSource,
}

struct GenerationInput {
    text: String,
    cancellation: Option<tokio_util::sync::CancellationToken>,
}

impl PreparedGeneration {
    /// Transfer the sole input and await its result.
    pub(crate) async fn submit(
        mut self,
        input: String,
        cancellation: Option<tokio_util::sync::CancellationToken>,
    ) -> Result<String, ProviderError> {
        if cancellation
            .as_ref()
            .is_some_and(|token| token.is_cancelled())
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Cancelled,
            ));
        }
        let _ = self
            .input
            .take()
            .expect("sole generation input")
            .send(GenerationInput {
                text: input,
                cancellation: cancellation.clone(),
            });
        let mut result = self.result.take().expect("sole generation result");
        let result = if let Some(cancellation) = cancellation {
            tokio::select! {
                biased;
                _ = cancellation.cancelled() => {
                    self.cancellation.cancel();
                    result.await
                }
                result = &mut result => result,
            }
        } else {
            result.await
        };
        result.map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?
    }
}

impl Drop for PreparedGeneration {
    fn drop(&mut self) {
        if self.input.is_some() {
            self.cancellation.cancel();
        }
    }
}

impl TextGenerationJobs {
    /// Admit isolated work and await its result without transferring collection ownership.
    pub(crate) async fn generate(
        &self,
        provider: api::registry::ProviderLease,
        access: api::access::AccessPolicy,
        mut request: api::TextGenerationRequest,
        request_cancellation: Option<tokio_util::sync::CancellationToken>,
    ) -> Result<String, ProviderError> {
        if request_cancellation
            .as_ref()
            .is_some_and(|token| token.is_cancelled())
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Cancelled,
            ));
        }
        let input = std::mem::take(&mut request.input);
        self.prepare(provider, access, request, request_cancellation.is_some())?
            .submit(input, request_cancellation)
            .await
    }

    /// Start opening and validating a temporary conversation without dispatching input.
    pub(crate) fn prepare(
        &self,
        provider: api::registry::ProviderLease,
        access: api::access::AccessPolicy,
        request: api::TextGenerationRequest,
        early_delivery: bool,
    ) -> Result<PreparedGeneration, ProviderError> {
        let (send, result) = oneshot::channel();
        let (input, turn) = oneshot::channel();
        let (cancellation, observer) = api::OperationCancellation::channel();
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if state.closed {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ));
        }
        state
            .jobs
            .retain(|job| !matches!(job.collection.clone().now_or_never(), Some(Ok(()))));
        let worker = tokio::spawn(async move {
            let mut send = Some(send);
            let mut operations = api::provider::TemporaryGenerationOperations::default();
            let result = generate(
                &provider,
                access,
                request,
                observer,
                &mut operations,
                turn,
                |text| {
                    if early_delivery && let Some(send) = send.take() {
                        let _ = send.send(Ok(text.to_owned()));
                    }
                },
            )
            .await;
            let cleanup = release_generation(&provider, operations).await;
            if let Some(send) = send {
                let result = match (result, &cleanup) {
                    (result, Ok(())) => result,
                    (Ok(_), Err(error)) => Err(error.clone()),
                    (Err(primary), Err(error)) => Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: vec![error.clone()],
                    }),
                };
                let _ = send.send(result);
            }
            cleanup
        });
        let collection = async move {
            worker
                .await
                .map_err(|_| failure(ProviderOperation::Shutdown, ProviderFailureKind::Runtime))?
        }
        .boxed()
        .shared();
        state.jobs.push(UtilityJob {
            collection,
            cancellation: cancellation.clone(),
        });
        Ok(PreparedGeneration {
            input: Some(input),
            result: Some(result),
            cancellation,
        })
    }

    /// Close utility admission and join every retained worker without holding its state lock.
    pub(crate) async fn shutdown(&self) -> Result<(), ProviderError> {
        let jobs = {
            let mut state = self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.closed = true;
            state.jobs.clone()
        };
        for job in &jobs {
            job.cancellation.cancel();
        }
        let mut first = None;
        for job in jobs {
            if let Err(error) = job.collection.await {
                first.get_or_insert(error);
            }
        }
        first.map_or(Ok(()), Err)
    }
}

#[derive(Default)]
struct JobState {
    closed: bool,
    jobs: Vec<UtilityJob>,
}

/// Retain collection and explicit shutdown authority independently of result waiters.
#[derive(Clone)]
struct UtilityJob {
    collection: Collection,
    cancellation: api::OperationCancellationSource,
}

/// Keep receipt evidence in temporary host storage independent of interactive journals.
struct TemporaryReceipt {
    id: api::SubmissionId,
    attempt: api::DeliveryAttemptId,
    observations: Mutex<Vec<ReceiptObservation>>,
}

#[async_trait::async_trait]
impl api::submission::InputReceipt for TemporaryReceipt {
    /// Get the isolated invocation's journal identity.
    fn id(&self) -> &api::SubmissionId {
        &self.id
    }
    /// Get this send attempt independently of the logical input identity.
    fn attempt_id(&self) -> Result<api::DeliveryAttemptId, ProviderError> {
        Ok(self.attempt.clone())
    }
    /// Retain opaque sending evidence before native dispatch.
    async fn record_sending(
        self: Arc<Self>,
        token: Option<api::RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.observations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(ReceiptObservation::Sending { _token: token });
        Ok(())
    }
    /// Retain native acceptance without replacing earlier evidence.
    async fn record_accepted(
        self: Arc<Self>,
        receipt: Option<api::RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.observations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(ReceiptObservation::Accepted { _receipt: receipt });
        Ok(())
    }
    /// Retain positive native rejection without authorizing an automatic resend.
    async fn record_rejected(self: Arc<Self>, reason: ProviderError) -> Result<(), ProviderError> {
        self.observations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(ReceiptObservation::Rejected { _reason: reason });
        Ok(())
    }
    /// Retain an uncertain failure separately from delivery evidence.
    async fn record_failure(self: Arc<Self>, reason: ProviderError) -> Result<(), ProviderError> {
        self.observations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(ReceiptObservation::Failed { _reason: reason });
        Ok(())
    }
}

/// Reject every tool and permission callback for the isolated invocation.
struct IsolatedCallbacks;

#[async_trait::async_trait]
impl api::permissions::ProviderPermissions for IsolatedCallbacks {
    /// Reject permissions immediately without opening a user prompt.
    async fn authorize(
        &self,
        _: &api::InvocationScope,
        _: api::permissions::PermissionRequest,
    ) -> api::permissions::PermissionResponse {
        api::permissions::PermissionResponse::Deny { reason: None }
    }
    /// Reject native permission requests independently of supported tool suppression.
    async fn before_tool(&self, _: &api::InvocationScope) -> Result<(), ProviderError> {
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Policy,
        ))
    }
}

#[async_trait::async_trait]
impl api::control::ProviderTools for IsolatedCallbacks {
    /// Reject callbacks without giving utility work access to host tools.
    async fn call(
        &self,
        _: &api::InvocationScope,
        _: api::control::ToolCall,
    ) -> Result<String, ProviderError> {
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Policy,
        ))
    }
}

#[async_trait::async_trait]
impl api::turn_control::TurnControl for IsolatedCallbacks {
    /// Permit only the single explicit utility input.
    async fn before_send(&self, _: &api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    /// Observe native updates without granting host workflow authority.
    async fn receive(&self, _: &api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    /// Finish the utility callback boundary.
    async fn close(&self, _: &api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    /// Exclude retries, goals, and control handoffs from isolated work.
    async fn status(
        &self,
        _: &api::InvocationScope,
    ) -> Result<api::turn_control::HostTurnStatus, ProviderError> {
        Ok(api::turn_control::HostTurnStatus {
            replay_safe: false,
            cancelled: false,
            error: None,
        })
    }
}

#[async_trait::async_trait]
impl api::ProviderHostEffects for IsolatedCallbacks {
    /// Settle an invocation which cannot admit host effects.
    async fn settle_foreground(
        &self,
        _: &api::BindingId,
        _: &api::InvocationScope,
    ) -> Result<(), api::HostEffectFailure> {
        Ok(())
    }
}

/// Wait for retained opening and cancellation work before escalating a failed release.
async fn release_generation(
    instance: &api::registry::ProviderLease,
    operations: api::provider::TemporaryGenerationOperations,
) -> Result<(), ProviderError> {
    if instance.invalidated() {
        return instance.confirm_recovery().await;
    }
    let release = instance.adapter().release_temporary_generation(operations);
    let primary = match tokio::time::timeout(std::time::Duration::from_secs(10), release).await {
        Ok(Ok(())) => return Ok(()),
        Ok(Err(error)) => error,
        Err(_) => failure(ProviderOperation::ThreadClose, ProviderFailureKind::Timeout),
    };
    shutdown_after_cleanup_failure(instance, primary).await
}

async fn shutdown_after_cleanup_failure(
    instance: &api::registry::ProviderLease,
    primary: ProviderError,
) -> Result<(), ProviderError> {
    match crate::session::provider::bridge::recovery::shutdown_instance(instance).await {
        Ok(()) => {
            tracing::warn!(error = %primary, "collected temporary generation through provider shutdown");
            Ok(())
        }
        Err(secondary) => Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        }),
    }
}

/// Open temporary history, collect normalized final text, validate it, and always close.
async fn generate(
    instance: &api::registry::ProviderLease,
    access: api::access::AccessPolicy,
    request: api::TextGenerationRequest,
    cancellation: api::OperationCancellation,
    operations: &mut api::provider::TemporaryGenerationOperations,
    input: oneshot::Receiver<GenerationInput>,
    deliver: impl FnOnce(&str) + Send,
) -> Result<String, ProviderError> {
    if cancellation.is_cancelled() {
        return Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Cancelled,
        ));
    }
    let model = api::ModelSelection {
        model: (request.model != "default").then_some(request.model),
        reasoning: request.reasoning,
        context_window: None,
        service_tier: request.service_tier,
    };
    let owner =
        crate::session::provider::ThreadOwner::root(format!("utility-{}", uuid::Uuid::new_v4()));
    let scope = api::InvocationScope::new(owner.clone(), uuid::Uuid::new_v4().to_string());
    let open_operation = OperationControl::fresh(ProviderOperation::ThreadOpen)?;
    operations.open = Some(open_operation.context().id().clone());
    let provider = instance.admit(ProviderOperation::ThreadOpen, None)?;
    let opened = observe_operation(
        &open_operation,
        &cancellation,
        api::ProviderPhase::TransportSetup,
        api::FailureDisposition::Uncertain,
        provider.thread_open(
            open_operation.context(),
            api::SessionRequest {
                thread_id: owner.thread_id(),
                mode: api::SessionMode::Background,
                workspace: request.workspace,
                history: api::SessionHistory::Temporary,
                configuration: api::SessionConfiguration {
                    model: api::ModelSelection {
                        reasoning: match &model.reasoning {
                            api::ReasoningSelection::Lowest => api::ReasoningSelection::Default,
                            reasoning => reasoning.clone(),
                        },
                        ..model.clone()
                    },
                    access: access.clone(),
                    approval: api::approval::ApprovalMode::Deny,
                    resources: Default::default(),
                },
                resource_lease: None,
                tools: Vec::new(),
                tool_endpoint: None,
                system_instructions: request.instructions,
            },
        ),
    )
    .await;
    let opened = opened?;

    let binding = opened.binding.id;
    if !instance.claim(&binding) {
        let conflict = ProviderError::Execution(api::ExecutionFault::ownership_conflict());
        shutdown_after_cleanup_failure(instance, conflict.clone()).await?;
        return Err(conflict);
    }
    operations.binding = Some(binding.clone());
    let mut events = opened.events;
    let result = async {
        let catalog_operation = OperationControl::fresh(ProviderOperation::ModelList)?;
        operations.models = Some(catalog_operation.context().id().clone());
        let model = resolve_model(
            instance.admit(ProviderOperation::ModelList, Some(&binding))?,
            &catalog_operation,
            &cancellation,
            &binding,
            model,
        )
        .await?;
        let input = wait_for_input(input, &cancellation, &binding, &mut events).await?;
        let submit_operation = OperationControl::fresh(ProviderOperation::TurnStart)?;
        operations.submit = Some(submit_operation.context().id().clone());
        let work = observe_operation(
            &submit_operation,
            &cancellation,
            api::ProviderPhase::Observation,
            api::FailureDisposition::Uncertain,
            invoke(
                instance.session(&binding),
                &submit_operation,
                &binding,
                &mut events,
                scope,
                api::InvocationConfiguration {
                    agent_overrides: Default::default(),
                    model,
                    access,
                    approval: api::approval::ApprovalMode::Deny,
                },
                input.text,
                request.validator.as_ref(),
            ),
        );
        let result = if let Some(cancelled) = input.cancellation {
            tokio::pin!(work);
            tokio::select! {
                biased;
                _ = cancelled.cancelled() => {
                    submit_operation.cancel();
                    work.await
                }
                result = &mut work => result,
            }
        } else {
            work.await
        };
        if result.is_err() {
            submit_operation.cancel();
        }
        result
    }
    .await;
    if let Ok(text) = &result {
        deliver(text);
    }

    // The retained worker collects the binding even when its spare is dropped unused.
    let close_operation = OperationControl::fresh(ProviderOperation::ThreadClose)?;
    operations.close = Some(close_operation.context().id().clone());
    let closed = match close(instance.session(&binding), &close_operation, &mut events).await {
        Ok(()) => {
            instance.session(&binding).retire();
            Ok(())
        }
        Err(primary) => shutdown_after_cleanup_failure(instance, primary).await,
    };
    match (result, closed) {
        (Ok(text), Ok(())) => Ok(text),
        (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        }),
        (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
    }
}

async fn wait_for_input(
    mut input: oneshot::Receiver<GenerationInput>,
    cancellation: &api::OperationCancellation,
    binding: &api::BindingId,
    events: &mut api::ProviderEventStream,
) -> Result<GenerationInput, ProviderError> {
    loop {
        let envelope = tokio::select! {
            biased;
            _ = cancellation.cancelled() => return Err(ProviderError::Cancelled),
            input = &mut input => return input.map_err(|_| ProviderError::Cancelled),
            event = events.recv() => event?,
        };
        let Some(envelope) = envelope else {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Transport,
            ));
        };
        if &envelope.binding_id != binding {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        match envelope.event {
            api::ProviderEvent::Provider {
                event: api::ProviderConnectionEvent::Unavailable(unavailable),
            } => {
                return Err(ProviderError::from_failure(
                    unavailable.failure,
                    Some(unavailable.message.as_str().to_owned()),
                ));
            }
            api::ProviderEvent::Thread {
                event: api::ThreadEvent::Error { error, message },
                ..
            } => return Err(ProviderError::from_failure(error, message)),
            api::ProviderEvent::Turn { .. }
            | api::ProviderEvent::Item { .. }
            | api::ProviderEvent::Agent { .. } => {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                ));
            }
            api::ProviderEvent::Provider { .. } | api::ProviderEvent::Thread { .. } => {}
        }
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "the invocation borrows its active operation, event stream, and validator independently"
)]
async fn invoke(
    session: api::registry::ProviderSession,
    operation: &OperationControl,
    binding: &api::BindingId,
    events: &mut api::events::ProviderEventStream,
    scope: api::InvocationScope,
    configuration: api::InvocationConfiguration,
    input: String,
    validator: &dyn api::TextValidator,
) -> Result<String, ProviderError> {
    let submission_id = api::SubmissionId::try_from(uuid::Uuid::new_v4().to_string())
        .expect("a UUID is a nonempty submission identity");
    let attempt_id = api::DeliveryAttemptId::new(uuid::Uuid::new_v4().to_string())
        .expect("a UUID is a nonempty attempt identity");
    let receipt = Arc::new(TemporaryReceipt {
        id: submission_id.clone(),
        attempt: attempt_id.clone(),
        observations: Default::default(),
    });
    let (dispatch, _) = api::submission::DispatchReporter::channel(
        binding.clone(),
        scope.clone(),
        submission_id.clone(),
        attempt_id.clone(),
    );
    let callbacks = Arc::new(IsolatedCallbacks);
    let prompt = api::PromptRequest {
        thread_id: (scope.clone()).owner().thread_id(),
        turn_id: (scope.clone())
            .turn_id()
            .expect("admitted scope has a nonempty host turn identity"),

        scope: scope.clone(),
        execution: api::ExecutionMode::Default,
        configuration,
        tools: Vec::new(),
        tool_endpoint: None,
        resource_lease: None,
        submission_id: submission_id.clone(),
        attempt_id: attempt_id.clone(),
        // Isolated generation is outside the `<forge>` protocol: its input is plain text.
        input: api::forge::TurnInput::new(api::forge::TurnKind::Background {
            input: api::PromptInput::Text(input),
        }),
        dispatch,
        recovered_inputs: Vec::new(),
        context: Default::default(),
        attachments: Default::default(),
        receipt,
        permissions: callbacks.clone(),
        provider_tools: callbacks.clone(),
        turn_control: callbacks.clone(),
        host_effects: callbacks,
    };
    let (accepted, text) = tokio::try_join!(
        session.turn_start(operation.context(), prompt),
        collect(events, binding, &scope, &submission_id, &attempt_id)
    )?;
    if accepted.submission_id != submission_id {
        return Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Protocol,
        ));
    }
    validator.validate(&text)
}

/// Resolve isolated generation against the catalog of the session that will run the turn.
async fn resolve_model(
    provider: &dyn api::provider::Provider,
    catalog_operation: &OperationControl,
    cancellation: &api::OperationCancellation,
    binding: &api::BindingId,
    requested: api::ModelSelection,
) -> Result<api::ModelSelection, ProviderError> {
    let models = observe_operation(
        catalog_operation,
        cancellation,
        api::ProviderPhase::Observation,
        api::FailureDisposition::Unchanged,
        provider.model_list(
            catalog_operation.context(),
            api::catalog::QueryContext::Binding(binding.clone()),
        ),
    )
    .await?;
    let selected =
        api::ProviderModel::resolve_model(&models, requested.model.as_deref().unwrap_or("default"))
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
    requested
        .service_tier
        .validate_model(selected)
        .map_err(|_| {
            forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::ServiceTier,
            )
        })?;
    let reasoning = match requested.reasoning {
        api::ReasoningSelection::Default => selected
            .default_effort()
            .map_or(api::ReasoningSelection::Default, |level| {
                api::ReasoningSelection::Level(level.to_owned())
            }),
        api::ReasoningSelection::Lowest => api::generation::lowest_effort(selected)?.map_or(
            api::ReasoningSelection::Default,
            api::ReasoningSelection::Level,
        ),
        api::ReasoningSelection::Level(level) => {
            if !selected.reasoning.contains(&level) {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            api::ReasoningSelection::Level(level)
        }
    };
    Ok(api::ModelSelection {
        model: Some(selected.id.clone()),
        reasoning,
        context_window: None,
        service_tier: requested.service_tier,
    })
}

/// Observe the operation policy and explicit utility shutdown without imposing a generation deadline.
async fn observe_operation<T>(
    control: &OperationControl,
    cancellation: &api::OperationCancellation,
    phase: api::ProviderPhase,
    disposition: api::FailureDisposition,
    work: impl std::future::Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    let context = control.context();
    tokio::select! {
        result = work => result,
        _ = cancellation.cancelled() => {
            control.cancel();
            Err(api::OperationInterruption::Cancelled.failure(control.operation(), phase, disposition))
        }
        interruption = context.interrupted() => {
            control.cancel();
            Err(interruption.failure(control.operation(), phase, disposition))
        }
    }
}

/// Drain the sole stream through collection so cancellation cannot block native publishers.
async fn close(
    session: api::registry::ProviderSession,
    control: &OperationControl,
    events: &mut api::ProviderEventStream,
) -> Result<(), ProviderError> {
    let context = control.context();
    let collection = session.thread_close(context.clone());
    tokio::pin!(collection);
    let mut stream_open = true;
    loop {
        tokio::select! {
            result = &mut collection => return result,
            interruption = context.interrupted() => {
                control.cancel();
                return Err(interruption.failure(ProviderOperation::ThreadClose, api::ProviderPhase::Close, api::FailureDisposition::Invalidated));
            }
            event = events.recv(), if stream_open => {
                match event {
                    Ok(Some(_)) => {},
                    Ok(None) | Err(_) => stream_open = false,
                }
            }
        }
    }
}

/// Preserve message item kind while selecting only explicit final-answer prose.
enum IsolatedMessage {
    Agent {
        classification: api::MessageClassification,
        text: String,
    },
    Other,
}

/// Collect explicit response items through the authoritative provider-collection boundary.
async fn collect(
    events: &mut api::ProviderEventStream,
    binding: &api::BindingId,
    scope: &api::InvocationScope,
    submission: &api::SubmissionId,
    attempt: &api::DeliveryAttemptId,
) -> Result<String, ProviderError> {
    let mut thread_errors = Vec::new();
    let mut messages = HashMap::<api::ItemId, IsolatedMessage>::new();
    let mut order = Vec::new();
    let thread_id = scope.owner().thread_id();
    let turn_id = scope.turn_id().map_err(|_| {
        failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::WrongInvocation,
        )
    })?;
    let mut sequence = api::EventSequence::default();
    while let Some(envelope) = events.recv().await? {
        if &envelope.binding_id != binding || envelope.sequence <= sequence {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            ));
        }
        sequence = envelope.sequence;
        match envelope.event {
            api::ProviderEvent::Provider { event } => match event {
                api::ProviderConnectionEvent::Unavailable(unavailable) => {
                    return Err(ProviderError::from_failure(
                        unavailable.failure,
                        Some(unavailable.message.as_str().to_owned()),
                    ));
                }
                api::ProviderConnectionEvent::CapabilitiesChanged(_)
                | api::ProviderConnectionEvent::Warning(_) => {}
            },
            api::ProviderEvent::Thread {
                thread_id: observed_thread,
                event,
            } => {
                if observed_thread != thread_id {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                match event {
                    api::ThreadEvent::Error { error, message } => {
                        thread_errors.push(ProviderError::from_failure(error, message))
                    }
                    api::ThreadEvent::IdentityResolved(_)
                    | api::ThreadEvent::ContextUsage(_)
                    | api::ThreadEvent::TerminalsUpdated(_)
                    | api::ThreadEvent::CompactionUpdated { .. } => {}
                }
            }
            api::ProviderEvent::Turn {
                thread_id: observed_thread,
                turn_id: observed_turn,
                event,
            } => {
                if observed_thread != thread_id || observed_turn != turn_id {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                match event {
                    api::TurnEvent::Completed(completed) => {
                        let result = completed.result();
                        if !result.covered_inputs().iter().any(|input| {
                            input.submission_id() == submission && input.attempt_id() == attempt
                        }) {
                            return Err(failure(
                                ProviderOperation::TurnStart,
                                ProviderFailureKind::Protocol,
                            ));
                        }
                        match result.outcome() {
                            api::turn::TurnOutcome::Completed {
                                stop_reason: api::turn::TurnCompletionReason::Normal,
                            } => {}
                            api::turn::TurnOutcome::Completed {
                                stop_reason:
                                    api::turn::TurnCompletionReason::TokenLimit
                                    | api::turn::TurnCompletionReason::RequestLimit
                                    | api::turn::TurnCompletionReason::Refusal,
                            } => {
                                return Err(failure(
                                    ProviderOperation::TurnStart,
                                    ProviderFailureKind::Rejected,
                                ));
                            }
                            api::turn::TurnOutcome::Failed { .. } => {
                                return Err(result
                                    .failure_error()
                                    .expect("failed turn has an error"));
                            }
                            api::turn::TurnOutcome::Unknown => {
                                return Err(failure(
                                    ProviderOperation::TurnStart,
                                    ProviderFailureKind::Unknown,
                                ));
                            }
                            api::turn::TurnOutcome::Interrupted => {
                                return Err(ProviderError::Cancelled);
                            }
                        }
                        return Ok(order
                            .iter()
                            .filter_map(|id| match messages.get(id) {
                                Some(IsolatedMessage::Agent {
                                    classification:
                                        api::MessageClassification::Known(
                                            api::AgentMessageRole::Response,
                                        ),
                                    text,
                                }) => Some(text.as_str()),
                                Some(IsolatedMessage::Agent { .. } | IsolatedMessage::Other)
                                | None => None,
                            })
                            .collect::<Vec<_>>()
                            .join("\n"));
                    }
                    api::TurnEvent::Error { error, message } => {
                        thread_errors.push(ProviderError::from_failure(error, message))
                    }
                    api::TurnEvent::Started(_)
                    | api::TurnEvent::ModelResolved(_)
                    | api::TurnEvent::Status(_)
                    | api::TurnEvent::Usage(_)
                    | api::TurnEvent::TodosChanged => {}
                    api::TurnEvent::InstructionRead(_) => {}
                }
            }
            api::ProviderEvent::Item {
                thread_id: observed_thread,
                turn_id: observed_turn,
                item_id,
                event,
            } => {
                if observed_thread != thread_id || observed_turn != turn_id {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                match event {
                    api::ItemEvent::Started(start) => {
                        if messages.contains_key(&item_id) {
                            return Err(failure(
                                ProviderOperation::TurnStart,
                                ProviderFailureKind::Protocol,
                            ));
                        }
                        let message = match start {
                            api::ItemStart::AgentMessage(start) => IsolatedMessage::Agent {
                                classification: start.classification,
                                text: Arc::unwrap_or_clone(start.text),
                            },
                            api::ItemStart::UserMessage(_)
                            | api::ItemStart::Reasoning(_)
                            | api::ItemStart::CommandExecution(_)
                            | api::ItemStart::FileChange(_)
                            | api::ItemStart::ToolCall(_) => IsolatedMessage::Other,
                        };
                        order.push(item_id.clone());
                        messages.insert(item_id, message);
                    }
                    api::ItemEvent::Message { event } => {
                        let message = messages.get_mut(&item_id).ok_or_else(|| {
                            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                        })?;
                        if let IsolatedMessage::Agent {
                            classification,
                            text,
                        } = message
                        {
                            match event {
                                api::MessageItemEvent::Classified(observed) => {
                                    *classification = observed
                                }
                                api::MessageItemEvent::Delta(delta) => text.push_str(&delta),
                            }
                        }
                    }
                    api::ItemEvent::Completed(completion) => {
                        let message = messages.get_mut(&item_id).ok_or_else(|| {
                            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                        })?;
                        match completion {
                            api::ItemCompletion::AgentMessage(completion) => {
                                let IsolatedMessage::Agent { text, .. } = message else {
                                    return Err(failure(
                                        ProviderOperation::TurnStart,
                                        ProviderFailureKind::Protocol,
                                    ));
                                };
                                *text = Arc::unwrap_or_clone(completion.text);
                                if completion.outcome == api::MessageOutcome::Interrupted {
                                    return Err(ProviderError::Cancelled);
                                }
                            }
                            api::ItemCompletion::UserMessage(_)
                            | api::ItemCompletion::Reasoning(_)
                            | api::ItemCompletion::CommandExecution(_)
                            | api::ItemCompletion::FileChange(_)
                            | api::ItemCompletion::ToolCall(_) => {
                                if matches!(message, IsolatedMessage::Agent { .. }) {
                                    return Err(failure(
                                        ProviderOperation::TurnStart,
                                        ProviderFailureKind::Protocol,
                                    ));
                                }
                            }
                        }
                    }
                    api::ItemEvent::Tool { .. } => {}
                }
            }
            api::ProviderEvent::Agent { .. } => {}
        }
    }
    let primary = failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
    Err(if thread_errors.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary: thread_errors,
        }
    })
}

/// Classify shared utility failures without exposing native protocol details.
fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderFailure::new(operation, kind).into()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::provider::test_support::EventFixtureProvider;
    use std::sync::atomic::{AtomicUsize, Ordering};

    struct Validator {
        calls: Arc<AtomicUsize>,
        reject: bool,
    }
    impl api::TextValidator for Validator {
        /// Count shared host validation and optionally reject otherwise valid native output.
        fn validate(&self, text: &str) -> Result<String, ProviderError> {
            self.calls.fetch_add(1, Ordering::AcqRel);
            if self.reject {
                return Err(ProviderError::from_failure(
                    ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Rejected,
                    ),
                    Some("validator rejected output".into()),
                ));
            }
            Ok(text.to_owned())
        }
    }

    /// Construct an isolated request with host-owned validation and opaque model selection.
    fn request(calls: Arc<AtomicUsize>, reject: bool) -> api::TextGenerationRequest {
        api::TextGenerationRequest {
            workspace: "utility-workspace".into(),
            model: "utility-model".into(),
            reasoning: api::ReasoningSelection::Lowest,
            service_tier: Default::default(),
            instructions: "Return the requested text only".into(),
            input: "evidence".into(),
            validator: Arc::new(Validator { calls, reject }),
        }
    }

    /// Advertise the model needed by the shared catalog resolution contract.
    fn models() -> Vec<api::ProviderModel> {
        vec![api::ProviderModel {
            id: "utility-model".into(),
            reasoning: vec!["low".into(), "high".into()],
            is_default: true,
            label: None,
            default_reasoning: None,
            selected_reasoning: None,
            service_tiers: Vec::new(),
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
        }]
    }

    /// Supply native response-cycle evidence to the fixture's actual retained runner.
    async fn finish(
        request: &api::PromptRequest,
        sink: &api::AdapterActivityWriter,
        start: &api::NativeTurnStart,
    ) -> Result<api::TurnResult, ProviderError> {
        start.observed(0).await?;
        let address = api::TurnAddress {
            scope: request.scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        for event in [
            api::ItemEvent::Started(api::ItemStart::ToolCall(api::ToolDescriptor {
                name: "native_read".into(),
                title: "Read context".into(),
                semantics: api::tool::ToolSemantics::Other,
                arguments: api::InspectableArguments::absent(),
            })),
            api::ItemEvent::Completed(api::ItemCompletion::ToolCall(api::ToolCompletion {
                outcome: api::ToolOutcome::Succeeded,
                descriptor: None,
                output: Some("native output is not the answer".into()),
                changes: Default::default(),
            })),
        ] {
            sink.send_wait(api::AdapterActivity::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: api::ItemId::new("native-read").unwrap(),
                event,
            })
            .await?;
        }
        for (id, role, text) in [
            (
                "reasoning",
                api::TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Full),
                "excluded reasoning",
            ),
            ("answer", api::TestMessageContent::Response, "final text"),
        ] {
            for event in
                crate::session::provider::test_support::message(&address, id, Some(role), text)
            {
                let api::ProviderEvent::Item {
                    thread_id,
                    turn_id,
                    item_id,
                    event,
                } = event
                else {
                    unreachable!("message fixture emits only item activity")
                };
                sink.send_wait(api::AdapterActivity::Item {
                    thread_id,
                    turn_id,
                    item_id,
                    event,
                })
                .await?;
            }
        }
        api::TurnResult::new(
            api::turn::TurnOutcome::Completed {
                stop_reason: api::turn::TurnCompletionReason::Normal,
            },
            1,
            None,
            vec![api::CoveredInput::new(
                request.submission_id.clone(),
                request.attempt_id.clone(),
            )],
            vec![],
            None,
        )
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
    }

    /// Preserve worker ownership after dropped waiters and close history after validator rejection.
    #[tokio::test]
    async fn dropped_waiter_and_validator_rejection_collect_temporary_sessions()
    -> crate::error::Result<()> {
        for (drop_waiter, reject) in [(true, false), (false, true)] {
            let entered = Arc::new(tokio::sync::Notify::new());
            let release = Arc::new(tokio::sync::Semaphore::new(0));
            let entered_worker = entered.clone();
            let release_worker = release.clone();
            let descriptor = forge_provider_fixtures::catalog().descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("fixture identity"),
            )?;
            let native = EventFixtureProvider::new(descriptor, move |request, sink, start, _| {
                let entered = entered_worker.clone();
                let release = release_worker.clone();
                async move {
                    assert!(request.configuration.access.sandbox);
                    assert!(request.tools.is_empty());
                    assert!(request.tool_endpoint.is_none());
                    entered.notify_one();
                    release
                        .acquire()
                        .await
                        .expect("test gate remains open")
                        .forget();
                    finish(&request, &sink, &start).await
                }
            })
            .with_models(models());
            let closed = Arc::new(AtomicUsize::new(0));
            let observed_close = closed.clone();
            native.with_session_close(move |_| {
                let closed = observed_close.clone();
                async move {
                    closed.fetch_add(1, Ordering::AcqRel);
                    if reject {
                        Err(ProviderError::from_failure(
                            ProviderFailure::new(
                                ProviderOperation::ThreadClose,
                                ProviderFailureKind::Runtime,
                            ),
                            Some("close failed".into()),
                        ))
                    } else {
                        Ok(())
                    }
                }
            });
            let validated = Arc::new(AtomicUsize::new(0));
            let jobs = Arc::new(TextGenerationJobs::default());
            let running = jobs.clone();
            let input = request(validated.clone(), reject);
            let waiter = tokio::spawn(async move {
                running
                    .generate(
                        api::registry::ProviderLease::dedicated(native.registration()),
                        api::access::AccessPolicy {
                            write_access: api::access::WriteScope::Off,
                            ..Default::default()
                        },
                        input,
                        None,
                    )
                    .await
            });
            entered.notified().await;
            if drop_waiter {
                waiter.abort();
            }
            release.add_permits(1);
            if !drop_waiter {
                let error = waiter
                    .await?
                    .expect_err("validation failed before successful disposal");
                assert_eq!(error.message(), Some("validator rejected output"));
                assert!(matches!(error, ProviderError::Failure { failure, .. }
                    if failure.operation() == ProviderOperation::TurnStart
                        && failure.kind() == ProviderFailureKind::Rejected));
            }
            async {
                while closed.load(Ordering::Acquire) == 0 {
                    tokio::task::yield_now().await;
                }
            }
            .await;
            jobs.shutdown().await?;
            assert_eq!(validated.load(Ordering::Acquire), 1);
            // Graceful instance shutdown retries the binding whose close failed.
            assert_eq!(closed.load(Ordering::Acquire), 1 + usize::from(reject));
        }
        Ok(())
    }
}
