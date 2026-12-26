//! Order the prompts, configuration and close of one dedicated binding.

use super::{CallbackGate, DedicatedThread, validate_configuration};
use crate::{
    error::{LockUnpoisoned, failure, operation_failure, reject_before_send},
    pending_input::PendingInput,
    prompt::{PromptAdmission, PromptInvocation, validate_binding},
    resource_cleanup::ResourceCleanup,
    retained_task::RetainedTask,
    settlement::{Settlement, Settlements},
    thread_name::ThreadName,
    turn_runner::{NativeTurnDriver, RetainedTurn, interrupt_outcome},
};
use async_trait::async_trait;
use forge_provider_api::{
    CapabilityManifest, ConfiguredSession, EventSequence, FailureDisposition, InvocationScope,
    NativeTurnStart, OperationContext, PromptRequest, ProviderError, ProviderErrorKind,
    ProviderEventSink, ProviderOperation, ProviderOperationError, ProviderPhase, SessionBinding,
    SessionConfiguration, TurnAddress, TurnResult, error::combine_errors,
};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::{Mutex, MutexGuard, RwLock};
use tokio_util::sync::CancellationToken;

/// One thread, its native process and the prompt it is running.
pub struct DedicatedBinding<Thread: DedicatedThread> {
    /// Host and native identities.
    pub binding: SessionBinding,
    /// Native thread owned by the adapter.
    pub native: Thread,
    /// Publisher of the binding's events.
    pub sink: ProviderEventSink,
    /// Native process and the resources that outlive it.
    pub cleanup: ResourceCleanup,
    /// Pending native title.
    pub name: Arc<ThreadName>,
    /// Serializes changes to native state.
    pub operation: Mutex<()>,
    /// Held for reading by each steer and for writing while its turn ends.
    pub steering: RwLock<()>,
    /// Results of this binding's prompts.
    pub settlements: Settlements,
    active: std::sync::Mutex<Option<ActivePrompt<Thread::Prompt>>>,
    pub(super) close_task: Mutex<Option<Arc<RetainedTask>>>,
    history_released: AtomicBool,
}

struct ActivePrompt<Prompt> {
    scope: InvocationScope,
    prompt: Prompt,
    settlement: Arc<Settlement>,
}

impl<Thread: DedicatedThread> DedicatedBinding<Thread> {
    /// Bind an opened native thread to its event stream and resources.
    pub fn new(
        binding: SessionBinding,
        native: Thread,
        sink: ProviderEventSink,
        cleanup: ResourceCleanup,
    ) -> Arc<Self> {
        Arc::new(Self {
            binding,
            native,
            sink,
            cleanup,
            name: ThreadName::new(),
            operation: Mutex::new(()),
            steering: RwLock::new(()),
            settlements: Settlements::default(),
            active: std::sync::Mutex::new(None),
            close_task: Mutex::new(None),
            history_released: AtomicBool::new(false),
        })
    }

    /// Get the gate that admits this binding's callbacks and native work.
    pub fn gate(&self) -> &CallbackGate<Thread::Callbacks> {
        self.native.gate()
    }

    /// Get the running prompt when it is exactly `scope`.
    pub fn prompt(&self, scope: &InvocationScope) -> Option<Thread::Prompt> {
        self.active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| &active.scope == scope)
            .map(|active| active.prompt.clone())
    }

    /// Get whether another thread may now write this binding's native history.
    pub fn history_released(&self) -> bool {
        self.history_released.load(Ordering::Acquire)
    }

    // ----- Prompts ---------------------------------------------------------------------------

    /// Start `request` once nothing else changes native state, and wait for its acceptance.
    pub(super) async fn submit(
        self: &Arc<Self>,
        context: &OperationContext,
        request: PromptRequest,
        pending: PendingInput,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::TurnStart;
        let check = || -> Result<(), ProviderError> {
            context.check_admission(OPERATION)?;
            self.gate().ensure_admission(OPERATION)?;
            pending.check_admission(OPERATION)
        };
        check()?;
        if self.has_active_prompt() {
            return Err(failure(OPERATION, ProviderErrorKind::ExecutionActive));
        }
        let operation = pending.lock_prompt(&self.operation).await?;
        self.sink.check()?;
        validate_binding(&request, &self.binding.id, &self.binding.thread_id)?;
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let (admission, turn) = self.start_turn(request, check)?;
        admission.accept(&pending, &turn, operation).await
    }

    /// Install the prompt with the task that settles it, holding its send until `accept`.
    fn start_turn(
        self: &Arc<Self>,
        request: PromptRequest,
        check: impl FnOnce() -> Result<(), ProviderError>,
    ) -> Result<(PromptAdmission, Arc<RetainedTurn>), ProviderError> {
        let scope = request.scope.clone();
        let address = TurnAddress {
            scope: scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let sink = self.sink.invocation_sink(&scope)?;
        let mut active = self.active.lock_unpoisoned();
        check()?;
        if active.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let settlement = self.settlements.reserve(&scope, request.input_coverage())?;
        let prompt = Thread::Prompt::default();
        let (admission, invocation) = PromptAdmission::new(request);
        let driver = Arc::new(PromptDriver {
            binding: self.clone(),
            scope: scope.clone(),
            prompt: prompt.clone(),
            invocation: Mutex::new(Some(invocation)),
        });
        let turn = Arc::new(RetainedTurn::spawn(driver, sink, address)?);
        *active = Some(ActivePrompt {
            scope,
            prompt: prompt.clone(),
            settlement: settlement.clone(),
        });
        drop(active);
        tokio::spawn(self.clone().settle(turn.clone(), prompt, settlement));
        Ok((admission, turn))
    }

    /// Wait for the host to allow `request`, rejecting it when a stop or close comes first.
    pub async fn admit_prompt(
        &self,
        request: &PromptRequest,
        cancellation: &CancellationToken,
    ) -> Result<(), ProviderError> {
        let allowed = tokio::select! {
            biased;
            _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
            result = request.turn_guard.before_send(&request.scope) => result,
        };
        let stopped = !self.gate().is_admitting() || cancellation.is_cancelled();
        match allowed {
            Ok(()) if !stopped => Ok(()),
            Ok(()) => Err(reject_before_send(&request.receipt, ProviderError::Cancelled).await),
            Err(error) => Err(reject_before_send(&request.receipt, error).await),
        }
    }

    /// Release the prompt's slot, then publish its result to every waiting stop and close.
    async fn settle(
        self: Arc<Self>,
        turn: Arc<RetainedTurn>,
        prompt: Thread::Prompt,
        settlement: Arc<Settlement>,
    ) {
        let result = turn.join().await;
        Thread::join_late_input(&prompt).await;
        let watermark = self.sink.watermark();
        // No successor can hold the slot, because a prompt starts only while it is empty.
        self.active.lock_unpoisoned().take();
        settlement.complete(result, watermark);
    }

    /// Stop the invocation `scope` and get the event position at which it settled.
    pub(super) async fn interrupt(
        &self,
        scope: &InvocationScope,
    ) -> Result<EventSequence, ProviderError> {
        let settlement = self
            .settlements
            .record(scope, ProviderOperation::TurnInterrupt)?;
        if settlement.result().is_none() {
            if let Some(prompt) = self.prompt(scope) {
                Thread::stop(&prompt);
            }
            self.native.interrupt(scope).await;
        }
        let settled = match Thread::SETTLEMENT_GRACE {
            None => settlement.wait().await,
            Some(grace) => match tokio::time::timeout(grace, settlement.wait()).await {
                Ok(settled) => settled,
                Err(_) => {
                    self.invalidate(unanswered_interrupt()).await;
                    return Err(unanswered_interrupt());
                }
            },
        };
        interrupt_outcome(settled)?;
        settlement.watermark()
    }

    fn has_active_prompt(&self) -> bool {
        self.active.lock_unpoisoned().is_some()
    }

    // ----- Changes between prompts -----------------------------------------------------------

    /// Lock native state for a change that requires a settled thread.
    pub async fn lock_idle(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<MutexGuard<'_, ()>, ProviderError> {
        context.check_admission(operation)?;
        self.gate().ensure_admission(operation)?;
        self.require_idle(operation).await?;
        let guard = self.operation.lock().await;
        self.sink.check()?;
        context.check_admission(operation)?;
        self.gate().ensure_admission(operation)?;
        self.require_idle(operation).await?;
        Ok(guard)
    }

    /// Reject `operation` while the thread is working.
    pub async fn require_idle(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.has_active_prompt() || self.native.is_busy().await {
            return Err(failure(operation, ProviderErrorKind::ExecutionActive));
        }
        Ok(())
    }

    /// Report applied settings, or invalidate a binding revoked while they were applied.
    pub async fn finish_configuration(
        &self,
        context: &OperationContext,
        configuration: SessionConfiguration,
        capabilities: CapabilityManifest,
    ) -> Result<ConfiguredSession, ProviderError> {
        if let Err(cause) = self.check_current(context, ProviderOperation::ThreadConfigure) {
            self.invalidate(cause.clone()).await;
            return Err(cause);
        }
        Ok(ConfiguredSession {
            configuration,
            capabilities,
            watermark: self.sink.watermark(),
        })
    }

    /// Reject the result of finished native work if the caller or the binding was cancelled.
    pub fn check_current(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if let Err(error) = context.check_admission(operation) {
            self.gate().close_admission();
            return Err(operation_failure(
                operation,
                &error,
                ProviderPhase::ReadingResult,
                FailureDisposition::Invalidated,
            ));
        }
        self.gate().check(operation, ProviderPhase::ReadingResult)
    }

    // ----- Close -----------------------------------------------------------------------------

    /// Refuse further work with `cause` and wait for running callbacks to return.
    pub async fn invalidate(&self, cause: ProviderError) {
        self.native.invalidate(cause).await;
        self.gate().wait_for_callbacks().await;
    }

    /// Stop the running prompt and refuse new work.
    pub(super) fn close_admission(&self) {
        let active = self.active.lock_unpoisoned();
        if let Some(active) = active.as_ref() {
            Thread::stop(&active.prompt);
        }
        // A new prompt checks the gate under this lock, so none can start after it closes.
        self.gate().close_admission();
    }

    /// Record that the native process can no longer write this binding's history.
    pub(super) fn release_history(&self) {
        self.gate().mark_collected();
        self.history_released.store(true, Ordering::Release);
    }

    /// Attempt every cleanup phase and keep the first failure for a retry.
    pub(super) async fn collect(self: Arc<Self>) -> Result<(), ProviderError> {
        let mut errors = Vec::new();
        self.gate().revoke_callbacks().await;
        let active = self
            .active
            .lock_unpoisoned()
            .as_ref()
            .map(|active| (active.prompt.clone(), active.settlement.clone()));
        let prompt = active.as_ref().map(|(prompt, _)| prompt);
        errors.extend(Thread::request_close(&self, prompt).await.err());
        // Collect the transport before joining the prompt, which can be waiting on it.
        let mut collected = self.shutdown_resources().await;
        if let Some((_, settlement)) = active {
            // The settlement tells the prompt's own waiters whether delivery is uncertain. That
            // uncertainty does not fail a close that proves the process was collected.
            let _ = settlement.wait().await;
        }
        let _operation = self.operation.lock().await;
        // A pending configuration may have registered more resources in the meantime.
        if collected.is_ok() {
            collected = self.shutdown_resources().await;
        }
        errors.extend(collected.err());
        if self.cleanup.is_collected() {
            self.release_history();
        } else if errors.is_empty() {
            errors.push(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::ResourceConflict,
            ));
        }
        let result = combine_errors(errors);
        if let Err(error) = &result {
            self.gate().retain_failure(error.clone()).await;
        }
        result
    }

    async fn shutdown_resources(&self) -> Result<(), ProviderError> {
        self.cleanup
            .shutdown()
            .await
            .map_err(|error| error.for_operation(ProviderOperation::ThreadClose))
    }
}

/// Describe a provider that stayed silent after a stop.
///
/// The binding cannot prove what the provider consumed, so the failure invalidates it.
pub fn unanswered_interrupt() -> ProviderError {
    ProviderOperationError::new(
        ProviderOperation::TurnInterrupt,
        ProviderErrorKind::Transport,
    )
    .at_phase(
        ProviderPhase::ReadingResult,
        FailureDisposition::Invalidated,
    )
    .into()
}

/// Run one prompt and collect its callbacks under the shared turn runner.
struct PromptDriver<Thread: DedicatedThread> {
    binding: Arc<DedicatedBinding<Thread>>,
    scope: InvocationScope,
    prompt: Thread::Prompt,
    invocation: Mutex<Option<PromptInvocation>>,
}

#[async_trait]
impl<Thread: DedicatedThread> NativeTurnDriver for PromptDriver<Thread> {
    async fn run(&self, start: NativeTurnStart) -> Result<TurnResult, ProviderError> {
        let (request, mut acceptance) = PromptInvocation::receive(&self.invocation).await?;
        let result = Thread::run_prompt(
            self.binding.clone(),
            self.prompt.clone(),
            request,
            &mut acceptance,
            start,
        )
        .await;
        if let Err(error) = &result {
            acceptance.reject(error);
        }
        result
    }

    async fn interrupt(&self) -> Result<(), ProviderError> {
        Thread::stop(&self.prompt);
        Ok(())
    }

    async fn collect(&self) -> Result<(), ProviderError> {
        let _steering = self.binding.steering.write().await;
        self.binding.gate().revoke_invocation(&self.scope).await;
        let _operation = self.binding.operation.lock().await;
        match self.binding.gate().binding_failure().await {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }
}

#[cfg(test)]
mod tests;
