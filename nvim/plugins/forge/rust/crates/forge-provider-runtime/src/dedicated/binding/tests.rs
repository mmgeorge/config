use super::{ActivePrompt, DedicatedBinding};
use crate::{
    dedicated::{CallbackGate, DedicatedBindings, DedicatedThread, InvocationCallbacks},
    prompt::PromptAcceptance,
};
use async_trait::async_trait;
use forge_provider_api::{
    BindingId, EventScope, ExecutionError, InvocationScope, NativeTurnStart, OperationId,
    PromptRequest, ProviderError, SessionBinding, TurnResult, events,
    lifecycle::ExecutionErrorKind, testing::root_thread,
};
use std::sync::Arc;
use tokio_util::sync::CancellationToken;

/// Fence a published invocation's next send before close waits for queued preparation.
#[tokio::test]
async fn close_stops_the_active_prompt_before_waiting_for_queued_requests() {
    let bindings = DedicatedBindings::<IdleThread>::default();
    let binding = idle_binding(&bindings);
    let id = &binding.binding.id;
    bindings.insert(binding.clone()).await;
    let scope = InvocationScope::new(binding.binding.thread_id.clone(), "active");
    let cancellation = CancellationToken::new();
    let settlement = binding.settlements.reserve(&scope, Vec::new()).unwrap();
    *binding.active.lock().unwrap() = Some(ActivePrompt {
        scope,
        prompt: cancellation.clone(),
        settlement: settlement.clone(),
    });
    let queued_scope = InvocationScope::new(binding.binding.thread_id.clone(), "queued");
    let pending = bindings.pending_inputs.register(
        id,
        &queued_scope,
        &OperationId::new("queued-prompt").unwrap(),
    );

    let mut close = Box::pin(bindings.close(id));
    assert!(futures_util::poll!(&mut close).is_pending());
    assert!(pending.is_cancelled());
    assert!(cancellation.is_cancelled());
    assert!(!binding.gate().is_admitting());

    // A force-collected transport can still leave the active prompt's delivery uncertain.
    settlement.complete(
        Err(ProviderError::Execution(ExecutionError::new(
            ExecutionErrorKind::EventStreamClosed,
        ))),
        Default::default(),
    );
    drop(pending);
    close.await.unwrap();
    assert!(binding.history_released());
    let error = settlement
        .wait()
        .await
        .expect_err("the disconnected binding rejects settlement");
    let ProviderError::Execution(failure) = error else {
        panic!("settlement reports observation failure");
    };
    assert_eq!(failure.kind(), ExecutionErrorKind::EventStreamClosed);
}

/// Bind a thread that runs no native process.
fn idle_binding(bindings: &DedicatedBindings<IdleThread>) -> Arc<DedicatedBinding<IdleThread>> {
    let thread_id = root_thread("lighthouse");
    let id = BindingId::new("idle-binding").unwrap();
    let scope = EventScope::Binding {
        thread_id: thread_id.clone(),
    };
    let (sink, _stream) = events::channel(id.clone(), scope);
    DedicatedBinding::new(
        SessionBinding {
            thread_id,
            id,
            provider_session_id: None,
        },
        IdleThread(CallbackGate::new(bindings.admission.clone())),
        sink,
        bindings.cleanup.scope(),
    )
}

struct IdleThread(CallbackGate<NoCallbacks>);

#[async_trait]
impl DedicatedThread for IdleThread {
    type Callbacks = NoCallbacks;
    type Prompt = CancellationToken;

    fn gate(&self) -> &CallbackGate<NoCallbacks> {
        &self.0
    }

    fn stop(prompt: &CancellationToken) {
        prompt.cancel();
    }

    async fn run_prompt(
        _binding: Arc<DedicatedBinding<Self>>,
        _prompt: CancellationToken,
        _request: PromptRequest,
        _acceptance: &mut PromptAcceptance,
        _start: NativeTurnStart,
    ) -> Result<TurnResult, ProviderError> {
        unreachable!("the test installs its prompt directly")
    }
}

enum NoCallbacks {}

impl InvocationCallbacks for NoCallbacks {
    fn scope(&self) -> &InvocationScope {
        match *self {}
    }

    fn revoke(&mut self) {
        match *self {}
    }
}
