//! Run threads whose native process serves one binding each.
//!
//! [`DedicatedBindings`] opens, interrupts and closes the bindings of one provider instance.
//! [`DedicatedBinding`] orders the prompts, configuration and close of one of them. An adapter
//! implements [`DedicatedThread`] with the native requests behind those steps.

mod binding;
mod bindings;
mod callback_gate;
mod configuration;

pub use binding::{DedicatedBinding, unanswered_interrupt};
pub use bindings::{DedicatedBindings, HistoryReservation};
pub use callback_gate::{CallbackGate, InvocationCallbacks};
pub use configuration::{validate_configuration, validate_model};

use crate::prompt::PromptAcceptance;
use async_trait::async_trait;
use forge_provider_api::{
    InvocationScope, NativeTurnStart, PromptRequest, ProviderError, TurnResult,
};
use std::{sync::Arc, time::Duration};

/// Native requests of one adapter's thread. The defaults describe a thread that needs no request.
#[async_trait]
pub trait DedicatedThread: Send + Sync + Sized + 'static {
    /// Callback routing installed for each invocation.
    type Callbacks: InvocationCallbacks;
    /// Signal that stops one prompt, with whatever the adapter tracks until that prompt settles.
    type Prompt: Clone + Default + Send + Sync + 'static;

    /// Longest wait for a stopped turn to settle before the binding is invalidated.
    const SETTLEMENT_GRACE: Option<Duration> = None;

    /// Get the gate that admits this thread's callbacks and native work.
    fn gate(&self) -> &CallbackGate<Self::Callbacks>;

    /// Report whether native work is still running, including work that is not a prompt.
    async fn is_busy(&self) -> bool {
        self.gate().has_active_turn().await
    }

    /// Signal a prompt to stop. Repeated signals and signals to a settled prompt have no effect.
    fn stop(prompt: &Self::Prompt);

    /// Send the prompt and follow its native turn to the end.
    async fn run_prompt(
        binding: Arc<DedicatedBinding<Self>>,
        prompt: Self::Prompt,
        request: PromptRequest,
        acceptance: &mut PromptAcceptance,
        start: NativeTurnStart,
    ) -> Result<TurnResult, ProviderError>;

    /// Release native waits that would keep a stopped invocation from settling.
    async fn interrupt(&self, _scope: &InvocationScope) {}

    /// Wait for input that can still report after its turn ended.
    async fn join_late_input(_prompt: &Self::Prompt) {}

    /// Ask the native process to finish before its transport is collected.
    async fn request_close(
        _binding: &DedicatedBinding<Self>,
        _prompt: Option<&Self::Prompt>,
    ) -> Result<(), ProviderError> {
        Ok(())
    }

    /// Refuse further work and release every native wait with `cause`.
    async fn invalidate(&self, cause: ProviderError) {
        self.gate().invalidate(cause).await;
    }
}
