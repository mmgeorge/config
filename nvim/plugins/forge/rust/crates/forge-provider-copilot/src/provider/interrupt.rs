//! Interrupt the addressed invocation and collect native work.

use super::CopilotProvider;
use super::binding::CopilotBinding;
use super::turn::ActiveTurn;
use forge_provider_api::session::BindingId;
use forge_provider_api::{EventSequence, InvocationScope, ProviderError, ProviderOperation};
use forge_provider_runtime::error::LockUnpoisoned;
use forge_provider_runtime::running_operation;
use forge_provider_runtime::turn_runner::interrupt_outcome;
use std::sync::Arc;

const OPERATION: ProviderOperation = ProviderOperation::TurnInterrupt;

impl CopilotProvider {
    /// Interrupt and collect exactly the addressed turn without reclassifying its native outcome.
    pub(super) async fn interrupt_invocation(
        &self,
        id: &BindingId,
        scope: &InvocationScope,
    ) -> Result<EventSequence, ProviderError> {
        self.pending_inputs.cancel(id, scope).await;
        let binding = self.binding(id, OPERATION)?;
        let settlement = binding.settlements.record(scope, OPERATION)?;
        if settlement.result().is_none() {
            let _admission = binding.admission.lock().await;
            // Select the turn under admission; an old interruption cannot stop a successor.
            if let Some(active) = active_turn(&binding, scope) {
                running_operation::start_mutation_for(OPERATION)?;
                binding.interrupt().await?;
                active.settled().await?;
                return settlement.watermark();
            }
        }
        interrupt_outcome(settlement.wait().await)?;
        settlement.watermark()
    }

    /// Interrupt the turn of an abandoned start if the binding still runs it.
    pub(super) async fn collect_interrupted_input(
        &self,
        id: &BindingId,
        scope: &InvocationScope,
    ) -> Result<(), ProviderError> {
        let binding = self.bindings.lock_unpoisoned().get(id).cloned();
        if !binding.is_some_and(|binding| active_turn(&binding, scope).is_some()) {
            return Ok(());
        }
        self.interrupt_invocation(id, scope).await.map(drop)
    }
}

fn active_turn(binding: &CopilotBinding, scope: &InvocationScope) -> Option<Arc<ActiveTurn>> {
    binding
        .active
        .lock_unpoisoned()
        .as_ref()
        .filter(|active| active.scope == *scope)
        .cloned()
}
