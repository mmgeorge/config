//! Pin session operations to the generation that returned the binding.
use super::{BindingState, ProviderLease};
use crate::{
    catalog::InstructionSource,
    terminal::{TerminalId, TerminalInventory},
    *,
};

/// Dispatch only while the original instance and binding retain authority.
pub struct ProviderSession {
    pub(super) lease: ProviderLease,
    pub(super) binding: BindingId,
}

impl ProviderSession {
    /// Check whether two native opens returned this identifier.
    pub fn ambiguous(&self) -> bool {
        self.lease
            .instance
            .bindings
            .lock()
            .unwrap()
            .get(&self.binding)
            == Some(&BindingState::Ambiguous)
    }

    /// Keep duplicate identifiers quarantined until the entire generation is gone.
    pub fn quarantine(&self) {
        self.lease
            .instance
            .bindings
            .lock()
            .unwrap()
            .insert(self.binding.clone(), BindingState::Ambiguous);
    }

    /// Revoke dispatch while retaining provenance for late events.
    pub fn retire(&self) {
        let mut bindings = self.lease.instance.bindings.lock().unwrap();
        if let Some(state @ BindingState::Active) = bindings.get_mut(&self.binding) {
            *state = BindingState::Retired;
        }
    }

    fn admit(
        &self,
        operation: ProviderOperation,
    ) -> Result<&dyn provider::Provider, ProviderError> {
        self.lease.admit(operation, Some(&self.binding))
    }

    pub fn thread_rename(self, name: &str) {
        if let Ok(adapter) = self.admit(ProviderOperation::Inspect) {
            adapter.thread_rename(&self.binding, name);
        }
    }

    pub async fn turn_start(
        self,
        context: OperationContext,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        self.admit(ProviderOperation::TurnStart)?
            .turn_start(context, &self.binding, request)
            .await
    }

    pub async fn turn_steer(
        self,
        context: OperationContext,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        self.admit(ProviderOperation::TurnSteer)?
            .turn_steer(context, &self.binding, request)
            .await
    }

    pub async fn turn_interrupt(
        self,
        context: OperationContext,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        self.admit(ProviderOperation::TurnInterrupt)?
            .turn_interrupt(context, &self.binding, request)
            .await
    }

    pub async fn input_retract(
        self,
        context: OperationContext,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        self.admit(ProviderOperation::InputRetract)?
            .input_retract(context, &self.binding, request)
            .await
    }

    pub async fn thread_configure(
        self,
        context: OperationContext,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        self.admit(ProviderOperation::ThreadConfigure)?
            .thread_configure(context, &self.binding, configuration)
            .await
    }

    pub async fn thread_close(self, context: OperationContext) -> Result<(), ProviderError> {
        self.admit(ProviderOperation::ThreadClose)?
            .thread_close(context, &self.binding)
            .await
    }

    pub async fn thread_rewind(
        self,
        context: OperationContext,
        request: ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        self.admit(ProviderOperation::ThreadRewind)?
            .thread_rewind(context, &self.binding, request)
            .await
    }

    pub async fn usage_read(
        self,
        context: OperationContext,
    ) -> Result<Option<crate::usage::ProviderUsage>, ProviderError> {
        self.admit(ProviderOperation::UsageRead)?
            .usage_read(context, &self.binding)
            .await
    }

    pub async fn usage_breakdown(
        self,
        context: OperationContext,
        session: Option<&crate::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<crate::usage::NativeUsageBreakdown>, ProviderError> {
        self.admit(ProviderOperation::UsageRead)?
            .usage_breakdown(context, &self.binding, session, include_token_credits)
            .await
    }

    pub async fn instruction_list(
        self,
        context: OperationContext,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        self.admit(ProviderOperation::Inspect)?
            .instruction_list(context, &self.binding)
            .await
    }

    pub async fn context_breakdown(
        self,
        context: OperationContext,
    ) -> Result<Option<crate::context::ContextBreakdown>, ProviderError> {
        self.admit(ProviderOperation::Inspect)?
            .context_breakdown(context, &self.binding)
            .await
    }

    pub async fn get_todos(
        self,
        context: OperationContext,
    ) -> Result<Vec<crate::Todo>, ProviderError> {
        self.admit(ProviderOperation::GetTodos)?
            .get_todos(context, &self.binding)
            .await
    }

    pub async fn terminal_list(
        self,
        context: OperationContext,
    ) -> Result<TerminalInventory, ProviderError> {
        self.admit(ProviderOperation::TerminalList)?
            .terminal_list(context, &self.binding)
            .await
    }

    pub async fn terminal_terminate(
        self,
        context: OperationContext,
        terminal: &TerminalId,
    ) -> Result<(), ProviderError> {
        self.admit(ProviderOperation::TerminalTerminate)?
            .terminal_terminate(context, &self.binding, terminal)
            .await
    }

    pub async fn thread_compact(
        self,
        context: OperationContext,
        request: CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        self.admit(ProviderOperation::ThreadCompact)?
            .thread_compact(context, &self.binding, request)
            .await
    }
}
