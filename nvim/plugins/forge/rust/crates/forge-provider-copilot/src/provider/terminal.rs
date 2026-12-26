//! List and terminate native terminal tasks.

use super::CopilotProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::terminal::{TerminalId, TerminalInventory};
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::running_operation;

impl CopilotProvider {
    pub(super) async fn terminals(
        &self,
        id: &BindingId,
    ) -> Result<TerminalInventory, ProviderError> {
        running_operation::check()?;
        let binding = self.binding(id, ProviderOperation::TerminalList)?;
        let snapshot = binding.terminals.latest()?;
        if let Some(shell) = binding.callbacks.shell() {
            shell.snapshot().await?;
            return Ok(shell.publisher().snapshot());
        }
        Ok(snapshot)
    }

    pub(super) async fn terminate(
        &self,
        id: &BindingId,
        terminal: &TerminalId,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::TerminalTerminate;
        running_operation::check()?;
        let binding = self.binding(id, OPERATION)?;
        if let Some(shell) = binding.callbacks.shell()
            && shell.owns(terminal).await
        {
            return shell.terminate(terminal).await;
        }
        let native = binding
            .terminals
            .registry
            .lock()
            .await
            .resolve(terminal)
            .ok_or_else(|| failure(OPERATION, ProviderErrorKind::WrongInvocation))?;
        binding
            .thread(OPERATION)?
            .terminate_terminal(&native)
            .await?;
        binding.terminals.registry.lock().await.retire(terminal);
        Ok(())
    }
}
