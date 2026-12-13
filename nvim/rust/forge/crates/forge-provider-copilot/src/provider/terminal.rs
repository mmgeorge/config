//! List and terminate native terminal tasks.

use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::failure;
use super::callbacks::NativeCallbackRouter;
use super::CopilotProvider;

impl CopilotProvider {
    pub(super) async fn terminals(
        &self,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        crate::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::TerminalList)
            .await?;
        let snapshot = self
            .sessions
            .terminals(&state.owner)
            .await
            .map_err(|error| {
                crate::error::contextual_failure(
                    ProviderOperation::TerminalList,
                    ProviderFailureKind::Runtime,
                    &error,
                )
            })?;
        if let Some(shell) = state.callbacks.shell() {
            shell.snapshot().await?;
            return Ok(shell.publisher().snapshot());
        }
        Ok(snapshot)
    }

    pub(super) async fn terminate(
        &self,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        crate::operation::check()?;
        let state = self
            .binding(binding, ProviderOperation::TerminalTerminate)
            .await?;
        if let Some(shell) = state.callbacks.shell()
            && shell.owns(terminal).await
        {
            return shell.terminate(terminal).await;
        }
        let native = state
            .terminals
            .lock()
            .await
            .resolve(terminal)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TerminalTerminate,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        self.sessions
            .terminate(&state.owner, &native)
            .await
            .map_err(|error| {
                crate::error::contextual_failure(
                    ProviderOperation::TerminalTerminate,
                    ProviderFailureKind::Runtime,
                    &error,
                )
            })?;
        state.terminals.lock().await.retire(terminal);
        Ok(())
    }
}
