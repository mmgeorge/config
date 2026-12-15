//! Keep the original native worker and callback collection under one turn owner.

use super::callbacks::NativeCallbackRouter;
use super::{BindingState, RetainedResources};
use crate::handle::CopilotSession;
use crate::sessions::CopilotSessions;
use async_trait::async_trait;
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::failure;
use std::sync::Arc;
use tokio::sync::Mutex;

/// Retain the original native prompt and callback collection behind the shared runner.
pub(super) struct CopilotTurnDriver {
    pub(super) native:
        forge_provider_runtime::retained_task::RetainedTask<forge_provider_api::TurnResult>,
    pub(super) start:
        Mutex<Option<tokio::sync::oneshot::Sender<forge_provider_api::NativeTurnStart>>>,
    pub(super) state: Arc<BindingState>,
    pub(super) sessions: Arc<CopilotSessions<RetainedResources>>,
    pub(super) session: Arc<CopilotSession>,
    pub(super) dispatch: Option<crate::operation::Admission>,
    pub(super) submission: forge_provider_api::SubmissionId,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for CopilotTurnDriver {
    /// Observe the same native worker after giving it sole positive-start authority.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        if let Some(sender) = self.start.lock().await.take() {
            sender
                .send(start)
                .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
        }
        self.native.join().await
    }
    /// Fence sends and interrupt this driver's original native turn.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        self.state.interrupt().await
    }
    /// Collect callbacks and delivery history before the runner may certify completion.
    async fn collect(&self) -> Result<(), ProviderError> {
        let outcome = self.native.join().await;
        let never_dispatched = self
            .dispatch
            .as_ref()
            .is_some_and(|operation| !operation.dispatched());
        let history = if never_dispatched {
            Ok(())
        } else {
            self.sessions
                .mark_submitted(&self.state.owner, &self.session)
                .await
        };
        if never_dispatched
            || matches!(
                outcome,
                Err(ProviderError::NotConsumed | ProviderError::PreparationFailed(_))
            )
        {
            self.state
                .unconsumed
                .lock()
                .await
                .insert(self.submission.clone());
        }
        self.state.callbacks.revoke();
        self.state.callbacks.collect_callbacks().await;
        // A stopped turn's foreground shell launches stop their native tasks and publish the
        // inventory without them before this turn may report completion.
        if let Some(shell) = self.state.callbacks.shell() {
            shell.settle_revoked_launches().await;
        }
        let callbacks = self
            .state
            .callbacks
            .retire_all(&self.state.binding.id)
            .await;
        match (history, callbacks) {
            (Ok(()), result) | (result, Ok(())) => result,
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }
}
