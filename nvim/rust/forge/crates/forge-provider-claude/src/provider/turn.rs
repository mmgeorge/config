//! Own foreground execution, collection and the completed turn ledger.

use super::prompt::run_prompt;
use super::{ClaudeBinding, LedgerTurn};
use async_trait::async_trait;
use forge_provider_api::session::{InputAcceptance, PromptRequest};
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::sync::Arc;
use tokio::sync::Mutex;

/// Own one original native prompt and its callback collection under the shared runner.
pub(super) struct ClaudeTurnDriver {
    pub(super) session: Arc<ClaudeBinding>,
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) invocation: Mutex<Option<PromptInvocation>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for ClaudeTurnDriver {
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        let PromptInvocation {
            request,
            accepted,
            admission,
        } = self.invocation.lock().await.take().ok_or_else(|| {
            failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            )
        })?;
        let _ = admission.await;
        run_prompt(self.session.clone(), request, accepted, start).await
    }

    async fn interrupt(&self) -> Result<(), ProviderError> {
        let mut active = self.session.active.lock_unpoisoned();
        if let Some(active) = active.as_mut().filter(|active| active.scope == self.scope) {
            active.cancelled = true;
            active.cancellation.cancel();
        }
        Ok(())
    }

    async fn collect(&self) -> Result<(), ProviderError> {
        let _steering = self.session.steering.write().await;
        self.session
            .state
            .revoke_invocation_callbacks(&self.scope)
            .await;
        let _operation = self.session.operation.lock().await;
        if let Some(error) = self.session.state.binding_failure().await {
            return Err(error);
        }
        Ok(())
    }
}

pub(super) struct PromptInvocation {
    pub(super) request: PromptRequest,
    pub(super) accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    pub(super) admission: tokio::sync::oneshot::Receiver<()>,
}

pub(super) struct ActiveExecution {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) cancelled: bool,
    pub(super) cancellation: tokio_util::sync::CancellationToken,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
}

/// Get all tracked input identities accepted under the exact retained invocation.
pub(super) fn covered_inputs(
    session: &ClaudeBinding,
    scope: &forge_provider_api::InvocationScope,
) -> Result<Vec<forge_provider_api::CoveredInput>, ProviderError> {
    session
        .covered_inputs
        .lock_unpoisoned()
        .get(scope)
        .cloned()
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
}

/// Retain the shared runner's collected result before releasing prompt admission.
pub(super) async fn collect_invocation(
    session: Arc<ClaudeBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) {
    let result = task.join().await;
    let record = session
        .settlements
        .lock_unpoisoned()
        .get(&scope)
        .cloned()
        .expect("admitted turn retains its collection result");
    session
        .collection_watermarks
        .lock_unpoisoned()
        .insert(scope.clone(), session.sink.watermark());
    {
        let mut active = session.active.lock_unpoisoned();
        if active.as_ref().is_some_and(|active| active.scope == scope) {
            active.take();
        }
    }
    record.complete(result).await;
}

/// Record a finished turn's place in the binding's native history.
///
/// `unanswered` marks a turn that left a request the CLI recorded without an answer, which
/// `withdraw_unanswered_request` removes before the conversation continues.
pub(super) async fn record_ledger_turn(
    session: &ClaudeBinding,
    end: &crate::session::TurnEnd,
    follows: Option<String>,
    unanswered: bool,
) {
    let Some((prompt, last_input)) = end.commands.first().zip(end.commands.last()) else {
        return;
    };
    session.ledger.lock().await.push(LedgerTurn {
        prompt: prompt.clone(),
        last_input: last_input.clone(),
        checkpoint: end.checkpoint.clone(),
        rewind_note: None,
        absorbed_steering: end.commands.len() > 1,
        follows,
        unanswered,
    });
    *session.fork_point.lock_unpoisoned() =
        end.checkpoint.clone().map(super::HistoryTip::Latest);
}
