//! Own foreground execution, collection and the completed turn ledger.

use super::prompt::run_prompt;
use super::{ClaudeBinding, LedgerTurn};
use async_trait::async_trait;
use forge_provider_api::{ProviderError, ProviderOperation};
use forge_provider_runtime::{error::LockUnpoisoned, prompt::PromptInvocation};
use std::sync::Arc;
use tokio::sync::Mutex;

/// Own one original native prompt and its callback collection under the shared runner.
pub(super) struct ClaudeTurnDriver {
    pub(super) bound: Arc<ClaudeBinding>,
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) invocation: Mutex<Option<PromptInvocation>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for ClaudeTurnDriver {
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        let (request, accepted) = PromptInvocation::receive(&self.invocation).await?;
        run_prompt(self.bound.clone(), request, accepted, start).await
    }

    async fn interrupt(&self) -> Result<(), ProviderError> {
        let active = self.bound.active.lock_unpoisoned();
        if let Some(active) = active.as_ref().filter(|active| active.scope == self.scope) {
            active.cancellation.cancel();
        }
        Ok(())
    }

    async fn collect(&self) -> Result<(), ProviderError> {
        let _steering = self.bound.steering.write().await;
        self.bound
            .events
            .revoke_invocation_callbacks(&self.scope)
            .await;
        let _operation = self.bound.operation.lock().await;
        if let Some(error) = self.bound.events.binding_failure().await {
            return Err(error);
        }
        Ok(())
    }
}

pub(super) struct ActiveInvocation {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) cancellation: tokio_util::sync::CancellationToken,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
}

/// Retain the shared runner's collected result before releasing prompt admission.
pub(super) async fn collect_invocation(
    bound: Arc<ClaudeBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) {
    let result = task.join().await;
    let record = bound
        .settlements
        .record(&scope, ProviderOperation::TurnStart)
        .expect("admitted turn retains its collection result");
    let watermark = bound.sink.watermark();
    {
        let mut active = bound.active.lock_unpoisoned();
        if active.as_ref().is_some_and(|active| active.scope == scope) {
            active.take();
        }
    }
    record.complete(result, watermark);
}

/// Record a finished turn's place in the binding's native history.
///
/// `unanswered` marks a turn that left a request the CLI recorded without an answer, which
/// `withdraw_unanswered_request` removes before the thread continues.
pub(super) async fn record_ledger_turn(
    bound: &ClaudeBinding,
    end: &crate::thread_events::TurnEnd,
    follows: Option<String>,
    unanswered: bool,
) {
    let Some((prompt, last_input)) = end.commands.first().zip(end.commands.last()) else {
        return;
    };
    bound.ledger.lock().await.push(LedgerTurn {
        prompt: prompt.clone(),
        last_input: last_input.clone(),
        checkpoint: end.checkpoint.clone(),
        rewind_note: None,
        absorbed_steering: end.commands.len() > 1,
        follows,
        unanswered,
    });
    *bound.fork_point.lock_unpoisoned() = end.checkpoint.clone().map(super::HistoryTip::Latest);
}
