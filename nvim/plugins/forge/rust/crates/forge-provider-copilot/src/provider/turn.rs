//! Keep the native prompt, its callbacks, and its settlement under one turn.

use super::binding::CopilotBinding;
use super::prompt::run_prompt;
use crate::thread::CopilotThread;
use crate::turn::TurnReaderGuard;
use async_trait::async_trait;
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{
    InvocationScope, NativeTurnStart, ProviderError, ProviderErrorKind, ProviderOperation,
    TurnAddress, TurnResult,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::prompt::{PromptAdmission, PromptInvocation};
use forge_provider_runtime::running_operation::{self, RunningOperation};
use forge_provider_runtime::settlement::Settlement;
use forge_provider_runtime::turn_runner::{NativeTurnDriver, RetainedTurn, interrupt_outcome};
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::Mutex;

/// The turn a binding runs now. The binding drops it once the turn has settled.
pub(super) struct ActiveTurn {
    pub(super) scope: InvocationScope,
    /// The start operation, which knows whether the prompt may have reached Copilot.
    operation: Option<Arc<RunningOperation>>,
    settlement: Arc<Settlement>,
}

impl ActiveTurn {
    /// Wait until the stopped turn settles. A prompt that never reached Copilot left no work.
    pub(super) async fn settled(&self) -> Result<(), ProviderError> {
        let result = self.settlement.wait().await;
        let unsent = matches!(result, Err(ProviderError::InputNotConsumed(_)))
            || self
                .operation
                .as_ref()
                .is_some_and(|operation| !operation.changed());
        if unsent {
            return Ok(());
        }
        interrupt_outcome(result)
    }
}

/// Resources that a turn holds from its admission until its collection.
pub(super) struct CopilotTurn {
    pub(super) binding: Arc<CopilotBinding>,
    pub(super) thread: Arc<CopilotThread>,
    /// Whether the turn may start child agents, which it then waits for.
    pub(super) delegation: bool,
    callback_generation: u64,
    operation: Option<Arc<RunningOperation>>,
    reader: Mutex<Option<TurnReaderGuard>>,
    invocation: Mutex<Option<PromptInvocation>>,
}

impl CopilotTurn {
    /// Register the binding's active turn before its prompt can reach Copilot.
    ///
    /// The caller holds the binding's admission until it accepts the returned admission.
    pub(super) fn start(
        binding: &Arc<CopilotBinding>,
        thread: Arc<CopilotThread>,
        mut request: PromptRequest,
        delegation: bool,
        callback_generation: u64,
    ) -> Result<(PromptAdmission, Arc<RetainedTurn>), ProviderError> {
        let scope = request.scope.clone();
        let reader = binding.turn.activate(scope.clone()).map_err(|error| {
            failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::ExecutionActive,
            )
            .with_source(error)
        })?;
        let settlement = binding
            .settlements
            .reserve(&scope, request.input_coverage())?;
        if binding.repaired.load(Ordering::Acquire) {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::HistoryRepaired);
        }
        let operation = running_operation::current();
        let (admission, invocation) = PromptAdmission::new(request);
        let driver = Arc::new(Self {
            binding: binding.clone(),
            thread,
            delegation,
            callback_generation,
            operation: operation.clone(),
            reader: Mutex::new(Some(reader)),
            invocation: Mutex::new(Some(invocation)),
        });
        let address = TurnAddress {
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
            scope: scope.clone(),
        };
        let turn = match RetainedTurn::spawn(driver, binding.sink.clone(), address) {
            Ok(turn) => Arc::new(turn),
            Err(error) => {
                settlement.complete(Err(error.clone()), binding.sink.watermark());
                return Err(error);
            }
        };
        *binding.active.lock_unpoisoned() = Some(Arc::new(ActiveTurn {
            scope,
            operation,
            settlement: settlement.clone(),
        }));
        tokio::spawn(settle(binding.clone(), turn.clone(), settlement));
        Ok((admission, turn))
    }
}

#[async_trait]
impl NativeTurnDriver for CopilotTurn {
    async fn run(&self, start: NativeTurnStart) -> Result<TurnResult, ProviderError> {
        let (request, acceptance) = PromptInvocation::receive(&self.invocation).await?;
        let reader = self
            .reader
            .lock()
            .await
            .take()
            .expect("the turn runner runs a turn once");
        let scope = request.scope.clone();
        let result = running_operation::scope(
            self.operation.clone(),
            run_prompt(self, &reader, start, request, acceptance),
        )
        .await;
        self.binding
            .callbacks
            .release_turn_callbacks(&scope, self.callback_generation)
            .await;
        result
    }

    async fn interrupt(&self) -> Result<(), ProviderError> {
        self.binding.interrupt().await
    }

    /// Collect callbacks and stopped shell launches before the turn reports completion.
    async fn collect(&self) -> Result<(), ProviderError> {
        if self
            .operation
            .as_ref()
            .is_none_or(|operation| operation.changed())
        {
            self.binding.resumable.store(true, Ordering::Release);
        }
        let callbacks = &self.binding.callbacks;
        callbacks.revoke();
        callbacks.collect_callbacks().await;
        // A stopped turn's foreground shell launches stop their native tasks and publish the
        // inventory without them before this turn may report completion.
        if let Some(shell) = callbacks.shell() {
            shell.settle_revoked_launches().await;
        }
        callbacks.retire_all().await;
        Ok(())
    }
}

/// Release the binding for its next turn, then publish the settlement.
async fn settle(
    binding: Arc<CopilotBinding>,
    turn: Arc<RetainedTurn>,
    settlement: Arc<Settlement>,
) {
    let result = turn.join().await;
    let watermark = binding.sink.watermark();
    binding.active.lock_unpoisoned().take();
    settlement.complete(result, watermark);
}
