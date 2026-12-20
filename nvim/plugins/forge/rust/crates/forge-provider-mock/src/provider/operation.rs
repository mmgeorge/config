use super::*;

#[derive(Clone, Copy)]
pub(super) enum NativeDispatch {
    Preparing,
    Dispatched,
}

enum OperationStage {
    Preparing,
    Dispatched,
    InterruptedBefore(OperationInterruption),
    InterruptedAfter(OperationInterruption),
    Completed,
}

#[derive(Clone)]
pub(super) struct MockOperation {
    pub(super) context: OperationContext,
    stage: Arc<std::sync::Mutex<OperationStage>>,
}

impl MockOperation {
    /// Retain native phase independently of a caller's observation future.
    pub(super) fn new(context: OperationContext) -> Self {
        Self {
            context,
            stage: Arc::new(std::sync::Mutex::new(OperationStage::Preparing)),
        }
    }

    /// Recheck a contended admission boundary before any native mutation.
    pub(super) fn admit(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let stage = self.stage.lock_unpoisoned();
        match *stage {
            OperationStage::Preparing => self.context.check_admission(operation),
            OperationStage::InterruptedBefore(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Admission,
                FailureDisposition::Unchanged,
            )),
            OperationStage::InterruptedAfter(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Observation,
                FailureDisposition::Uncertain,
            )),
            OperationStage::Dispatched | OperationStage::Completed => Ok(()),
        }
    }

    /// Linearize native handoff with deadline interruption under the same local phase lock.
    pub(super) fn dispatch(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let mut stage = self.stage.lock_unpoisoned();
        match *stage {
            OperationStage::Preparing => {
                self.context.check_admission(operation)?;
                *stage = OperationStage::Dispatched;
                Ok(())
            }
            OperationStage::InterruptedBefore(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Admission,
                FailureDisposition::Unchanged,
            )),
            OperationStage::InterruptedAfter(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Observation,
                FailureDisposition::Uncertain,
            )),
            OperationStage::Dispatched | OperationStage::Completed => Ok(()),
        }
    }

    /// Reject a live result when interruption has already scheduled binding invalidation.
    pub(super) fn finish(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let mut stage = self.stage.lock_unpoisoned();
        match *stage {
            OperationStage::InterruptedBefore(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Admission,
                FailureDisposition::Unchanged,
            )),
            OperationStage::InterruptedAfter(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Observation,
                FailureDisposition::Invalidated,
            )),
            OperationStage::Preparing | OperationStage::Dispatched | OperationStage::Completed => {
                *stage = OperationStage::Completed;
                Ok(())
            }
        }
    }

    /// Retain proof that native work completed before its result future was observed.
    pub(super) fn complete(&self) {
        *self.stage.lock_unpoisoned() = OperationStage::Completed;
    }

    /// Classify interruption from actual native phase without manufacturing negative delivery proof.
    pub(super) fn interrupt(
        &self,
        reason: OperationInterruption,
        operation: ProviderOperation,
    ) -> (ProviderError, NativeDispatch) {
        let mut stage = self.stage.lock_unpoisoned();
        let (phase, disposition, dispatched) = match *stage {
            OperationStage::Preparing | OperationStage::InterruptedBefore(_) => {
                *stage = OperationStage::InterruptedBefore(reason);
                (
                    ProviderPhase::Admission,
                    FailureDisposition::Unchanged,
                    NativeDispatch::Preparing,
                )
            }
            OperationStage::Dispatched | OperationStage::InterruptedAfter(_) => {
                *stage = OperationStage::InterruptedAfter(reason);
                let disposition = if matches!(
                    operation,
                    ProviderOperation::Inspect
                        | ProviderOperation::ModelList
                        | ProviderOperation::SkillList
                        | ProviderOperation::McpList
                        | ProviderOperation::GetTodos
                        | ProviderOperation::TerminalList
                ) {
                    FailureDisposition::Unchanged
                } else {
                    FailureDisposition::Uncertain
                };
                (
                    ProviderPhase::Observation,
                    disposition,
                    NativeDispatch::Dispatched,
                )
            }
            OperationStage::Completed => (
                ProviderPhase::Observation,
                FailureDisposition::Uncertain,
                NativeDispatch::Preparing,
            ),
        };
        (reason.failure(operation, phase, disposition), dispatched)
    }
}

pub(super) struct MockOperations {
    pub(super) identities: Arc<IdentityRegistry>,
    pub(super) thread_open: Store<SessionRequestIdentity, OpenedSession>,
    pub(super) thread_configure: Store<(BindingId, SessionConfiguration), ConfiguredSession>,
    pub(super) thread_fork: Store<SessionForkRequest, ProviderForkResult>,
    pub(super) thread_fork_open: Store<(ForkSource, SessionRequestIdentity), ForkOutcome>,
    pub(super) thread_compact:
        Store<(BindingId, CompactionRequest), forge_provider_api::CompactionResult>,
    pub(super) thread_close: Store<BindingId, ()>,
    pub(super) cancel: Store<(BindingId, CancelRequest), TurnInterruptResult>,
    pub(super) turn_start: Store<(BindingId, PromptRequestIdentity), InputAcceptance>,
    pub(super) turn_steer: Store<(BindingId, SteeringRequestIdentity), SteeringAcceptance>,
    pub(super) input_retract: Store<(BindingId, InputRetractRequest), InputRetractOutcome>,
    pub(super) thread_rewind: Store<(BindingId, forge_provider_api::ThreadRewindRequest), ()>,
    pub(super) shutdown: Store<(), ()>,
    pub(super) model_list: Store<QueryContext, Vec<ProviderModel>>,
    pub(super) skill_list: Store<QueryContext, Vec<forge_provider_api::catalog::SkillDefinition>>,
    pub(super) mcp_list: Store<McpQuery, Vec<forge_provider_api::catalog::McpDefinition>>,
    pub(super) terminal_list: Store<BindingId, forge_provider_api::terminal::TerminalInventory>,
    pub(super) terminal_terminate: Store<(BindingId, forge_provider_api::terminal::TerminalId), ()>,
}

impl MockOperations {
    /// Create typed operation domains sharing one immutable identity namespace.
    pub(super) fn new() -> Self {
        let identities = Arc::new(IdentityRegistry::new());
        Self {
            thread_open: Store::registered(identities.clone()),
            thread_configure: Store::registered(identities.clone()),
            thread_fork: Store::registered(identities.clone()),
            thread_fork_open: Store::registered(identities.clone()),
            thread_compact: Store::registered(identities.clone()),
            thread_close: Store::registered(identities.clone()),
            cancel: Store::registered(identities.clone()),
            turn_start: Store::registered(identities.clone()),
            turn_steer: Store::registered(identities.clone()),
            input_retract: Store::registered(identities.clone()),
            thread_rewind: Store::registered(identities.clone()),
            shutdown: Store::registered(identities.clone()),
            model_list: Store::registered(identities.clone()),
            skill_list: Store::registered(identities.clone()),
            mcp_list: Store::registered(identities.clone()),
            terminal_list: Store::registered(identities.clone()),
            terminal_terminate: Store::registered(identities.clone()),
            identities,
        }
    }

    /// Join retained workers after native resources close; serialized shutdown observers cannot join each other.
    pub(super) async fn join_all_except(
        &self,
        excluded: &OperationId,
    ) -> Result<(), ProviderError> {
        let mut failures = Vec::new();
        if let Err(error) = self.thread_open.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_configure.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_fork.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_fork_open.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_compact.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_close.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.cancel.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.turn_start.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.turn_steer.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.input_retract.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.thread_rewind.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.model_list.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.skill_list.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.mcp_list.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminal_list.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminal_terminate.join_all_except(excluded).await {
            failures.push(error);
        }
        match failures.split_first() {
            None => Ok(()),
            Some((first, [])) => Err(first.clone()),
            Some((first, rest)) => Err(ProviderError::Combined {
                primary: Box::new(first.clone()),
                secondary: rest.to_vec(),
            }),
        }
    }
}
