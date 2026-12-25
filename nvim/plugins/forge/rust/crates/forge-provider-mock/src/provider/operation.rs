use super::*;

enum OperationStage {
    Waiting,
    Started,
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
            stage: Arc::new(std::sync::Mutex::new(OperationStage::Waiting)),
        }
    }

    /// Recheck a contended admission boundary before any native mutation.
    pub(super) fn check_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let stage = self.stage.lock_unpoisoned();
        self.check_stage(&stage, operation)
    }

    /// Start native work under the same lock used by interruption.
    pub(super) fn start(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let mut stage = self.stage.lock_unpoisoned();
        self.check_stage(&stage, operation)?;
        if matches!(*stage, OperationStage::Waiting) {
            *stage = OperationStage::Started;
        }
        Ok(())
    }

    fn check_stage(
        &self,
        stage: &OperationStage,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        match *stage {
            OperationStage::Waiting => self.context.check_admission(operation),
            OperationStage::InterruptedBefore(reason) => Err(reason.failure(
                operation,
                ProviderPhase::Admission,
                FailureDisposition::Unchanged,
            )),
            OperationStage::InterruptedAfter(reason) => Err(reason.failure(
                operation,
                ProviderPhase::ReadingResult,
                FailureDisposition::Uncertain,
            )),
            OperationStage::Started | OperationStage::Completed => Ok(()),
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
                ProviderPhase::ReadingResult,
                FailureDisposition::Invalidated,
            )),
            OperationStage::Waiting | OperationStage::Started | OperationStage::Completed => {
                *stage = OperationStage::Completed;
                Ok(())
            }
        }
    }

    /// Retain proof that native work completed before its result future was observed.
    pub(super) fn complete(&self) {
        *self.stage.lock_unpoisoned() = OperationStage::Completed;
    }

    /// Report the interruption and whether started native work may need cleanup.
    pub(super) fn interrupt(
        &self,
        reason: OperationInterruption,
        operation: ProviderOperation,
    ) -> (ProviderError, bool) {
        let mut stage = self.stage.lock_unpoisoned();
        let (phase, disposition, needs_cleanup) = match *stage {
            OperationStage::Waiting | OperationStage::InterruptedBefore(_) => {
                *stage = OperationStage::InterruptedBefore(reason);
                (
                    ProviderPhase::Admission,
                    FailureDisposition::Unchanged,
                    false,
                )
            }
            OperationStage::Started | OperationStage::InterruptedAfter(_) => {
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
                    ProviderPhase::ReadingResult,
                    disposition,
                    true,
                )
            }
            OperationStage::Completed => (
                ProviderPhase::ReadingResult,
                FailureDisposition::Uncertain,
                false,
            ),
        };
        (reason.failure(operation, phase, disposition), needs_cleanup)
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
        macro_rules! join_operations {
            ($($store:ident),+ $(,)?) => {
                $(
                    if let Err(error) = self.$store.join_all_except(excluded).await {
                        failures.push(error);
                    }
                )+
            };
        }
        join_operations!(
            thread_open,
            thread_configure,
            thread_fork,
            thread_fork_open,
            thread_compact,
            thread_close,
            cancel,
            turn_start,
            turn_steer,
            input_retract,
            thread_rewind,
            model_list,
            skill_list,
            mcp_list,
            terminal_list,
            terminal_terminate,
        );
        finish_shutdown(failures)
    }
}

pub(super) fn finish_shutdown(failures: Vec<ProviderError>) -> Result<(), ProviderError> {
    let mut failures = failures.into_iter();
    let Some(primary) = failures.next() else {
        return Ok(());
    };
    if failures.len() == 0 {
        return Err(primary);
    }
    Err(ProviderError::Combined {
        primary: Box::new(primary),
        secondary: failures.collect(),
    })
}
