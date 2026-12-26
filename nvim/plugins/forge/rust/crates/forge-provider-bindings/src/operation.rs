//! Control native work independently of host event logging.
use forge_provider_api::{
    OperationCancellation, OperationCancellationSource, OperationContext, OperationId,
    ProviderError, ProviderErrorKind, ProviderOperation,
};
use std::time::Duration;

/// Get the deadline the host grants one provider operation before it observes uncertainty.
fn operation_timeout(operation: ProviderOperation) -> Option<Duration> {
    match operation {
        // Some native protocols acknowledge acceptance only when generation ends.
        ProviderOperation::TurnStart | ProviderOperation::TurnSteer => None,
        ProviderOperation::TurnInterrupt => Some(Duration::from_secs(30)),
        ProviderOperation::ThreadClose | ProviderOperation::Shutdown => {
            Some(Duration::from_secs(120))
        }
        ProviderOperation::ThreadOpen
        | ProviderOperation::ThreadConfigure
        | ProviderOperation::Inspect
        | ProviderOperation::UsageRead
        | ProviderOperation::ModelList
        | ProviderOperation::SkillList
        | ProviderOperation::McpList
        | ProviderOperation::GetTodos
        | ProviderOperation::TerminalList => Some(Duration::from_secs(30)),
        // These existing limits still require a separate policy decision.
        // They are neither generation nor discovery/whole-binding cleanup operations.
        ProviderOperation::ThreadFork
        | ProviderOperation::ThreadCompact
        | ProviderOperation::ThreadRewind
        | ProviderOperation::TerminalTerminate => Some(Duration::from_secs(120)),
    }
}

/// Own an operation's immutable deadline and cancellation context and explicit cancellation source.
/// Dropping this control does not cancel the operation; its adapter retains admitted work.
pub struct OperationControl {
    operation: ProviderOperation,
    context: OperationContext,
    cancellation: OperationCancellationSource,
}

impl OperationControl {
    /// Create a fresh host operation before retaining its asynchronous worker.
    pub fn fresh(operation: ProviderOperation) -> Result<Self, ProviderError> {
        let id = OperationId::new(uuid::Uuid::new_v4().to_string())?;
        Self::new(operation, id)
    }

    /// Create native collection owned beyond the enclosing operation's response.
    /// The exchange owner or tool watchdog owns reporting and retains this worker through
    /// settlement. Do not use this for a standalone cancellation wait.
    pub fn cancellation_collection() -> Result<Self, ProviderError> {
        let id = OperationId::new(uuid::Uuid::new_v4().to_string())?;
        let (cancellation, cancelled) = OperationCancellation::channel();
        Ok(Self {
            operation: ProviderOperation::TurnInterrupt,
            context: OperationContext::unbounded(id, cancelled),
            cancellation,
        })
    }

    /// Retain a stable host identity for retries of the same original operation.
    pub fn new(operation: ProviderOperation, id: OperationId) -> Result<Self, ProviderError> {
        let timeout = operation_timeout(operation);
        let (cancellation, cancelled) = OperationCancellation::channel();
        let context = match timeout {
            Some(timeout) => OperationContext::new(id, timeout, cancelled)
                .map_err(|_| ProviderError::failure(operation, ProviderErrorKind::Rejected))?,
            None => OperationContext::unbounded(id, cancelled),
        };
        Ok(Self {
            operation,
            context,
            cancellation,
        })
    }

    /// Get the normalized operation associated with this retained identity.
    pub fn operation(&self) -> ProviderOperation {
        self.operation
    }

    /// Get the same context for the retained worker and every caller waiting for a retry.
    pub fn context(&self) -> OperationContext {
        self.context.clone()
    }

    /// Request explicit interruption without dropping the worker or claiming non-consumption.
    pub fn cancel(&self) {
        self.cancellation.cancel();
    }
}
