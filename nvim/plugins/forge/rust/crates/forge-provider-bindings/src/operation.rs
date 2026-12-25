//! Control native work independently of host event logging.
use forge_provider_api::{
    OperationCancellation, OperationCancellationSource, OperationContext, OperationId,
    ProviderError, ProviderErrorKind, ProviderOperation,
};
use forge_thread_identity::{ThreadScope, ThreadIdentity};
use std::time::Duration;

#[derive(Debug)]
struct RegistryLockError;

impl std::fmt::Display for RegistryLockError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("provider operation registry lock is poisoned")
    }
}

impl std::error::Error for RegistryLockError {}

/// Retain exact request identity and generation for operation-scoped native warnings.
#[derive(Default)]
pub struct OperationRegistry {
    records: std::sync::Mutex<std::collections::HashMap<OperationId, RegisteredOperation>>,
}
impl OperationRegistry {
    /// Register the original request before native work is polled; reject identity reassignment.
    pub fn register(
        &self,
        id: OperationId,
        scope: forge_provider_api::EventScope,
        binding: Option<forge_provider_api::BindingId>,
    ) -> Result<(), ProviderError> {
        let mut records = self
            .records
            .lock()
            .map_err(|_| operation_registry_lock_failure())?;
        if let Some(original) = records.get(&id) {
            if original.scope == scope && (original.binding == binding || binding.is_none()) {
                return Ok(());
            }
            return Err(operation_ownership_failure());
        }
        records.insert(id, RegisteredOperation { scope, binding });
        Ok(())
    }
    /// Attach the returned generation only to the exact request which opened it.
    pub fn bind_open(
        &self,
        id: &OperationId,
        binding: forge_provider_api::BindingId,
    ) -> Result<(), ProviderError> {
        self.bind_open_owner(id, binding, None)
    }

    /// Transfer a live fork to the operation registered for its exact target owner.
    pub fn bind_fork_open(
        &self,
        id: &OperationId,
        binding: &forge_provider_api::SessionBinding,
    ) -> Result<(), ProviderError> {
        let owner = ThreadIdentity::from_thread_id(&binding.thread_id)
            .map_err(|_| operation_ownership_failure())?;
        self.bind_open_owner(id, binding.id.clone(), Some(&owner))
    }

    fn bind_open_owner(
        &self,
        id: &OperationId,
        binding: forge_provider_api::BindingId,
        owner: Option<&ThreadIdentity>,
    ) -> Result<(), ProviderError> {
        let mut records = self
            .records
            .lock()
            .map_err(|_| operation_registry_lock_failure())?;
        let original = records
            .get_mut(id)
            .ok_or_else(|| operation_ownership_failure())?;
        if owner.is_some_and(|owner| original.scope.thread() != *owner)
            || original
                .binding
                .as_ref()
                .is_some_and(|original| original != &binding)
        {
            return Err(operation_ownership_failure());
        }
        original.binding = Some(binding);
        Ok(())
    }
    /// Resolve only a registered operation under its original owner and binding generation.
    pub(crate) fn resolve(
        &self,
        id: &OperationId,
        binding: &forge_provider_api::BindingId,
        owner: &ThreadIdentity,
    ) -> Result<forge_provider_api::EventScope, forge_provider_api::events::EventSendError>
    {
        let records = self
            .records
            .lock()
            .map_err(|_| operation_warning_lock_failure())?;
        let original = records
            .get(id)
            .ok_or_else(|| operation_warning_conflict())?;
        if original.binding.as_ref() != Some(binding) || original.scope.thread() != *owner {
            return Err(operation_warning_conflict());
        }
        Ok(forge_provider_api::EventScope::SessionOperation {
            thread_id: forge_provider_api::ThreadId::from(owner.clone()),
            operation_id: id.clone(),
        })
    }
}
struct RegisteredOperation {
    scope: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
}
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
        | ProviderOperation::InputRetract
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

/// Reject operation identity reassignment before dispatch.
#[track_caller]
fn operation_ownership_failure() -> ProviderError {
    ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict())
}
/// Reject an unregistered, foreign, or retired-generation operation warning.
#[track_caller]
fn operation_warning_conflict() -> forge_provider_api::events::EventSendError {
    forge_provider_api::events::EventSendError::Execution(
        forge_provider_api::ExecutionError::ownership_conflict(),
    )
}

fn operation_registry_lock_failure() -> ProviderError {
    ProviderError::failure(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
        .with_source(RegistryLockError)
}

fn operation_warning_lock_failure() -> forge_provider_api::events::EventSendError {
    forge_provider_api::events::EventSendError::transport(RegistryLockError)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn registry_poisoning_keeps_a_distinct_runtime_cause() {
        let registry = std::sync::Arc::new(OperationRegistry::default());
        let poisoned = std::sync::Arc::clone(&registry);
        let _ = std::thread::spawn(move || {
            let _guard = poisoned.records.lock().expect("registry starts unpoisoned");
            panic!("registry lock holder failed");
        })
        .join();

        let error = registry
            .register(
                OperationId::new("op-1".to_owned()).expect("operation identity is valid"),
                forge_provider_api::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::new("thread-1").unwrap(),
                },
                None,
            )
            .expect_err("poisoned registry rejects registration");
        assert!(
            std::iter::successors(
                Some(&error as &(dyn std::error::Error + 'static)),
                |error| { (*error).source() }
            )
            .any(|cause| cause.downcast_ref::<RegistryLockError>().is_some())
        );
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderErrorKind::Runtime
        );
    }
}
