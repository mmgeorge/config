//! Retain a native worker until its completion has been joined.

use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
};
use std::{future::Future, sync::Arc};
use tokio::{sync::Mutex, task::JoinHandle};

/// Keep the original native worker owned across cancelled and repeated collection waits.
pub struct RetainedTask<T = ()> {
    state: Mutex<TaskState<T>>,
    operation: ProviderOperation,
}

enum TaskState<T> {
    Running(JoinHandle<Result<T, ProviderError>>),
    Collected(Result<T, ProviderError>),
}

impl<T> RetainedTask<T> {
    /// Create the sole retained owner of a spawned native worker.
    pub fn new(operation: ProviderOperation, task: JoinHandle<Result<T, ProviderError>>) -> Self {
        Self {
            state: Mutex::new(TaskState::Running(task)),
            operation,
        }
    }

    /// Return the owned worker or install a retry after a finished attempt failed.
    /// A prior failure remains available to callers reporting both attempts.
    pub async fn acquire(
        slot: &Mutex<Option<Arc<Self>>>,
        operation: ProviderOperation,
        work: impl Future<Output = Result<T, ProviderError>> + Send + 'static,
    ) -> (Arc<Self>, Option<ProviderError>)
    where
        T: Clone + Send + 'static,
    {
        let mut slot = slot.lock().await;
        let previous = match slot.as_ref() {
            Some(task) if task.is_finished() => task.join().await.err(),
            _ => None,
        };
        if previous.is_some() {
            slot.take();
        }
        let task = slot
            .get_or_insert_with(|| Arc::new(Self::new(operation, tokio::spawn(work))))
            .clone();
        (task, previous)
    }

    /// Check completion without taking ownership from an active collector.
    pub fn is_finished(&self) -> bool {
        self.state.try_lock().is_ok_and(|state| match &*state {
            TaskState::Running(task) => task.is_finished(),
            TaskState::Collected(_) => true,
        })
    }

    /// Join the same worker across cancelled waiters and retain its normalized result.
    pub async fn join(&self) -> Result<T, ProviderError>
    where
        T: Clone,
    {
        let mut state = self.state.lock().await;
        let result = match &mut *state {
            TaskState::Running(task) => task.await.unwrap_or_else(|_| {
                Err(ProviderError::from(
                    ProviderOperationError::new(self.operation, ProviderErrorKind::Runtime)
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                ))
            }),
            TaskState::Collected(result) => return result.clone(),
        };
        *state = TaskState::Collected(result.clone());
        result
    }
}
