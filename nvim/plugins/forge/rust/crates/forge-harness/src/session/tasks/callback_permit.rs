use std::sync::{Arc, Mutex, MutexGuard};

use crate::error::{Context, HarnessError, Result, ensure};

use super::SessionTasks;
use crate::task::{TaskId, TaskPermit};

/// Share the latest task revision and terminal request status across one turn's callbacks.
#[derive(Debug)]
pub(crate) struct TaskCallbackState {
    permit: Mutex<TaskPermit>,
    sealed: Mutex<bool>,
}

impl TaskCallbackState {
    /// Start a turn with the selected task revision.
    pub(crate) fn new(permit: TaskPermit) -> Self {
        Self {
            permit: Mutex::new(permit),
            sealed: Mutex::new(false),
        }
    }

    /// Read the task revision accepted by this turn.
    pub(crate) fn permit(&self) -> Result<TaskPermit> {
        Ok(self.lock_permit()?.clone())
    }

    fn lock_permit(&self) -> Result<MutexGuard<'_, TaskPermit>> {
        self.permit
            .lock()
            .map_err(|_| HarnessError::Poisoned("task callback permit lock poisoned"))
    }

    fn lock_seal(&self) -> Result<MutexGuard<'_, bool>> {
        self.sealed
            .lock()
            .map_err(|_| HarnessError::Poisoned("task callback seal lock poisoned"))
    }
}

/// Check the task revision that admitted a provider callback across asynchronous waits.
///
/// A task change can revoke this permit. Permission rules are checked separately on each request.
#[derive(Clone)]
pub(crate) struct TaskCallbackPermit {
    tasks: Arc<SessionTasks>,
    permit: Option<TaskPermit>,
    state: Option<Arc<TaskCallbackState>>,
    generation: Option<u64>,
}

impl TaskCallbackPermit {
    /// Bind the selected task revision to the session that admitted the callback.
    pub(crate) fn capture(
        tasks: Arc<SessionTasks>,
        permit: Option<TaskPermit>,
        state: Option<Arc<TaskCallbackState>>,
        generation: Option<u64>,
    ) -> Self {
        Self {
            tasks,
            permit,
            state,
            generation,
        }
    }

    /// Admit mutations while this turn has no terminal request.
    pub(crate) fn admit_mutation(&self) -> Result<()> {
        if let Some(state) = &self.state {
            ensure!(
                !*state.lock_seal()?,
                "This invocation has a pending terminal request. Finish the response; new mutations require a new turn."
            );
        }
        Ok(())
    }

    /// Record terminal intent and close mutation admission while the task stays current.
    pub(crate) fn seal_mutations<T>(&self, record: impl FnOnce() -> Result<T>) -> Result<T> {
        // Hold the task mutation gate before the seal so a task change cannot race with this write.
        self.while_current(|| {
            let state = self
                .state
                .as_ref()
                .context("turn has no task callback state")?;
            let mut sealed = state.lock_seal()?;
            ensure!(
                !*sealed,
                "a terminal request is already pending for this invocation"
            );
            let result = record()?;
            *sealed = true;
            Ok(result)
        })
    }

    /// Check that the callback still addresses the session that admitted it.
    pub(crate) fn belongs_to(&self, tasks: &Arc<SessionTasks>) -> bool {
        Arc::ptr_eq(&self.tasks, tasks)
    }

    /// Get the task originally selected for this callback.
    pub(crate) fn task_id(&self) -> Option<&TaskId> {
        self.permit.as_ref().map(TaskPermit::task_id)
    }

    /// Borrow the session tasks that admitted this callback.
    pub(crate) fn tasks(&self) -> &SessionTasks {
        &self.tasks
    }

    /// Borrow the original permit for identifying a replacement task.
    pub(crate) fn captured_permit(&self) -> Option<&TaskPermit> {
        self.permit.as_ref()
    }

    /// Read the revision advanced by this turn, or the one captured before the turn.
    pub(crate) fn current_permit(&self) -> Result<Option<TaskPermit>> {
        match &self.state {
            Some(state) => state.permit().map(Some),
            None => Ok(self.permit.clone()),
        }
    }

    /// Adopt a task revision produced by this turn's committed operation.
    pub(crate) fn advance(&self, next: TaskPermit) -> Result<()> {
        let state = self
            .state
            .as_ref()
            .context("turn has no task callback state")?;
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        self.tasks.with_task_callback(generation, Some(&next), || {
            let mut current = state.lock_permit()?;
            ensure!(
                current.same_turn(&next),
                "the invocation belongs to an older task turn revision"
            );
            *current = next.clone();
            Ok(())
        })
    }

    /// Validate the task or absence of one without requiring a provider acknowledgement.
    pub(crate) fn validate_scope(&self) -> Result<()> {
        self.while_current(|| Ok(()))
    }

    /// Run a synchronous operation under the captured task revision.
    pub(crate) fn while_current<T>(&self, operation: impl FnOnce() -> Result<T>) -> Result<T> {
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        let permit = self.current_permit()?;
        self.tasks
            .with_task_callback(generation, permit.as_ref(), operation)
    }
}
