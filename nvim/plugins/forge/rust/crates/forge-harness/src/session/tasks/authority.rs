use crate::error::{Context, Result, ensure};
use std::sync::Arc;

use super::{SessionTaskController, TaskId, TaskPermit};

/// Share the current task permit and terminal seal across one invocation's callbacks.
#[derive(Debug)]
pub(crate) struct TaskAuthorityProgress {
    current: std::sync::Mutex<TaskPermit>,
    admission: std::sync::Mutex<MutationAdmission>,
}

/// Keep terminal sealing separate from task revocation and provider collection.
#[derive(Debug, Default)]
enum MutationAdmission {
    #[default]
    Open,
    Sealed,
}

impl TaskAuthorityProgress {
    pub(crate) fn new(permit: TaskPermit) -> Self {
        Self {
            current: std::sync::Mutex::new(permit),
            admission: std::sync::Mutex::default(),
        }
    }
    pub(crate) fn permit(&self) -> Result<TaskPermit> {
        Ok(self
            .current
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("task authority progress lock poisoned")
            })?
            .clone())
    }
}

/// Preserves the task contract that admitted a provider callback across asynchronous waits.
///
/// Task authority fences task generation, permit, and terminal sealing only. Permission rules
/// are evaluated per request by the approval coordinator, so a rule change, from this session or
/// any other writer of the shared document, never revokes a task commit.
#[derive(Clone)]
pub(crate) struct TaskAuthority {
    controller: Arc<SessionTaskController>,
    permit: Option<TaskPermit>,
    progress: Option<Arc<TaskAuthorityProgress>>,
    generation: Option<u64>,
}

impl TaskAuthority {
    /// Admit new work only while this invocation has no terminal request.
    pub(crate) fn admit_mutation(&self) -> Result<()> {
        if let Some(progress) = &self.progress {
            let state = progress.admission.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("mutation admission lock poisoned")
            })?;
            ensure!(
                matches!(*state, MutationAdmission::Open),
                "This invocation has a pending terminal request. Finish the response; new mutations require a new turn."
            );
        }
        Ok(())
    }

    /// Record terminal intent and close mutation admission under one serialized boundary.
    pub(crate) fn seal_mutations<T>(&self, record: impl FnOnce() -> Result<T>) -> Result<T> {
        // Take the task gate before the seal so revocation cannot race with recording intent.
        self.commit(|| {
            let progress = self
                .progress
                .as_ref()
                .context("invocation mutation admission is missing")?;
            let mut state = progress.admission.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("mutation admission lock poisoned")
            })?;
            ensure!(
                matches!(*state, MutationAdmission::Open),
                "a terminal request is already pending for this invocation"
            );
            let result = record()?;
            *state = MutationAdmission::Sealed;
            Ok(result)
        })
    }

    /// Check that a callback is being committed by the exact session task controller that admitted it.
    pub(crate) fn belongs_to(&self, controller: &Arc<SessionTaskController>) -> bool {
        Arc::ptr_eq(&self.controller, controller)
    }

    /// Get the captured task attribution without granting authority to a replacement task.
    pub(crate) fn task_id(&self) -> Option<&TaskId> {
        self.permit.as_ref().map(TaskPermit::task_id)
    }

    /// Bind captured task state to the session controller that admitted it.
    pub(crate) fn capture(
        controller: Arc<SessionTaskController>,
        permit: Option<TaskPermit>,
        progress: Option<Arc<TaskAuthorityProgress>>,
        generation: Option<u64>,
    ) -> Self {
        Self {
            controller,
            permit,
            progress,
            generation,
        }
    }

    pub(crate) fn current_permit(&self) -> Result<Option<TaskPermit>> {
        self.progress
            .as_ref()
            .map(|progress| progress.permit())
            .transpose()
            .map(|permit| permit.or_else(|| self.permit.clone()))
    }

    /// Adopt only the revision this invocation's own live owner commit produced.
    ///
    /// The session owner calls this in the same step as the commit, so no later owner step,
    /// such as sealing an acceptance of the committed revision, can observe the new task
    /// revision while this invocation still holds the one before it.
    pub(crate) fn advance(&self, next: TaskPermit) -> Result<()> {
        let progress = self
            .progress
            .as_ref()
            .context("invocation has no task authority progress")?;
        let previous = progress.permit()?;
        ensure!(
            previous.receipt() == next.receipt(),
            "live task authority changed observation generation"
        );
        let controller = &self.controller;
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        controller.with_callback_authority(generation, Some(&next), || {
            let mut current = progress.current.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("task authority progress lock poisoned")
            })?;
            ensure!(
                current.receipt() == next.receipt(),
                "task authority advancement lost its invocation"
            );
            *current = next.clone();
            Ok(())
        })
    }

    /// Fence task and taskless scopes without imposing an entry-acknowledgment policy.
    pub(crate) fn validate_scope(&self) -> Result<()> {
        self.commit(|| Ok(()))
    }

    /// Validate under the shared task gate and perform only a short synchronous commit.
    pub(crate) fn commit<T>(&self, commit: impl FnOnce() -> Result<T>) -> Result<T> {
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        let permit = self.current_permit()?;
        self.controller
            .with_callback_authority(generation, permit.as_ref(), commit)
    }
}
