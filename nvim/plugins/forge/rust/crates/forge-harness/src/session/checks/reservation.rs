use crate::error::Result;
use crate::workspace_lock::{
    RepositoryAccess, RepositoryExecution, RepositoryReservation, RepositoryScope,
};
use std::{
    path::Path,
    sync::{Arc, Mutex},
};

/// Share a source writer's execution until its physical change is durably recorded.
#[derive(Clone, Debug)]
pub(crate) struct MutationReservation(Arc<Mutex<Option<CheckReservation>>>);

impl MutationReservation {
    /// Acquire independent write access before a source transaction can commit.
    pub(crate) fn acquire(root: &Path, workspace: &Path) -> Result<Self> {
        Self::acquire_scoped(root, workspace, None)
    }

    /// Borrow a caller's write reservation or acquire an independent reservation.
    pub(crate) fn acquire_scoped(
        root: &Path,
        workspace: &Path,
        scope: Option<&RepositoryScope>,
    ) -> Result<Self> {
        Ok(Self(Arc::new(Mutex::new(Some(
            CheckReservation::acquire_scoped(root, workspace, super::CheckPurpose::Edit, scope)?,
        )))))
    }

    /// Reject a revoked transaction before its next physical write.
    pub(crate) fn validate(&self) -> Result<()> {
        self.0
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("mutation reservation lock poisoned")
            })?
            .as_ref()
            .ok_or_else(|| {
                crate::error::HarnessError::Rejected(
                    "repository_scope_expired: mutation was already recorded".to_owned(),
                )
            })?
            .execution
            .validate()?;
        Ok(())
    }

    /// Release every retained copy after the session state commits the physical change record.
    pub(crate) fn recorded(&self) -> Result<()> {
        let mut reservation = self.0.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("mutation reservation lock poisoned")
        })?;
        if let Some(check_reservation) = reservation.as_ref() {
            check_reservation.published()?;
        }
        reservation.take();
        Ok(())
    }
}

/// Retain a check's source access through process collection and result publication.
#[derive(Debug)]
pub(crate) struct CheckReservation {
    execution: RepositoryExecution,
    _reservation: RepositoryReservation,
}

impl CheckReservation {
    /// Keep admitted ownership attached to each spawned process worker.
    pub(crate) fn process_owner(&self) -> Arc<dyn forge_process::process::ProcessOwner> {
        self.execution.process_owner()
    }

    /// Mark the retained result durable before releasing its source reservation.
    pub(crate) fn published(&self) -> Result<()> {
        Ok(self.execution.published()?)
    }

    /// Retain a publication failure independently of prunable display history.
    pub(crate) fn unresolved(&self, reason: String) -> Result<()> {
        Ok(self.execution.unresolved(reason)?)
    }

    /// Reserve shared read access for verification or exclusive write access for edits.
    pub(crate) fn acquire(
        root: &Path,
        workspace: &Path,
        purpose: super::CheckPurpose,
    ) -> Result<Self> {
        Self::acquire_scoped(root, workspace, purpose, None)
    }

    /// Suspend an existing caller while this check owns its descendant execution slot.
    pub(crate) fn acquire_scoped(
        root: &Path,
        workspace: &Path,
        purpose: super::CheckPurpose,
        scope: Option<&RepositoryScope>,
    ) -> Result<Self> {
        let access = match purpose {
            super::CheckPurpose::Verify => RepositoryAccess::Read,
            super::CheckPurpose::Edit => RepositoryAccess::Write,
        };
        let reservation = match scope {
            Some(scope) => scope.borrow(workspace, access)?,
            None => RepositoryReservation::acquire(root, workspace, access)?,
        };
        let execution = reservation.scope().enter(workspace, access)?;
        Ok(Self {
            execution,
            _reservation: reservation,
        })
    }
}
