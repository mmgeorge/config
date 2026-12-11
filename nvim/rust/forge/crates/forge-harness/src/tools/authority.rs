use anyhow::{Context, Result, ensure};
use std::sync::Arc;

use crate::task::{SessionTaskController, TaskPermit};

/// Share only owner-confirmed revision advancement within one immutable invocation.
#[derive(Debug)]
pub(crate) struct TaskAuthorityProgress {
    current: std::sync::Mutex<TaskPermit>,
    admission: Arc<std::sync::Mutex<MutationAdmission>>,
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
            admission: Arc::default(),
        }
    }
    pub(crate) fn permit(&self) -> Result<TaskPermit> {
        Ok(self
            .current
            .lock()
            .map_err(|_| anyhow::anyhow!("task authority progress lock poisoned"))?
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
    controller: Option<Arc<SessionTaskController>>,
    permit: Option<TaskPermit>,
    progress: Option<Arc<TaskAuthorityProgress>>,
    admission: Option<Arc<std::sync::Mutex<MutationAdmission>>>,
    generation: Option<u64>,
}

impl TaskAuthority {
    /// Admit new work only while this invocation has no terminal request.
    pub(crate) fn admit_mutation(&self) -> Result<()> {
        if let Some(admission) = &self.admission {
            let state = admission
                .lock()
                .map_err(|_| anyhow::anyhow!("mutation admission lock poisoned"))?;
            ensure!(
                matches!(*state, MutationAdmission::Open),
                "This invocation has a pending terminal request. Finish the response; new mutations require a new turn."
            );
        }
        Ok(())
    }

    /// Record terminal intent and close mutation admission under one serialized boundary.
    pub(crate) fn seal_mutations<T>(&self, record: impl FnOnce() -> Result<T>) -> Result<T> {
        self.with_task_gate(|| {
            let admission = self
                .admission
                .as_ref()
                .context("invocation mutation admission is missing")?;
            let mut state = admission
                .lock()
                .map_err(|_| anyhow::anyhow!("mutation admission lock poisoned"))?;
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
        self.controller
            .as_ref()
            .is_some_and(|captured| Arc::ptr_eq(captured, controller))
    }

    /// Get the captured task attribution without granting authority to a replacement task.
    pub(crate) fn task_id(&self) -> Option<&crate::task::TaskId> {
        self.permit.as_ref().map(TaskPermit::task_id)
    }

    pub(crate) fn capture(context: &super::ControlTurnContext) -> Option<Self> {
        context.task_controller.as_ref().map(|_| Self {
            controller: context.task_controller.clone(),
            permit: context.task_permit.clone(),
            progress: context.task_authority_progress.clone(),
            admission: context
                .task_authority_progress
                .as_ref()
                .map(|progress| progress.admission.clone()),
            generation: context.task_generation,
        })
    }

    pub(crate) fn current_permit(&self) -> Result<Option<TaskPermit>> {
        self.progress
            .as_ref()
            .map(|progress| progress.permit())
            .transpose()
            .map(|permit| permit.or_else(|| self.permit.clone()))
    }

    /// Capture the last owner-confirmed permit without following later parent advancement.
    #[cfg(test)]
    pub(crate) fn snapshot(&self) -> Result<Self> {
        let mut snapshot = self.clone();
        snapshot.permit = self.current_permit()?;
        snapshot.progress = None;
        Ok(snapshot)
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
        let controller = self
            .controller
            .as_ref()
            .context("task authority has no controller")?;
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        controller.with_callback_authority(generation, Some(&next), || {
            let mut current = progress
                .current
                .lock()
                .map_err(|_| anyhow::anyhow!("task authority progress lock poisoned"))?;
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

    /// Commit typed provider control under the same atomic task authority.
    pub(crate) fn commit_control<T>(
        &self,
        commit: impl FnOnce() -> std::result::Result<T, crate::provider::ProviderError>,
    ) -> std::result::Result<T, crate::provider::ProviderError> {
        // Keep callback errors as values inside the existing gate. Only the
        // authority layer's own legacy validation failures cross its adapter.
        self.commit(|| Ok(commit())).map_err(|source| {
            crate::provider::lifecycle_error::classify(
                forge_provider_api::error::ProviderOperation::TurnStart,
                source,
            )
        })?
    }

    /// Run a short synchronous section while the admitting task generation and permit remain current.
    fn with_task_gate<T>(&self, section: impl FnOnce() -> Result<T>) -> Result<T> {
        let controller = self
            .controller
            .as_ref()
            .context("task callback has no session controller")?;
        let generation = self
            .generation
            .context("task callback generation was not captured")?;
        let permit = self
            .progress
            .as_ref()
            .map(|progress| progress.permit())
            .transpose()?
            .or_else(|| self.permit.clone());
        controller.with_callback_authority(generation, permit.as_ref(), section)
    }

    /// Fence a new permission request by its task alone.
    ///
    /// The approval coordinator evaluates the request against the rules current when it arrives.
    pub(crate) fn validate_task_for_new_request(&self) -> Result<()> {
        self.with_task_gate(|| Ok(()))
    }

    /// Validate under the shared task gate and perform only a short synchronous commit.
    pub(crate) fn commit<T>(&self, commit: impl FnOnce() -> Result<T>) -> Result<T> {
        self.with_task_gate(commit)
    }
}

#[cfg(test)]
mod test {
    use super::*;

    /// Sealing rejects new mutations, including snapshots, without revoking settlement authority.
    #[test]
    fn terminal_seal_preserves_observation_and_rejects_new_mutation() -> Result<()> {
        let (_root, _store, controller) = SessionTaskController::test_goal();
        let mut context =
            super::super::ControlTurnContext::inactive(crate::provider::PromptMode::Chat);
        context.bind_test_task_controller(controller);
        let authority = TaskAuthority::capture(&context).unwrap();
        let snapshot = authority.snapshot()?;
        authority.admit_mutation()?;
        let mut recorded = false;
        authority.seal_mutations(|| {
            recorded = true;
            Ok(())
        })?;
        assert!(recorded);
        assert!(authority.admit_mutation().is_err());
        assert!(snapshot.admit_mutation().is_err());
        authority.validate_scope()?;
        snapshot.validate_scope()?;
        assert!(authority.seal_mutations(|| Ok(())).is_err());
        Ok(())
    }

    /// Failed request recording leaves subsequent mutation admission available.
    #[test]
    fn rejected_terminal_record_does_not_seal_mutations() -> Result<()> {
        let (_root, _store, controller) = SessionTaskController::test_goal();
        let mut context =
            super::super::ControlTurnContext::inactive(crate::provider::PromptMode::Chat);
        context.bind_test_task_controller(controller);
        let authority = TaskAuthority::capture(&context).unwrap();
        assert!(
            authority
                .seal_mutations::<()>(|| anyhow::bail!("invalid request"))
                .is_err()
        );
        authority.admit_mutation()?;
        Ok(())
    }

    /// A saved rule change between admission and commit, including a new denial, leaves the task
    /// commit to run.
    #[test]
    fn a_rule_change_does_not_revoke_a_task_commit() -> Result<()> {
        let (root, _store, controller) = SessionTaskController::test_goal();
        let task = controller.current()?.unwrap();
        let mut permissions = crate::permissions::store::PermissionStore::load(
            root.path().join("permissions.json"),
            root.path(),
        )?;
        let mut context = super::super::ControlTurnContext::inactive(
            crate::provider::PromptMode::GoalContinuation,
        );
        context.task_controller = Some(controller.clone());
        context.task_permit = Some(task.permit());
        context.task_generation = Some(controller.callback_snapshot()?.0);
        context.permission_required = true;
        let authority = TaskAuthority::capture(&context).unwrap();
        authority.validate_scope()?;
        permissions.set_rule_list(&[(
            "read".into(),
            "private/**".into(),
            crate::permissions::document::PermissionDecision::Deny,
        )])?;
        let mut mutated = false;
        authority.commit(|| {
            mutated = true;
            Ok(())
        })?;
        assert!(mutated, "a rule change revoked a task commit");
        Ok(())
    }
}
