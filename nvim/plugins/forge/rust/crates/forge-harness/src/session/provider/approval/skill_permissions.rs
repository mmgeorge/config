//! Grant access to the selected skills for one provider thread.

use super::{Approvals, DirectoryPolicy, PermissionDecision, PermissionRequest};
use crate::error::{HarnessError, Result};
use crate::session::approvals::matcher::PermissionEvaluation;
use crate::session::provider::{ProviderRequest, ThreadIdentity};
use crate::skill::SkillAccess;
use std::sync::Arc;

/// Temporary access to the selected skill files.
pub(crate) struct SkillPermissions {
    pub(crate) access: Arc<SkillAccess>,
    thread: ThreadIdentity,
    approvals: Arc<Approvals>,
}

impl Approvals {
    /// Grant read access until the invocation releases its permissions.
    pub(crate) fn skills(
        self: &Arc<Self>,
        request: &ProviderRequest,
        selected: &[crate::settings::SkillResource],
    ) -> Result<SkillPermissions> {
        let access = Arc::new(SkillAccess::new(&request.workspace, selected)?);
        let thread = request.thread()?;
        let mut permissions = self.skill_access_by_thread.lock().map_err(|_| {
            HarnessError::Rejected("skill permission lock poisoned".to_owned())
        })?;
        crate::error::ensure!(
            !permissions.contains_key(&thread),
            "skill access already belongs to an active turn"
        );
        permissions.insert(thread.clone(), access.clone());
        Ok(SkillPermissions { access, thread, approvals: self.clone() })
    }

    /// Check the canonical source of a selected skill against the same workspace policy.
    pub(super) fn apply_skill_permissions(
        &self,
        thread: &ThreadIdentity,
        request: &PermissionRequest,
        evaluation: &mut PermissionEvaluation,
        directory: Option<&DirectoryPolicy>,
    ) -> Result<PermissionDecision> {
        let access = self.skill_access_by_thread.lock().map_err(|_| {
            HarnessError::Rejected("skill permission lock poisoned".to_owned())
        })?.get(thread).cloned();
        let Some(access) = access else { return Ok(evaluation.decision) };
        crate::session::approvals::skill::apply_grants(
            &access,
            &request.target_list,
            evaluation,
            |target_list| {
            let mut canonical = PermissionRequest {
                id: request.id.clone(),
                provider: request.provider.clone(),
                subject: request.subject.clone(),
                reason: None,
                target_list,
            };
                let compiled = self.store.read().map_err(|_| {
                    HarnessError::Rejected("permission store lock poisoned".to_owned())
                })?.compiled();
                let result = match directory {
                    Some(policy) => policy.evaluate(&compiled, &mut canonical)?,
                    None => compiled.evaluate(&canonical)?,
                };
                Ok(result.decision)
            },
        )
    }
}

impl Drop for SkillPermissions {
    fn drop(&mut self) {
        if let Ok(mut permissions) = self.approvals.skill_access_by_thread.lock()
            && permissions.get(&self.thread).is_some_and(|access| Arc::ptr_eq(access, &self.access))
        {
            permissions.remove(&self.thread);
        }
    }
}
