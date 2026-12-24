use std::sync::atomic::Ordering;

use crate::error::Result;
use crate::session::updates::{PendingUpdates, SessionUpdate};
use crate::session::Session;

/// Retain the exact permission authority selected before a short host commit.
pub(crate) struct PermissionConfiguration {
    session_id: String,
    provider: String,
    provider_session_id: Option<String>,
    expected_access: crate::session::AccessPolicy,
    expected_approval: crate::session::ApprovalMode,
    expected_task: Option<crate::session::tasks::Task>,
    selected_access: Option<crate::session::AccessPolicy>,
    selected_approval: crate::session::ApprovalMode,
}

/// Execution policy committed before a permission change, kept to describe that change on resume.
#[derive(Clone, Debug)]
pub(crate) struct PolicyBaseline {
    access: String,
    approval: crate::session::ApprovalMode,
}

impl PolicyBaseline {
    /// Tell the resumed model exactly which policy changed so it re-plans interrupted operations.
    pub(crate) fn resume_notice(
        &self,
        current_access: &str,
        current_approval: crate::session::ApprovalMode,
    ) -> String {
        format!(
            "The user changed filesystem access from {} to {} and approval mode from {} to {}. \
             Continue the interrupted work under the updated policy. Saved approval rules still apply. \
             Preserve completed work. Before retrying an interrupted operation, inspect its recorded \
             outcome and any affected files.",
            self.access,
            current_access,
            self.approval.label(),
            current_approval.label()
        )
    }
}

impl Session {
    /// Capture a permission change without mutating provider or session state.
    pub(crate) fn prepare_permission_configuration(
        &self,
        change: crate::session::command::ExecutionPolicyChange,
    ) -> Result<PermissionConfiguration> {
        crate::error::ensure!(
            self.store
                .pending_configuration_intent(&self.info.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let mut access = self.info.access.clone();
        let mut approval = self.info.approval_mode;
        change.apply(
            &mut access,
            &mut approval,
            self.runtime.providers
                .resolve(&self.runtime.providers.select(&self.info.provider)?)?
                .capability
                .supports_sandbox(),
        );
        let selected_access = if matches!(
            change,
            crate::session::command::ExecutionPolicyChange::SetApproval { .. }
        ) {
            None
        } else {
            Some(self.capability.resolve_access(access.validate()?))
        };
        Ok(PermissionConfiguration {
            session_id: self.info.id.clone(),
            provider: self.info.provider.clone(),
            provider_session_id: self.info.provider_session_id.clone(),
            expected_access: self.info.access.clone(),
            expected_approval: self.info.approval_mode,
            expected_task: self.tasks.current()?,
            selected_access,
            selected_approval: approval,
        })
    }

    /// Capture the committed execution policy before a permission change replaces it.
    pub(crate) fn permission_baseline(&self) -> PolicyBaseline {
        PolicyBaseline {
            access: self.info.access.abbreviation().to_owned(),
            approval: self.info.approval_mode,
        }
    }

    /// Persist check editing before the next invocation captures its tools.
    pub(crate) fn set_check_editing(&self, enabled: bool) -> Result<()> {
        let mut settings = crate::settings::SettingsStore::open(&self.observer.data_root)?;
        settings.patch(
            crate::settings::SettingTarget {
                scope: crate::settings::SettingScope::Session,
                workspace: &self.info.workspace,
                session: &self.info.id,
            },
            &crate::settings::PortableSettings {
                check_editing: Some(enabled),
                ..Default::default()
            },
        )?;
        self.observer
            .check_editing
            .store(enabled, Ordering::Release);
        Ok(())
    }

    /// Resolve caller policy intent inside the owner before choosing affected execution.
    pub(crate) fn permission_settings_patch(
        &self,
        change: crate::session::command::ExecutionPolicyChange,
    ) -> Result<crate::session::command::SessionConfigurationPatch> {
        let captured = self.prepare_permission_configuration(change)?;
        Ok(
            crate::session::command::SessionConfigurationPatch::execution_policy(
                captured.selected_access,
                captured.selected_approval,
            ),
        )
    }

    /// Commit the captured permission change under the still-current task authority.
    pub(crate) fn commit_permission_configuration(
        &mut self,
        captured: PermissionConfiguration,
    ) -> Result<PendingUpdates> {
        let tasks = self.tasks.clone();
        tasks.with_task_snapshot(|current| {
            crate::error::ensure!(
                crate::session::tasks::Task::matches_snapshot(
                    current.as_ref(),
                    captured.expected_task.as_ref()
                ) && self.info.id == captured.session_id
                    && self.info.provider == captured.provider
                    && self.info.provider_session_id == captured.provider_session_id
                    && self.info.access == captured.expected_access
                    && self.info.approval_mode == captured.expected_approval,
                "permission authority changed before configuration commit"
            );
            let previous = self.info.clone();
            let mut configured = previous.clone();
            configured.approval_mode = captured.selected_approval;
            configured.approval_timeout = self
                .observer.approvals
                .approval_timeout(&configured.id)?;
            if let Some(access) = &captured.selected_access {
                configured.access = access.clone();
            }
            self.info = configured;
            self.observer.approvals
                .configure_timeout(&self.info.id, self.info.approval_timeout)?;
            if let Err(error) = self.save_session() {
                self.observer.approvals
                    .configure_timeout(&previous.id, previous.approval_timeout)?;
                self.info = previous;
                return Err(error);
            }
            if self.info.approval_mode != previous.approval_mode {
                self.observer.approvals.apply_approval_mode(
                    &crate::session::provider::ThreadIdentity::root(&self.info.id),
                    self.info.approval_mode,
                )?;
            }
            if let Some(access) = &captured.selected_access
                && access.sandbox != previous.access.sandbox
            {
                let mut settings = crate::settings::SettingsStore::open(&self.observer.data_root)?;
                let portable = crate::settings::PortableSettings {
                    sandbox_override: Some(access.sandbox),
                    ..Default::default()
                };
                settings.patch(
                    crate::settings::SettingTarget {
                        scope: crate::settings::SettingScope::Session,
                        workspace: &self.info.workspace,
                        session: &self.info.id,
                    },
                    &portable,
                )?;
            }
            if captured.selected_access.is_some() {
                self.observer.approvals
                    .apply_write_scope(&self.info.id, self.info.access.write_access);
            }
            let update = SessionUpdate::Configuration {
                snapshot: Box::new(self.snapshot()?),
                operation_id: None,
                catalog: Box::new(self.provider_session_settings()?),
            };
            self.pending_updates(vec![update])
        })
    }

}
