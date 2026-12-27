use std::sync::atomic::Ordering;

use crate::error::Result;
use crate::session::Session;
use crate::session::{PendingUpdates, updates::SessionUpdate};

/// Retain the exact permission authority selected before a short host commit.
pub(crate) struct PermissionConfiguration {
    session_id: String,
    provider: String,
    provider_session_id: Option<String>,
    expected_access: crate::session::AccessPolicy,
    expected_approval: crate::session::ApprovalMode,
    expected_task: Option<crate::task::Task>,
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

/// Capture a permission change without mutating provider or session state.
pub(crate) fn prepare_permission_configuration(
    session: &Session,
    change: crate::session::command::ExecutionPolicyChange,
) -> Result<PermissionConfiguration> {
    let mut access = session.info.access.clone();
    let mut approval = session.info.approval_mode;
    change.apply(
        &mut access,
        &mut approval,
        session.runtime
            .providers
            .resolve(&session.runtime.providers.select(&session.info.provider)?)?
            .capability
            .supports_sandbox(),
    );
    let selected_access = if matches!(
        change,
        crate::session::command::ExecutionPolicyChange::SetApproval { .. }
    ) {
        None
    } else {
        Some(session.capability.resolve_access(access.validate()?))
    };
    Ok(PermissionConfiguration {
        session_id: session.info.id.clone(),
        provider: session.info.provider.clone(),
        provider_session_id: session.info.provider_session_id.clone(),
        expected_access: session.info.access.clone(),
        expected_approval: session.info.approval_mode,
        expected_task: session.tasks.current()?,
        selected_access,
        selected_approval: approval,
    })
}

/// Capture the committed execution policy before a permission change replaces it.
pub(crate) fn permission_baseline(session: &Session) -> PolicyBaseline {
    PolicyBaseline {
        access: session.info.access.abbreviation().to_owned(),
        approval: session.info.approval_mode,
    }
}

/// Persist check editing before the next invocation captures its tools.
pub(crate) fn set_check_editing(session: &Session, enabled: bool) -> Result<()> {
    let mut settings = crate::settings::SettingsStore::open(&session.view.data_root)?;
    settings.patch(
        crate::settings::SettingTarget {
            scope: crate::settings::SettingScope::Session,
            workspace: &session.info.workspace,
            session: &session.info.id,
        },
        &crate::settings::PortableSettings {
            check_editing: Some(enabled),
            ..Default::default()
        },
    )?;
    session.view.check_editing.store(enabled, Ordering::Release);
    Ok(())
}

/// Resolve caller policy intent inside the owner before choosing affected execution.
pub(crate) fn permission_settings_patch(
    session: &Session,
    change: crate::session::command::ExecutionPolicyChange,
) -> Result<crate::session::command::SessionConfigurationPatch> {
    let captured = prepare_permission_configuration(session, change)?;
    Ok(
        crate::session::command::SessionConfigurationPatch::execution_policy(
            captured.selected_access,
            captured.selected_approval,
        ),
    )
}

/// Commit the captured permission change under the still-current task authority.
pub(crate) fn commit_permission_configuration(
    session: &mut Session,
    captured: PermissionConfiguration,
) -> Result<PendingUpdates> {
    let tasks = session.tasks.clone();
    tasks.with_task_snapshot(|current| {
        crate::error::ensure!(
            crate::task::Task::matches_snapshot(
                current.as_ref(),
                captured.expected_task.as_ref()
            ) && session.info.id == captured.session_id
                && session.info.provider == captured.provider
                && session.info.provider_session_id == captured.provider_session_id
                && session.info.access == captured.expected_access
                && session.info.approval_mode == captured.expected_approval,
            "permission authority changed before configuration commit"
        );
        let previous = session.info.clone();
        let mut configured = previous.clone();
        configured.approval_mode = captured.selected_approval;
        configured.approval_timeout = session.view.approvals.approval_timeout(&configured.id)?;
        if let Some(access) = &captured.selected_access {
            configured.access = access.clone();
        }
        session.info = configured;
        session.view
            .approvals
            .configure_timeout(&session.info.id, session.info.approval_timeout)?;
        if let Err(error) = session.save_session() {
            session.view
                .approvals
                .configure_timeout(&previous.id, previous.approval_timeout)?;
            session.info = previous;
            return Err(error);
        }
        if session.info.approval_mode != previous.approval_mode {
            session.view.approvals.apply_approval_mode(
                &crate::session::provider::ThreadIdentity::root(&session.info.id),
                session.info.approval_mode,
            )?;
        }
        if let Some(access) = &captured.selected_access
            && access.sandbox != previous.access.sandbox
        {
            let mut settings = crate::settings::SettingsStore::open(&session.view.data_root)?;
            let portable = crate::settings::PortableSettings {
                sandbox_override: Some(access.sandbox),
                ..Default::default()
            };
            settings.patch(
                crate::settings::SettingTarget {
                    scope: crate::settings::SettingScope::Session,
                    workspace: &session.info.workspace,
                    session: &session.info.id,
                },
                &portable,
            )?;
        }
        if captured.selected_access.is_some() {
            session.view
                .approvals
                .apply_write_scope(&session.info.id, session.info.access.write_access);
        }
        let update = SessionUpdate::Configuration {
            snapshot: Box::new(session.snapshot()?),
            operation_id: None,
            catalog: Box::new(session.provider_session_settings()?),
        };
        crate::session::pending_updates::pending_updates(session, vec![update])
    })
}
