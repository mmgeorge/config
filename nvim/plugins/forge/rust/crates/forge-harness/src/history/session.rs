use crate::error::Result;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use crate::{
    session::provider::ServiceTier,
    session::tasks::Task,
    session::{
        AccessPolicy, ApprovalMode, CheckShell, SessionInfo, InputTimeout,
        PlanExecutor, SessionPurpose,
    },
    settings::{PortableSettings, SettingsApplication},
};

pub(in crate::history) use forge_history::session::observation;
pub(super) mod record;
mod repository;
pub(in crate::history) use forge_history::session::SessionParent;
use forge_history::session::row;
pub(in crate::history) use repository::{list_saved_sessions, load};
pub(crate) use repository::SessionMetadata;
pub(super) use row::{
    SessionObservations, create, latest_session, mark_deleted, rename, set_settings,
};
pub(crate) use row::{set_settings_application, set_settings_overrides};

pub(super) type SessionRow = row::SessionRow<Task, SessionSettings>;

pub(super) fn get(connection: &Connection, id: &str) -> Result<Option<SessionRow>> {
    row::get(connection, id).map_err(crate::HarnessError::from)
}

pub(super) fn list(connection: &Connection, workspace: Option<&str>) -> Result<Vec<SessionRow>> {
    row::list(connection, workspace).map_err(crate::HarnessError::from)
}

pub(super) fn set_task(
    transaction: &Connection,
    id: &str,
    task: Option<&Task>,
    now_ms: i64,
) -> Result<()> {
    row::set_task(transaction, id, task, now_ms).map_err(crate::HarnessError::from)
}

pub(crate) fn settings_overrides(
    connection: &Connection,
    id: &str,
) -> Result<Option<PortableSettings>> {
    row::settings_overrides(connection, id).map_err(crate::HarnessError::from)
}

pub(super) fn settings_application(
    connection: &Connection,
    id: &str,
) -> Result<Option<SettingsApplication>> {
    row::settings_application(connection, id).map_err(crate::HarnessError::from)
}

impl row::SessionConfiguration for SessionSettings {
    type Applied = AppliedSessionSettings;
    type Overrides = PortableSettings;
    fn applied(&self) -> &Self::Applied {
        &self.applied
    }
    fn overrides(&self) -> Option<Self::Overrides> {
        self.overrides.clone()
    }

    fn inherit(&mut self, overrides: Option<Self::Overrides>) {
        self.overrides = overrides;
        self.application = None;
    }
}

/// Persist the selected settings and last applied provider configuration.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct SessionSettings {
    applied: AppliedSessionSettings,
    overrides: Option<PortableSettings>,
    application: Option<SettingsApplication>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct AppliedSessionSettings {
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    git_checkpoints_disabled: bool,
    model: String,
    model_label: Option<String>,
    provider_label: String,
    resolved_model: Option<String>,
    effort: String,
    plan_executor: PlanExecutor,
    approval_timeout: InputTimeout,
    tool_timeout: InputTimeout,
    context_window: Option<String>,
    service_tier: ServiceTier,
    access: AccessPolicy,
    shell: CheckShell,
    approval_mode: ApprovalMode,
    native_fork: bool,
    native_compact: bool,
}

impl From<&SessionInfo> for SessionSettings {
    fn from(session: &SessionInfo) -> Self {
        Self {
            applied: AppliedSessionSettings::from(session),
            overrides: None,
            application: None,
        }
    }
}

impl From<&SessionInfo> for AppliedSessionSettings {
    fn from(session: &SessionInfo) -> Self {
        Self {
            git_checkpoints_disabled: session.git_checkpoints_disabled,
            model: session.model.clone(),
            model_label: session.model_label.clone(),
            provider_label: session.provider_label.clone(),
            resolved_model: session.resolved_model.clone(),
            effort: session.effort.clone(),
            plan_executor: session.plan_executor.clone(),
            approval_timeout: session.approval_timeout,
            tool_timeout: session.tool_timeout,
            context_window: session.context_window.clone(),
            service_tier: session.service_tier,
            access: session.access.clone(),
            shell: session.shell,
            approval_mode: session.approval_mode,
            native_fork: session.native_fork,
            native_compact: session.native_compact,
        }
    }
}

/// Capture durable metadata, with lineage selected independently from the session view.
pub(super) fn to_row(session: &SessionInfo) -> SessionRow {
    let parent = if session.purpose == SessionPurpose::InlineDiscussion {
        SessionParent::InlineDiscussion(None)
    } else if session.background {
        SessionParent::Background
    } else {
        SessionParent::Chat
    };
    SessionRow {
        id: session.id.clone(),
        workspace_path: session.workspace.clone(),
        repository_id: None,
        name: session.name.clone(),
        parent,
        source_turn_id: None,
        provider_resume_json: None,
        task: session.active_task.clone(),
        provider: session.provider.clone(),
        provider_thread_id: session.provider_session_id.clone(),
        settings: SessionSettings::from(session),
        deleted: false,
        created_at_ms: session.created_at_ms,
        updated_at_ms: session.updated_at_ms,
    }
}

/// Assemble the current Harness session view from metadata and caller-owned observations.
pub(super) fn from_row(
    row: SessionRow,
    observations: SessionObservations,
    inherited: record::InheritedContext,
) -> SessionInfo {
    let purpose = match row.parent {
        SessionParent::InlineDiscussion(_) => SessionPurpose::InlineDiscussion,
        _ => SessionPurpose::Chat,
    };
    let aside = inherited.aside;
    let background = inherited.background;
    let AppliedSessionSettings {
        git_checkpoints_disabled,
        model,
        model_label,
        provider_label,
        resolved_model,
        effort,
        plan_executor,
        approval_timeout,
        tool_timeout,
        context_window,
        service_tier,
        access,
        shell,
        approval_mode,
        native_fork,
        native_compact,
    } = row.settings.applied;
    let SessionObservations {
        lease_owner,
        provider_checkpoint_id,
    } = observations;
    SessionInfo {
        aside,
        purpose,
        background,
        git_checkpoints_disabled,
        primary_agent_id: forge_thread_identity::primary_agent_id(&row.id),
        id: row.id,
        name: row.name,
        workspace: row.workspace_path,
        provider: row.provider,
        provider_session_id: row.provider_thread_id,
        provider_checkpoint_id,
        model,
        model_label,
        provider_label,
        resolved_model,
        effort,
        plan_executor,
        approval_timeout,
        tool_timeout,
        context_window,
        service_tier,
        access,
        shell,
        approval_mode,
        native_fork,
        native_compact,
        active_task: row.task,
        created_at_ms: row.created_at_ms,
        updated_at_ms: row.updated_at_ms,
        lease_owner,
        context_usage: None,
    }
}
