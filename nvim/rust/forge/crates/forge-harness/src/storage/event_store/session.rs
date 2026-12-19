use crate::error::{Context, Result};
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use crate::{
    provider::ServiceTier,
    session::{
        AccessPolicy, ApprovalMode, AutoCompaction, CheckShell, HarnessSession, InputTimeout,
        PlanExecutor, ProviderForkState, SessionPurpose,
    },
    settings::{PortableSettings, SettingsApplication},
    task::Task,
};

pub(in crate::storage) use forge_harness_storage::session::observation;
pub(super) mod record;
mod repository;
pub(in crate::storage) use forge_harness_storage::session::SessionParent;
use forge_harness_storage::session::row;
pub(in crate::storage) use repository::{list_unowned, load as load_projection};
pub(super) use row::{
    ForkLineage, ForkState, NativeForkOutcome, SessionObservations, create, mark_deleted, rename,
    set_settings, settle_native_fork,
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
    fn inherit(&mut self, overrides: Option<Self::Overrides>) {
        self.overrides = overrides;
        self.application = None;
    }
}

/// Persist the selected settings and last applied provider configuration.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct SessionSettings {
    applied: AppliedSessionSettings,
    overrides: Option<PortableSettings>,
    application: Option<SettingsApplication>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct AppliedSessionSettings {
    auto_compaction: AutoCompaction,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    git_checkpoints_disabled: bool,
    model: String,
    model_label: Option<String>,
    provider_label: String,
    resolved_model: Option<String>,
    effort: String,
    plan_executor: PlanExecutor,
    plan_compact: bool,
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

impl From<&HarnessSession> for SessionSettings {
    fn from(session: &HarnessSession) -> Self {
        Self {
            applied: AppliedSessionSettings::from(session),
            overrides: None,
            application: None,
        }
    }
}

impl From<&HarnessSession> for AppliedSessionSettings {
    fn from(session: &HarnessSession) -> Self {
        Self {
            auto_compaction: session.auto_compaction.clone(),
            git_checkpoints_disabled: session.git_checkpoints_disabled,
            model: session.model.clone(),
            model_label: session.model_label.clone(),
            provider_label: session.provider_label.clone(),
            resolved_model: session.resolved_model.clone(),
            effort: session.effort.clone(),
            plan_executor: session.plan_executor.clone(),
            plan_compact: session.plan_compact,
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

pub(super) trait SessionProjection: Sized {
    /// Capture an independent managed conversation under the root's agent tree.
    fn managed_child(
        root: &Self,
        spawning_session_id: &str,
        agent: &crate::agent::Agent,
    ) -> Result<Self>;

    /// Capture durable metadata, with lineage selected independently from the projection.
    fn from_session(session: &HarnessSession, fork: Option<ForkLineage>) -> Self;

    /// Assemble the current Harness projection from metadata and caller-owned observations.
    fn into_session(
        self,
        observations: SessionObservations,
        inherited: record::InheritedContext,
    ) -> HarnessSession;
}

impl SessionProjection for SessionRow {
    /// Capture an independent managed conversation under the root's agent tree.
    fn managed_child(
        root: &Self,
        spawning_session_id: &str,
        agent: &crate::agent::Agent,
    ) -> Result<Self> {
        let selection = agent
            .selection
            .as_ref()
            .context("managed child has no provider selection")?;
        let mut settings = root.settings.clone();
        settings.overrides = None;
        settings.application = None;
        settings.applied.git_checkpoints_disabled = true;
        settings.applied.model = selection.model.clone();
        settings.applied.model_label = None;
        settings.applied.provider_label = selection.provider.as_str().to_owned();
        settings.applied.resolved_model = None;
        settings.applied.effort = selection.reasoning_effort.clone();
        settings.applied.context_window = selection.context_window.clone();
        settings.applied.service_tier = selection.service_tier;
        settings.applied.access = selection.access.clone();
        settings.applied.approval_mode = selection.approval_mode;
        Ok(Self {
            id: agent.id.clone(),
            workspace_path: root.workspace_path.clone(),
            repository_id: root.repository_id.clone(),
            name: agent.task_name.clone(),
            parent: SessionParent::Subagent(spawning_session_id.to_owned()),
            fork: None,
            task: None,
            provider: selection.provider.as_str().to_owned(),
            provider_thread_id: agent.provider_thread_id.clone(),
            settings,
            deleted: false,
            created_at_ms: agent.created_at_ms,
            updated_at_ms: agent.updated_at_ms,
        })
    }

    /// Capture durable metadata, with lineage selected independently from the projection.
    fn from_session(session: &HarnessSession, fork: Option<ForkLineage>) -> Self {
        let parent = if let Some(fork) = &fork {
            match session.purpose {
                SessionPurpose::Conversation => SessionParent::Fork(fork.parent_id.clone()),
                SessionPurpose::InlineDiscussion => {
                    SessionParent::InlineDiscussion(Some(fork.parent_id.clone()))
                }
            }
        } else if session.purpose == SessionPurpose::InlineDiscussion {
            SessionParent::InlineDiscussion(None)
        } else if session.background {
            SessionParent::Background
        } else {
            SessionParent::Conversation
        };
        Self {
            id: session.id.clone(),
            workspace_path: session.workspace.clone(),
            repository_id: None,
            name: session.name.clone(),
            parent,
            fork,
            task: session.active_task.clone(),
            provider: session.provider.clone(),
            provider_thread_id: session.provider_session_id.clone(),
            settings: SessionSettings::from(session),
            deleted: false,
            created_at_ms: session.created_at_ms,
            updated_at_ms: session.updated_at_ms,
        }
    }

    /// Assemble the current Harness projection from metadata and caller-owned observations.
    fn into_session(
        self,
        observations: SessionObservations,
        inherited: record::InheritedContext,
    ) -> HarnessSession {
        let managed_child = matches!(self.parent, SessionParent::Subagent(_));
        let purpose = match self.parent {
            SessionParent::InlineDiscussion(_) => SessionPurpose::InlineDiscussion,
            _ => SessionPurpose::Conversation,
        };
        let aside = inherited.aside;
        let background = inherited.background;
        let provider_fork_state = match self.fork {
            Some(ForkLineage {
                parent_id,
                state: Some(state),
                source_turn_id: _,
                copied_native_history: _,
            }) => state.into_projection(parent_id),
            _ => ProviderForkState::Ready,
        };
        let AppliedSessionSettings {
            auto_compaction,
            git_checkpoints_disabled,
            model,
            model_label,
            provider_label,
            resolved_model,
            effort,
            plan_executor,
            plan_compact,
            approval_timeout,
            tool_timeout,
            context_window,
            service_tier,
            access,
            shell,
            approval_mode,
            native_fork,
            native_compact,
        } = self.settings.applied;
        let SessionObservations {
            lease_owner,
            provider_checkpoint_id,
            last_compaction_turn,
        } = observations;
        HarnessSession {
            aside,
            purpose,
            background,
            git_checkpoints_disabled: managed_child || git_checkpoints_disabled,
            primary_agent_id: forge_thread_identity::primary_agent_id(&self.id),
            id: self.id,
            name: self.name,
            workspace: self.workspace_path,
            provider: self.provider,
            provider_session_id: self.provider_thread_id,
            provider_checkpoint_id,
            provider_fork_state,
            auto_compaction,
            model,
            model_label,
            provider_label,
            resolved_model,
            effort,
            plan_executor,
            plan_compact,
            approval_timeout,
            tool_timeout,
            context_window,
            service_tier,
            access,
            shell,
            approval_mode,
            native_fork,
            native_compact,
            active_task: self.task,
            created_at_ms: self.created_at_ms,
            updated_at_ms: self.updated_at_ms,
            lease_owner,
            context_usage: None,
            last_compaction_turn,
        }
    }
}

trait ForkProjection {
    fn into_projection(self, source_session_id: String) -> ProviderForkState;
}

impl ForkProjection for ForkState {
    fn into_projection(self, source_session_id: String) -> ProviderForkState {
        match self {
            Self::WaitingForTurn { turn_id } => ProviderForkState::WaitingForTurn {
                source_session_id,
                turn_id,
            },
            Self::TurnUnavailable { turn_id, message } => ProviderForkState::BoundaryUnavailable {
                source_session_id,
                turn_id,
                message,
            },
            Self::Preparing { point } => ProviderForkState::Preparing {
                source_session_id,
                point,
            },
            Self::Failed { point, message } => ProviderForkState::Failed {
                source_session_id,
                point,
                message,
            },
        }
    }
}
