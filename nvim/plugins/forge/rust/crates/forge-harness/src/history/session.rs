pub(in crate::history) use forge_history::session::resume;
use {
  crate::{
    error::Result,
    session::record::{EffectiveSettings, SessionDetails, SessionPurpose, SessionRecord},
    settings::PortableSettings,
    task::Task,
  },
  rusqlite::Connection,
  serde::{Deserialize, Serialize},
};
pub(super) mod record;
pub(crate) mod repository;
use forge_history::session::row;
pub(super) use row::{create, latest_session, mark_deleted, rename, set_settings};
pub(in crate::history) use {
  forge_history::session::SessionParent,
  repository::{list_saved_sessions, load},
};
pub(crate) use {
  repository::{ForkCheckpoints, SessionMetadata},
  row::set_settings_overrides,
};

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

impl row::SessionConfiguration for SessionSettings {
  type Applied = EffectiveSettings;
  type Overrides = PortableSettings;

  fn applied(&self) -> &Self::Applied {
    &self.applied
  }

  fn overrides(&self) -> Option<Self::Overrides> {
    self.overrides.clone()
  }

  fn inherit(&mut self, overrides: Option<Self::Overrides>) {
    self.overrides = overrides;
  }
}

/// Persist the selected settings and last applied provider configuration.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct SessionSettings {
  applied: EffectiveSettings,
  overrides: Option<PortableSettings>,
}

impl From<&SessionDetails> for SessionSettings {
  fn from(session: &SessionDetails) -> Self {
    Self {
      applied: session.settings.clone(),
      overrides: None,
    }
  }
}

/// Capture durable metadata, with lineage selected independently from the
/// session view.
#[cfg(test)]
fn to_row(session: &SessionRecord) -> SessionRow {
  details_to_row(&session.details, session.active_task.as_ref())
}

/// Capture session details and any task explicitly supplied for admission.
pub(super) fn details_to_row(session: &SessionDetails, task: Option<&Task>) -> SessionRow {
  let parent = if session.purpose == SessionPurpose::InlineDiscussion {
    SessionParent::InlineDiscussion(None)
  }
  else {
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
    task: task.cloned(),
    provider: session.provider.clone(),
    provider_thread_id: session.provider_session_id.clone(),
    settings: SessionSettings::from(session),
    deleted: false,
    created_at_ms: session.created_at_ms,
    updated_at_ms: session.updated_at_ms,
  }
}

/// Assemble the current Harness session view from stored metadata and its live
/// lease.
pub(super) fn from_row(
  row: SessionRow,
  lease_owner: Option<String>,
  provider_checkpoint_id: Option<String>,
  aside: Option<crate::session::record::AsideOrigin>,
) -> SessionRecord {
  let purpose = match row.parent {
    SessionParent::InlineDiscussion(_) => SessionPurpose::InlineDiscussion,
    _ => SessionPurpose::Chat,
  };
  SessionDetails {
    aside,
    purpose,
    primary_agent_id: forge_provider_api::identity::primary_agent_id(&row.id),
    id: row.id,
    name: row.name,
    workspace: row.workspace_path,
    provider: row.provider,
    provider_session_id: row.provider_thread_id,
    provider_checkpoint_id,
    settings: row.settings.applied,
    created_at_ms: row.created_at_ms,
    updated_at_ms: row.updated_at_ms,
    lease_owner,
    context_usage: None,
  }
  .with_task(row.task)
}
