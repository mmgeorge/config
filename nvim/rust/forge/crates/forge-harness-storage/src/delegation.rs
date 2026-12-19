//! Persist child assignment identities and frozen provider handoffs in admission order.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    admission::{ExchangeAdmission, allocate_exchange},
    content,
    exchange::{ExchangeOwner, Opening as ExchangeOpening, OpeningInput},
    identity::{read_id, row_id},
    session,
};
use forge_exchange::{ExchangeState, ManagedSpawnHistory, agent::AgentSource};
use rusqlite::{Connection, OptionalExtension, params};
use serde::de::DeserializeOwned;
pub mod entity;
pub mod history;
pub mod inbox;
pub mod runtime;

/// Identify assignment admission and retain its author and opening instruction.
pub struct Assignment<'assignment> {
    pub parent: ExchangeOwner<'assignment>,
    pub child_session_id: &'assignment str,
    pub operation_id: &'assignment str,
    pub source: AgentSource,
    pub instruction: &'assignment str,
}

/// Resolve an assignment without scheduling an exact retry a second time.
#[derive(Debug, Eq, PartialEq)]
pub enum Admission {
    Inserted { child_exchange_id: String },
    Replayed { child_exchange_id: String },
}

impl Assignment<'_> {
    /// Commit the assignment, child's exchange and opening instruction together.
    ///
    /// The caller verifies delegation permission and holds the parent owner. Roll back
    /// the transaction on error. A retry can reuse the operation after the parent closes.
    pub fn admit<Task: DeserializeOwned, Settings: DeserializeOwned>(
        &self,
        connection: &Connection,
        occurred_at_ms: i64,
        ordinal: u64,
        parent_turn_id: Option<&str>,
        selection_json: Option<&str>,
    ) -> Result<Admission> {
        ensure!(
            !connection.is_autocommit(),
            "delegation admission requires a transaction"
        );
        ensure!(
            !self.operation_id.trim().is_empty(),
            "delegation operation identity is empty"
        );
        ensure!(
            self.source != AgentSource::Root,
            "root cannot delegate a child assignment"
        );
        if let Some(replay) = self.replay(connection)? {
            return Ok(replay);
        }
        ensure!(
            self.parent.state(connection)? == ExchangeState::Running,
            "parent exchange cannot admit assignments"
        );
        let parent = session::row::get::<Task, Settings>(connection, self.parent.session_id)?
            .context("parent session is unavailable")?;
        let child = session::row::get::<Task, Settings>(connection, self.child_session_id)?
            .context("child session is unavailable")?;
        ensure!(
            child.id != parent.id
                && session::record::subagent_root(connection, &child.id)?
                    == session::record::subagent_root(connection, &parent.id)?,
            "assignment child does not belong to the parent's agent tree"
        );
        let opening = ExchangeOpening {
            ordinal: super::exchange::next_opening_ordinal(connection, self.child_session_id)?,
            state: ExchangeState::Queued,
            prompt_id: None,
            approval_mode: None,
            access_label: None,
            input: OpeningInput::UserText,
        };
        let assigning_exchange_id = forge_provider_api::ExchangeId::from(self.parent.exchange_id);
        let child_exchange_id = allocate_exchange(
            connection,
            ExchangeAdmission {
                origin: &crate::admission::ExchangeOrigin {
                    workspace: parent.workspace_path.clone(),
                    repository: parent.repository_id.clone(),
                    previous_workspace: None,
                },
                session_id: self.child_session_id,
                opened_at_ms: occurred_at_ms,
                opening: &opening,
                text: Some(self.instruction),
                input_id: None,
                question_id: None,
                assigning_exchange_id: Some(&assigning_exchange_id),
            },
        )?;
        let child_exchange_id = child_exchange_id.as_str();
        let changed = connection.execute(
            "UPDATE exchange SET assigning_session_id = ?3, assigning_turn_id = ?4,
                assignment_operation_id = ?5, assignment_source = ?6, assignment_ordinal = ?7,
                assignment_selection_json = ?8
             WHERE id = ?1 AND session_id = ?2 AND assigning_exchange_id = ?9",
            params![
                row_id(child_exchange_id)?,
                self.child_session_id,
                self.parent.session_id,
                parent_turn_id.map(row_id).transpose()?,
                self.operation_id,
                source_code(self.source),
                i64::try_from(ordinal)?,
                selection_json,
                row_id(self.parent.exchange_id)?,
            ],
        )?;
        ensure!(changed == 1, "assigned exchange lost its originating owner");
        Ok(Admission::Inserted {
            child_exchange_id: child_exchange_id.to_owned(),
        })
    }

    pub fn replay(&self, connection: &Connection) -> Result<Option<Admission>> {
        let previous: Option<(String, String, String, String, String)> = connection
            .query_row(
                "SELECT assigning_exchange_id, id, session_id, assignment_source, opening_stream_id
             FROM exchange WHERE assigning_session_id = ?1 AND assignment_operation_id = ?2",
                params![self.parent.session_id, self.operation_id],
                |row| {
                    Ok((
                        read_id(row, 0)?,
                        read_id(row, 1)?,
                        row.get(2)?,
                        row.get(3)?,
                        row.get(4)?,
                    ))
                },
            )
            .optional()?;
        let Some((parent_id, child_id, child_session_id, source, stream_id)) = previous else {
            return Ok(None);
        };
        let stored = content::read_bytes(connection, &stream_id, 0, self.instruction.len().max(1))?;
        ensure!(
            parent_id == self.parent.exchange_id
                && child_session_id == self.child_session_id
                && decode_source(&source)? == self.source
                && stored.next_offset.is_none()
                && stored.content == self.instruction.as_bytes(),
            "delegation operation ID was reused for a different assignment"
        );
        Ok(Some(Admission::Replayed {
            child_exchange_id: child_id,
        }))
    }
}

/// Encode the persisted source of a managed assignment or cancellation.
pub fn source_code(source: AgentSource) -> &'static str {
    match source {
        AgentSource::Root => "root",
        AgentSource::Model => "model",
        AgentSource::User => "user",
    }
}

/// Decode a persisted source without asking the provider to interpret it.
pub fn decode_source(source: &str) -> Result<AgentSource> {
    match source {
        "root" => Ok(AgentSource::Root),
        "model" => Ok(AgentSource::Model),
        "user" => Ok(AgentSource::User),
        other => crate::bail!("unknown managed assignment source {other}"),
    }
}

/// Load the original child record only until a native start or successful completion.
pub fn pending_managed_handoff(
    connection: &Connection,
    child_id: &str,
) -> Result<Option<forge_provider_api::forge::Handoff>> {
    use crate::{state_code::StateCode, turn::record::Lifecycle};
    let record = connection
        .query_row(
            "SELECT assignment_selection_json FROM exchange
             WHERE session_id = ?1 AND assignment_ordinal = 1
               AND assignment_selection_json IS NOT NULL
               AND NOT EXISTS (
                 SELECT 1 FROM exchange AS work JOIN turn ON turn.exchange_id = work.id
                 WHERE work.session_id = ?1 AND work.assignment_operation_id IS NOT NULL
                   AND (turn.started_at_ms IS NOT NULL
                     OR (turn.native_completed_at_ms IS NOT NULL AND turn.state = ?2))
               )",
            params![child_id, StateCode(Lifecycle::Completed)],
            |row| row.get::<_, String>(0),
        )
        .optional()?;
    record
        .map(|json| {
            serde_json::from_str::<ManagedSpawnHistory>(&json)
                .map(|record| record.handoff)
                .context("decode the saved child handoff")
        })
        .transpose()
}

/// Read the model controls captured for the exact follow-up at its admission.
pub fn managed_assignment_selection(
    connection: &Connection,
    child_id: &str,
    exchange_id: &str,
) -> Result<Option<forge_exchange::agent::AgentSelection>> {
    let details = connection
        .query_row(
            "SELECT assignment_selection_json FROM exchange
             WHERE session_id = ?1 AND id = ?2 AND assignment_operation_id IS NOT NULL
               AND assignment_ordinal > 1",
            params![child_id, exchange_id],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    details
        .as_deref()
        .map(serde_json::from_str)
        .transpose()
        .map_err(Into::into)
}
