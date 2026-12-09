use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{agent::AgentSource, exchange::ExchangeState};

use super::{
    admission::{ExchangeAdmission, allocate_exchange, read_id, row_id},
    content,
    exchange::{ExchangeOwner, Opening as ExchangeOpening, OpeningInput},
    session,
};

mod entity;
mod history;
mod inbox;
mod runtime;

pub(super) use entity::publish_recovered_assignment;
pub(super) use history::{ParentReference, parent_references};
pub(super) use runtime::managed_child_ids;

/// Identify assignment admission and retain its author and opening instruction.
pub(super) struct Assignment<'assignment> {
    pub(super) parent: ExchangeOwner<'assignment>,
    pub(super) child_session_id: &'assignment str,
    pub(super) operation_id: &'assignment str,
    pub(super) source: AgentSource,
    pub(super) instruction: &'assignment str,
}

/// Resolve an assignment without scheduling an exact retry a second time.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum Admission {
    Inserted { child_exchange_id: String },
    Replayed { child_exchange_id: String },
}

impl Assignment<'_> {
    /// Commit the assignment, child's exchange and opening instruction together.
    ///
    /// The caller verifies delegation permission and holds the parent owner. Roll back
    /// the transaction on error. A retry can reuse the operation after the parent closes.
    pub(super) fn admit(
        &self,
        connection: &Connection,
        occurred_at_ms: i64,
        ordinal: u64,
        parent_turn_id: Option<&str>,
        selection: Option<&crate::agent::AgentSelection>,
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
        let parent = session::get(connection, self.parent.session_id)?
            .context("parent session is unavailable")?;
        let child = session::get(connection, self.child_session_id)?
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
                entity::source_code(self.source),
                i64::try_from(ordinal)?,
                selection.map(serde_json::to_string).transpose()?,
                row_id(self.parent.exchange_id)?,
            ],
        )?;
        ensure!(changed == 1, "assigned exchange lost its originating owner");
        Ok(Admission::Inserted {
            child_exchange_id: child_exchange_id.to_owned(),
        })
    }

    fn replay(&self, connection: &Connection) -> Result<Option<Admission>> {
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
                && entity::decode_source(&source)? == self.source
                && stored.next_offset.is_none()
                && stored.content == self.instruction.as_bytes(),
            "delegation operation ID was reused for a different assignment"
        );
        Ok(Some(Admission::Replayed {
            child_exchange_id: child_id,
        }))
    }
}
