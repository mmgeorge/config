//! Seek continuation authority from assignment and turn events without reading content.

use anyhow::{Result, ensure};
use rusqlite::{OptionalExtension, params};

use crate::{
    exchange::ExchangeState,
    storage::{
        SqliteStore,
        continuation::{ContinuationExchange, ContinuationTask},
    },
    turn::TurnState,
};

use super::{
    admission::read_id,
    delegation::{ReportState, report_state},
    exchange::{ExchangeOwner, read_state},
    session,
    turn::TurnOwner,
};

impl SqliteStore {
    /// Read the assigning exchange state within the root's managed session tree.
    pub(in crate::storage) fn event_continuation_parent_state(
        &self,
        root_session: &str,
        exchange_id: &str,
    ) -> Result<Option<ExchangeState>> {
        let parent = self
            .connection
            .query_row(
                "SELECT session_id, state FROM exchange WHERE id = ?1",
                [exchange_id],
                |row| Ok((row.get::<_, String>(0)?, read_state(row, 1)?)),
            )
            .optional()?;
        if let Some((owner, state)) = parent
            && session::record::subagent_root(&self.connection, &owner)? == root_session
        {
            return Ok(Some(state));
        }
        Ok(None)
    }

    /// Find the assignments whose original parent has yet to consume their reports.
    pub(in crate::storage) fn event_continuation_tasks(
        &self,
        root_session: &str,
        exchange_id: &str,
    ) -> Result<Vec<ContinuationTask>> {
        let Some(owner) = self
            .connection
            .query_row(
                "SELECT session_id FROM exchange WHERE id = ?1",
                [exchange_id],
                |row| row.get::<_, String>(0),
            )
            .optional()?
        else {
            return Ok(Vec::new());
        };
        if session::record::subagent_root(&self.connection, &owner)? != root_session {
            return Ok(Vec::new());
        }
        let parent = ExchangeOwner {
            session_id: &owner,
            exchange_id,
        };
        let mut statement = self.connection.prepare_cached(
            "SELECT child.id, child.session_id, child.state,
                    EXISTS (
                        SELECT 1 FROM session_event AS result
                        WHERE result.session_id = child.session_id AND result.exchange_id = child.id
                          AND result.kind = 'assignment_finished'
                          AND json_extract(result.details, '$.continuation.state') = 'requires_authorization'
                    )
             FROM exchange AS child
             JOIN session_event AS admitted ON admitted.session_id = ?1
                 AND admitted.exchange_id = child.assigning_exchange_id
                 AND admitted.item_id = CAST(child.id AS TEXT)
                 AND admitted.kind = 'delegation'
             WHERE child.assigning_exchange_id = ?2
               AND json_extract(admitted.details, '$.source') = 'model'
             ORDER BY child.opened_at_ms, child.id",
        )?;
        let mut rows = statement.query(params![owner, exchange_id])?;
        let mut tasks = Vec::new();
        while let Some(row) = rows.next()? {
            let id = read_id(row, 0)?;
            if report_state(
                &self.connection,
                parent,
                &id,
                crate::agent::AgentSource::Model,
            )? == ReportState::Pending
            {
                tasks.push(ContinuationTask {
                    id,
                    agent_id: row.get(1)?,
                    state: read_state(row, 2)?,
                    requires_authorization: row.get(3)?,
                });
            }
        }
        Ok(tasks)
    }

    /// Read the last started turn state from the assignment's child session.
    pub(in crate::storage) fn event_managed_continuation_exchange(
        &self,
        root_session: &str,
        task: &ContinuationTask,
    ) -> Result<Option<ContinuationExchange>> {
        let owner: Option<String> = self
            .connection
            .query_row(
                "SELECT session_id FROM exchange WHERE id = ?1",
                [&task.id],
                |row| row.get(0),
            )
            .optional()?;
        let Some(child_session) = owner else {
            return Ok(None);
        };
        ensure!(
            child_session == task.agent_id
                && session::record::subagent_root(&self.connection, &child_session)?
                    == root_session,
            "managed continuation crossed its original exchange owner"
        );
        let mut statement = self.connection.prepare_cached(
            "SELECT id FROM turn WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL
             ORDER BY requested_at_ms, id",
        )?;
        let mut last_turn = None;
        for turn in statement.query_map([&task.id], |row| read_id(row, 0))? {
            let turn = turn?;
            let owner = TurnOwner {
                session_id: &child_session,
                exchange_id: &task.id,
                turn_id: &turn,
            };
            if owner.native_started_at(&self.connection)?.is_none() {
                continue;
            }
            last_turn = Some(owner.retained_finish(&self.connection)?.map_or(
                TurnState::Running,
                |finish| TurnState::Finished {
                    outcome: finish.outcome,
                },
            ));
        }
        Ok(Some(ContinuationExchange {
            id: task.id.clone(),
            last_turn,
        }))
    }
}
