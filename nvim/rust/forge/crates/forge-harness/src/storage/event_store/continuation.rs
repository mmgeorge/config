//! Seek continuation authority from assignment and turn events without reading content.

use anyhow::{Result, ensure};
use forge_provider_api::{InvocationScope, TurnId};
use rusqlite::{OptionalExtension, params};

use crate::{
    exchange::ExchangeState,
    provider::ThreadOwner,
    storage::{
        SqliteStore,
        continuation::{ContinuationExchange, ContinuationTask},
    },
    turn::TurnState,
};

use super::{exchange::read_state, turn::TurnOwner};

impl SqliteStore {
    /// Read the assigning exchange state within the root's managed session tree.
    pub(in crate::storage) fn event_continuation_parent_state(
        &self,
        root_session: &str,
        exchange_id: &str,
    ) -> Result<Option<ExchangeState>> {
        Ok(self
            .connection
            .query_row(
                "SELECT parent.state FROM exchange AS parent
             JOIN session AS owner ON owner.id = parent.session_id
             WHERE parent.id = ?2 AND
                (owner.id = ?1 OR json_extract(owner.purpose, '$.root_session_id') = ?1)",
                params![root_session, exchange_id],
                |row| read_state(row, 0),
            )
            .optional()?)
    }

    /// Find the assignments whose original parent has yet to consume their reports.
    pub(in crate::storage) fn event_continuation_tasks(
        &self,
        root_session: &str,
        exchange_id: &str,
    ) -> Result<Vec<ContinuationTask>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT child.id, child.session_id, child.state
             FROM delegation AS assignment
             JOIN exchange AS parent ON parent.id = assignment.parent_exchange_id
             JOIN session AS owner ON owner.id = parent.session_id
             JOIN exchange AS child ON child.id = assignment.child_exchange_id
             JOIN session_event AS opened ON opened.session_id = child.session_id
                AND opened.exchange_id = child.id AND opened.kind = 'exchange_opened'
             WHERE assignment.parent_exchange_id = ?2 AND assignment.report_state = 'pending'
               AND (owner.id = ?1 OR json_extract(owner.purpose, '$.root_session_id') = ?1)
             ORDER BY opened.event_id",
        )?;
        Ok(statement
            .query_map(params![root_session, exchange_id], |row| {
                Ok(ContinuationTask {
                    id: row.get(0)?,
                    agent_id: row.get(1)?,
                    state: read_state(row, 2)?,
                })
            })?
            .collect::<rusqlite::Result<_>>()?)
    }

    /// Read the started invocations and terminal turn state from the assignment's child session.
    pub(in crate::storage) fn event_managed_continuation_exchange(
        &self,
        root_session: &str,
        task: &ContinuationTask,
    ) -> Result<Option<ContinuationExchange>> {
        let owner: Option<(String, Option<String>)> = self
            .connection
            .query_row(
                "SELECT child.session_id, json_extract(owner.purpose, '$.root_session_id')
             FROM exchange AS child JOIN session AS owner ON owner.id = child.session_id
             WHERE child.id = ?1",
                [&task.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        let Some((child_session, root)) = owner else {
            return Ok(None);
        };
        ensure!(
            child_session == task.agent_id && root.as_deref() == Some(root_session),
            "managed continuation crossed its original exchange owner"
        );
        let mut statement = self.connection.prepare_cached(
            "SELECT turn_id FROM session_event
             WHERE exchange_id = ?1 AND session_id = ?2 AND kind = 'turn_requested'
             ORDER BY event_id",
        )?;
        let thread_id = ThreadOwner::root(child_session.as_str()).thread_id();
        let mut invocations = Vec::new();
        let mut last_turn = None;
        for turn in statement.query_map(params![task.id, child_session], |row| {
            row.get::<_, String>(0)
        })? {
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
            invocations.push(InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: task.id.as_str().into(),
                turn_id: TurnId::new(turn)?,
            });
        }
        Ok(Some(ContinuationExchange {
            id: task.id.clone(),
            last_turn,
            invocations,
        }))
    }
}
