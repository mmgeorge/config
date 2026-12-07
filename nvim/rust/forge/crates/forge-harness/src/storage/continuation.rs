use anyhow::{Result, ensure};
use rusqlite::{OptionalExtension, params};

use crate::agent::ObservedAgentHead;
use crate::exchange::ExchangeState;
use crate::provider::{InvocationScope, ScopeOwner, TurnAddress};
use crate::turn::TurnState;

use super::{SqliteStore, decode};

/// Retain just the outcome and original owner of one unreported model delegation.
pub(crate) struct ContinuationTask {
    pub(crate) id: String,
    pub(crate) agent_id: String,
    pub(crate) state: ExchangeState,
}

/// Retain turn facts needed to check continuation and find exact native descendants.
pub(crate) struct ContinuationExchange {
    pub(crate) id: String,
    pub(crate) last_turn: Option<TurnState>,
    pub(crate) invocations: Vec<InvocationScope>,
}

impl SqliteStore {
    /// Read a candidate report's parent state without opening its exchange body.
    pub(crate) fn continuation_parent_state(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Option<ExchangeState>> {
        if self.uses_event_history() {
            return self.event_continuation_parent_state(session_id, exchange_id);
        }
        let state: Option<String> = self
            .connection
            .query_row(
                "SELECT payload -> '$.state' FROM exchange_record WHERE id=?1 AND session_id=?2",
                params![exchange_id, session_id],
                |row| row.get(0),
            )
            .optional()?;
        state.as_deref().map(decode).transpose()
    }

    /// Read only unreported model delegates of this original exchange.
    pub(crate) fn continuation_tasks(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<ContinuationTask>> {
        if self.uses_event_history() {
            return self.event_continuation_tasks(session_id, exchange_id);
        }
        let mut statement = self.connection.prepare_cached(
            "SELECT id,agent_id,payload -> '$.state' FROM agent_task_record
             WHERE session_id=?1 AND json_extract(payload,'$.parent_exchange_id')=?2
               AND json_extract(payload,'$.source')='model'
               AND json_extract(payload,'$.parent_reported')=0
             ORDER BY rowid",
        )?;
        let tasks = statement.query_map(params![session_id, exchange_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get::<_, String>(2)?))
        })?;
        tasks
            .map(|row| {
                let (id, agent_id, state) = row?;
                Ok(ContinuationTask {
                    id,
                    agent_id,
                    state: decode(&state)?,
                })
            })
            .collect()
    }

    /// Read the original managed child's ordered invocation scopes and last turn state.
    pub(crate) fn managed_continuation_exchange(
        &self,
        session_id: &str,
        task: &ContinuationTask,
    ) -> Result<Option<ContinuationExchange>> {
        if self.uses_event_history() {
            return self.event_managed_continuation_exchange(session_id, task);
        }
        let owner: Option<(String, String)> = self
            .connection
            .query_row(
                "SELECT session_id,agent_id FROM exchange_record WHERE id=?1",
                [&task.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        let Some((session, agent)) = owner else {
            return Ok(None);
        };
        ensure!(
            session == session_id && agent == task.agent_id,
            "managed continuation crossed its original exchange owner"
        );
        let mut statement = self.connection.prepare_cached(
            "SELECT header.ordinal,header.payload -> '$.provider',header.payload -> '$.state',
                    owner.settled,
                    owner.session_id=?2 AND owner.agent_id=?3
                    AND owner.invocation_thread=json_extract(header.payload,'$.provider.scope.thread_id')
                    AND owner.invocation_exchange=json_extract(header.payload,'$.provider.scope.exchange_id')
                    AND owner.invocation_turn=json_extract(header.payload,'$.provider.scope.turn_id')
                    AND owner.native_thread=json_extract(header.payload,'$.provider.thread_id')
                    AND owner.native_turn=json_extract(header.payload,'$.provider.turn_id')
             FROM exchange_turn_header AS header
             LEFT JOIN exchange_turn_address AS owner USING(exchange_id,turn_id)
             WHERE header.exchange_id=?1 ORDER BY header.ordinal",
        )?;
        let mut rows = statement.query(params![task.id, session_id, task.agent_id])?;
        let mut invocations = Vec::new();
        let mut last_turn = None;
        while let Some(row) = rows.next()? {
            let state: TurnState = decode(row.get_ref(2)?.as_str()?)?;
            let addressed: bool = row.get(4)?;
            ensure!(
                addressed
                    && row.get::<_, i64>(0)? == i64::try_from(invocations.len())?
                    && row.get::<_, bool>(3)? == (state != TurnState::Running),
                "managed continuation lost its original turn boundary"
            );
            let address: TurnAddress = decode(row.get_ref(1)?.as_str()?)?;
            invocations.push(address.scope);
            last_turn = Some(state);
        }
        Ok(Some(ContinuationExchange {
            id: task.id.clone(),
            last_turn,
            invocations,
        }))
    }

    /// Read observed turns under the exact binding and native child identity.
    pub(crate) fn observed_continuation_exchanges(
        &self,
        head: &ObservedAgentHead,
    ) -> Result<Vec<ContinuationExchange>> {
        let key = head.key();
        let mut statement = self.connection.prepare_cached(
            "SELECT id,ordinal,payload -> '$.turn[0].provider',payload -> '$.turn[0].state',
                    turn_running,
                    invocation_thread=json_extract(payload,'$.turn[0].provider.scope.thread_id')
                    AND invocation_exchange=json_extract(payload,'$.turn[0].provider.scope.exchange_id')
                    AND invocation_turn=json_extract(payload,'$.turn[0].provider.scope.turn_id')
                    AND native_thread=json_extract(payload,'$.turn[0].provider.thread_id')
                    AND native_turn=json_extract(payload,'$.turn[0].provider.turn_id')
             FROM observed_exchange_record
             WHERE binding_id=?1 AND agent_id=?2 ORDER BY ordinal",
        )?;
        let mut rows =
            statement.query(params![key.binding_id().as_str(), key.agent_id().as_str()])?;
        let mut exchanges = Vec::new();
        while let Some(row) = rows.next()? {
            let address: TurnAddress = decode(row.get_ref(2)?.as_str()?)?;
            let state: TurnState = decode(row.get_ref(3)?.as_str()?)?;
            ensure!(
                row.get::<_, bool>(5)?
                    && row.get::<_, i64>(1)? == i64::try_from(exchanges.len())? + 1
                    && row.get::<_, bool>(4)? == (state == TurnState::Running)
                    && head.owner() == Some(&address.scope.owner())
                    && head.thread_id() == Some(&address.thread_id)
                    && head.parent_scope().exchange_id == address.scope.exchange_id,
                "observed continuation lost its binding-qualified turn owner"
            );
            exchanges.push(ContinuationExchange {
                id: row.get(0)?,
                last_turn: Some(state),
                invocations: vec![address.scope],
            });
        }
        Ok(exchanges)
    }
}
