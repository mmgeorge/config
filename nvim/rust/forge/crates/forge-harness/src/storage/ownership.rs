use super::SqliteStore;
use crate::exchange::{Exchange, ExchangeNode};
use anyhow::{Context, Result, ensure};
use std::collections::{HashMap, HashSet};

/// Freeze the exact history and replacement session for an atomic rollback commit.
pub(crate) struct PreparedRollback {
    legacy: Option<LegacyRollback>,
    indexed: Option<IndexedRollback>,
}

struct LegacyRollback {
    session: crate::session::HarnessSession,
    expected_session: String,
    expected_exchanges: Vec<(String, String, Option<i64>)>,
    updates: Vec<Exchange>,
    /// Session rows recorded during the rolled-back interactions, as stored and as re-owned.
    retired_events: Vec<RetiredSessionEvent>,
}

/// Carry the indexed provider, history, and task boundary until rollback commits.
pub(in crate::storage) struct IndexedRollback {
    pub(in crate::storage) replacement: crate::session::HarnessSession,
    pub(in crate::storage) evidence: String,
    pub(in crate::storage) roots: Vec<String>,
}

/// Move one session row into the rolled-back history it was recorded during.
struct RetiredSessionEvent {
    id: String,
    expected: String,
    replacement: String,
}

impl PreparedRollback {
    pub(super) fn validate_owner(&self, store: &SqliteStore, session_id: &str) -> Result<()> {
        if let Some(indexed) = &self.indexed {
            ensure!(
                indexed.replacement.id == session_id,
                "rollback belongs to another session"
            );
            let owner = indexed
                .replacement
                .lease_owner
                .as_deref()
                .context("rollback has no session lease")?;
            store.session_owner(session_id, owner)?;
        }
        Ok(())
    }

    pub(super) fn apply(&self, transaction: &rusqlite::Transaction<'_>) -> Result<()> {
        if let Some(indexed) = &self.indexed {
            return SqliteStore::apply_indexed_rollback(transaction, indexed);
        }
        self.legacy
            .as_ref()
            .context("rollback has no history boundary")?
            .apply(transaction)
    }
}

impl LegacyRollback {
    fn apply(&self, transaction: &rusqlite::Transaction<'_>) -> Result<()> {
        use rusqlite::params;
        let payload: String = transaction.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [&self.session.id],
            |row| row.get(0),
        )?;
        ensure!(
            payload == self.expected_session,
            "rollback session changed before commit"
        );
        let count: i64 = transaction.query_row(
            "SELECT count(*) FROM exchange_record WHERE session_id=?1",
            [&self.session.id],
            |row| row.get(0),
        )?;
        ensure!(
            usize::try_from(count)? == self.expected_exchanges.len(),
            "rollback history changed before commit"
        );
        for (id, expected, revision) in &self.expected_exchanges {
            let (current, current_revision): (String, Option<i64>) = transaction.query_row(
                "SELECT exchange_record.payload,source.revision FROM exchange_record
                 LEFT JOIN exchange_source_order AS source ON source.exchange_id=exchange_record.id
                 WHERE exchange_record.id=?1 AND session_id=?2",
                params![id, self.session.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            ensure!(
                &current == expected && &current_revision == revision,
                "rollback exchange changed before commit"
            );
        }
        for exchange in &self.updates {
            transaction.execute(
                "UPDATE exchange_record SET payload=json_set(payload,'$.disposition',json(?2)) WHERE id=?1",
                params![exchange.id, serde_json::to_string(&exchange.disposition())?],
            )?;
        }
        for event in &self.retired_events {
            let written = transaction.execute(
                "UPDATE session_event_record SET payload=?3 WHERE id=?1 AND session_id=?2 AND payload=?4",
                params![event.id, self.session.id, event.replacement, event.expected],
            )?;
            ensure!(written == 1, "rollback session event changed before commit");
        }
        transaction.execute(
            "UPDATE session_record SET payload=json_set(?2,'$.session.name',json_extract(payload,'$.session.name'),'$.session.active_task',json_extract(payload,'$.session.active_task')),updated_at_ms=?3 WHERE id=?1",
            params![self.session.id, super::encode_session(&self.session)?, self.session.updated_at_ms],
        )?;
        Ok(())
    }
}

/// Name the unresolved obligation that keeps a delegated exchange tree unsettled.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DescendantObligation {
    /// No stored exchange matches the delegation reference.
    Missing,
    /// The delegation names a different child agent than the stored exchange's owner.
    OwnerMismatch,
    /// The exchange has not reached a terminal outcome.
    Unfinished,
    /// The exchange is terminal but still records a running native turn.
    RunningTurn,
}

impl std::fmt::Display for DescendantObligation {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::Missing => "its stored state is missing",
            Self::OwnerMismatch => "its delegation names a different child owner",
            Self::Unfinished => "it has not reached a terminal outcome",
            Self::RunningTurn => "it still records a running native turn",
        })
    }
}

/// Identify the first exchange in a delegation tree that has not settled.
///
/// The caller adds its operation, such as checkpoint save or rollback, as context; the fields
/// identify the work without carrying prompts or provider output.
#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
#[error(
    "exchange {exchange_id} owned by {agent_id} (delegated by {}) is unsettled: {obligation}; state {}",
    parent_exchange_id.as_deref().unwrap_or("the requested scope"),
    state.map_or_else(|| "unknown".to_owned(), |state| format!("{state:?}"))
)]
pub(crate) struct DescendantUnsettled {
    pub parent_exchange_id: Option<String>,
    pub agent_id: String,
    pub exchange_id: String,
    pub state: Option<crate::exchange::ExchangeState>,
    pub obligation: DescendantObligation,
}

impl SqliteStore {
    /// Require every listed exchange and each exchange it delegated to be terminal.
    ///
    /// Checkpoint capture, finalization, and rollback all rely on this one predicate, so the
    /// failure is typed and names the unsettled exchange rather than the calling operation.
    pub(crate) fn require_settled_exchange_tree(
        &self,
        session_id: &str,
        roots: &[String],
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.read_snapshot(|| {
                Self::indexed_rollback_scope(&self.connection, session_id, roots).map(|_| ())
            });
        }
        self.require_settled_from(
            session_id,
            roots.iter().map(|id| (id.clone(), None, None)).collect(),
        )
    }

    /// Require every exchange that `parent` delegated, transitively, to be terminal.
    ///
    /// The parent itself may still be finalizing; this is the precondition for committing it.
    pub(crate) fn require_settled_descendants(&self, parent: &Exchange) -> Result<()> {
        if self.uses_event_history() {
            return self.require_event_descendants(&parent.session_id, &parent.id);
        }
        self.require_settled_from(
            &parent.session_id,
            parent
                .node_list
                .iter()
                .filter_map(|node| match node {
                    ExchangeNode::AgentReference { agent } => Some((
                        agent.child_exchange_id.clone(),
                        Some(parent.id.clone()),
                        Some(agent.child_agent_id.clone()),
                    )),
                    _ => None,
                })
                .collect(),
        )
    }

    fn require_event_descendants(&self, session_id: &str, parent_id: &str) -> Result<()> {
        use rusqlite::{OptionalExtension, params};
        let pending = self.connection.query_row(
            "WITH RECURSIVE descendants(parent_id, exchange_id) AS (
                 SELECT edge.parent_exchange_id, edge.child_exchange_id
                 FROM exchange AS parent JOIN delegation AS edge ON edge.parent_exchange_id = parent.id
                 WHERE parent.id = ?1 AND parent.session_id = ?2 AND edge.report_state <> 'retired'
                 UNION
                 SELECT edge.parent_exchange_id, edge.child_exchange_id
                 FROM descendants JOIN delegation AS edge ON edge.parent_exchange_id = descendants.exchange_id
                 WHERE edge.report_state <> 'retired'
             )
             SELECT descendants.parent_id,
                 COALESCE(child.session_id, (
                     SELECT json_extract(admitted.details, '$.child_session_id')
                     FROM exchange AS assigning
                     JOIN session_event AS admitted ON admitted.session_id = assigning.session_id
                         AND admitted.exchange_id = assigning.id AND admitted.kind = 'delegation'
                     WHERE assigning.id = descendants.parent_id
                         AND admitted.item_id = descendants.exchange_id
                 )),
                 descendants.exchange_id, child.state,
                 EXISTS (
                     SELECT 1 FROM session_event AS requested
                     WHERE requested.exchange_id = child.id AND requested.kind = 'turn_requested'
                       AND NOT EXISTS (
                           SELECT 1 FROM session_event AS finished
                           WHERE finished.turn_id = requested.turn_id AND finished.kind = 'turn_finished'
                       )
                 ) AS has_open_turn
             FROM descendants LEFT JOIN exchange AS child ON child.id = descendants.exchange_id
             WHERE child.id IS NULL OR child.state IN ('queued', 'running', 'finalizing') OR has_open_turn
             LIMIT 1",
            params![parent_id, session_id],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, Option<String>>(1)?, row.get(2)?, row.get::<_, Option<String>>(3)?, row.get::<_, bool>(4)?)),
        ).optional()?;
        if let Some((parent_id, child_session, exchange_id, state, has_open_turn)) = pending {
            let child_session = child_session.with_context(|| {
                format!("delegation for exchange {exchange_id} has no retained child identity")
            })?;
            let (agent_id, obligation) = if state.is_none() {
                (child_session, DescendantObligation::Missing)
            } else {
                let obligation = if has_open_turn {
                    DescendantObligation::RunningTurn
                } else {
                    DescendantObligation::Unfinished
                };
                (
                    crate::session::HarnessSession::primary_agent_id(&child_session),
                    obligation,
                )
            };
            return Err(DescendantUnsettled {
                parent_exchange_id: Some(parent_id),
                agent_id,
                exchange_id,
                state: state
                    .map(|value| serde_json::from_value(serde_json::Value::String(value)))
                    .transpose()?,
                obligation,
            }
            .into());
        }
        Ok(())
    }

    /// Walk a delegation tree from exchange identities with their known referencing parent.
    fn require_settled_from(
        &self,
        session_id: &str,
        mut pending: Vec<(String, Option<String>, Option<String>)>,
    ) -> Result<()> {
        let records = self.list_exchange_without_tool_output(
            "SELECT payload FROM exchange_record WHERE session_id=?1",
            [session_id],
        )?;
        let by_id: HashMap<_, _> = records
            .iter()
            .map(|exchange| (exchange.id.as_str(), exchange))
            .collect();
        let mut visited = HashSet::new();
        while let Some((id, parent_exchange_id, delegated_agent_id)) = pending.pop() {
            if !visited.insert(id.clone()) {
                continue;
            }
            let unsettled = |exchange: Option<&Exchange>, obligation| DescendantUnsettled {
                parent_exchange_id: parent_exchange_id.clone(),
                agent_id: exchange.map_or_else(
                    || delegated_agent_id.clone().unwrap_or_default(),
                    |exchange| exchange.agent_id.clone(),
                ),
                exchange_id: id.clone(),
                state: exchange.map(Exchange::state),
                obligation,
            };
            let Some(exchange) = by_id.get(id.as_str()).copied() else {
                return Err(unsettled(None, DescendantObligation::Missing).into());
            };
            if delegated_agent_id
                .as_ref()
                .is_some_and(|agent_id| *agent_id != exchange.agent_id)
            {
                return Err(unsettled(Some(exchange), DescendantObligation::OwnerMismatch).into());
            }
            if !exchange.is_finished() {
                return Err(unsettled(Some(exchange), DescendantObligation::Unfinished).into());
            }
            if exchange
                .turn
                .iter()
                .any(|turn| turn.state() == crate::turn::TurnState::Running)
            {
                return Err(unsettled(Some(exchange), DescendantObligation::RunningTurn).into());
            }
            for node in &exchange.node_list {
                if let ExchangeNode::AgentReference { agent } = node {
                    pending.push((
                        agent.child_exchange_id.clone(),
                        Some(exchange.id.clone()),
                        Some(agent.child_agent_id.clone()),
                    ));
                }
            }
        }
        Ok(())
    }

    /// Capture rollback evidence without changing task or conversation state.
    pub(crate) fn prepare_rollback(
        &self,
        session: &crate::session::HarnessSession,
        roots: &[String],
    ) -> Result<PreparedRollback> {
        if self.uses_event_history() {
            let owner = self
                .session_lock
                .get(&session.id)
                .context("rollback requires the session lock")?;
            ensure!(
                session.lease_owner.as_deref() == Some(owner.client_id.as_str()),
                "Harness session lease ownership changed"
            );
            return Ok(PreparedRollback {
                legacy: None,
                indexed: Some(self.prepare_indexed_rollback(session, roots)?),
            });
        }
        use crate::exchange::HistoryDisposition;
        let session_id = &session.id;
        let expected_session: String = self.connection.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [session_id],
            |row| row.get(0),
        )?;
        let stored = super::decode_current_session(&expected_session)?
            .context("rollback session is unavailable")?;
        ensure!(
            stored.lease_owner == session.lease_owner,
            "Harness session lease ownership changed"
        );
        let expected_exchanges = self
            .connection
            .prepare(
                "SELECT exchange_record.id,exchange_record.payload,source.revision FROM exchange_record
                 LEFT JOIN exchange_source_order AS source ON source.exchange_id=exchange_record.id
                 WHERE session_id=?1",
            )?
            .query_map([session_id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        self.require_settled_exchange_tree(session_id, roots)?;
        let records = self.list_exchange_without_tool_output(
            "SELECT payload FROM exchange_record WHERE session_id=?1",
            [session_id],
        )?;
        let mut by_id: HashMap<_, _> = records
            .into_iter()
            .map(|exchange| (exchange.id.clone(), exchange))
            .collect();
        let mut updates = Vec::new();
        for (index, root) in roots.iter().enumerate() {
            let disposition = if index == 0 {
                HistoryDisposition::RolledBack
            } else {
                HistoryDisposition::Superseded
            };
            let mut pending = vec![root.clone()];
            while let Some(id) = pending.pop() {
                let Some(mut exchange) = by_id.remove(&id) else {
                    continue;
                };
                for node in &exchange.node_list {
                    if let ExchangeNode::AgentReference { agent } = node {
                        pending.push(agent.child_exchange_id.clone());
                    }
                }
                exchange.set_disposition(disposition)?;
                updates.push(exchange);
            }
        }
        let retired_events = match roots
            .first()
            .and_then(|root| updates.iter().find(|exchange| &exchange.id == root))
        {
            Some(first) => self.retired_session_events(session_id, first)?,
            None => Vec::new(),
        };
        Ok(PreparedRollback {
            indexed: None,
            legacy: Some(LegacyRollback {
                session: session.clone(),
                expected_session,
                expected_exchanges,
                updates,
                retired_events,
            }),
        })
    }

    /// Re-own the session rows recorded since `first` began to `first`, so they retire with it.
    ///
    /// Task lifecycle, configuration, and compaction rows recorded during the rolled-back
    /// interactions describe history the rollback removes; owned by the first rolled-back
    /// exchange, the timeline hides them with it. A rename or a fork origin describes the session
    /// itself and stays.
    fn retired_session_events(
        &self,
        session_id: &str,
        first: &Exchange,
    ) -> Result<Vec<RetiredSessionEvent>> {
        use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};
        let stored = self
            .connection
            .prepare("SELECT id,payload FROM session_event_record WHERE session_id=?1")?
            .query_map([session_id], |row| Ok((row.get(0)?, row.get(1)?)))?
            .collect::<rusqlite::Result<Vec<(String, String)>>>()?;
        let owner = TimelineOwner::exchange(first);
        let mut retired = Vec::new();
        for (id, expected) in stored {
            let mut event: SessionEventRecord = super::decode(&expected)?;
            if !matches!(event.owner, TimelineOwner::Session { .. })
                || event.created_at_ms < first.created_at_ms
                || matches!(
                    event.detail,
                    SessionEventKind::Renamed { .. } | SessionEventKind::Forked { .. }
                )
            {
                continue;
            }
            event.owner = owner.clone();
            retired.push(RetiredSessionEvent {
                id,
                expected,
                replacement: super::encode(&event)?,
            });
        }
        Ok(retired)
    }

    /// Commit rollback history and the replacement provider identity together.
    pub(crate) fn record_rollback(
        &mut self,
        session: &crate::session::HarnessSession,
        roots: &[String],
    ) -> Result<()> {
        let prepared = self.prepare_rollback(session, roots)?;
        prepared.validate_owner(self, &session.id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        prepared.apply(&transaction)?;
        transaction.commit()?;
        self.refresh_admission_membership(&session.id)
    }

    /// Resolve a child selection to the primary exchange that owns its checkpoint.
    pub(crate) fn checkpoint_owner(&self, session_id: &str, exchange_id: &str) -> Result<String> {
        if self.uses_event_history() {
            return self.indexed_checkpoint_owner(session_id, exchange_id);
        }
        let records = self.list_exchange_without_tool_output(
            "SELECT payload FROM exchange_record WHERE session_id=?1",
            [session_id],
        )?;
        let by_id: HashMap<_, _> = records
            .iter()
            .map(|exchange| (exchange.id.as_str(), exchange))
            .collect();
        let mut current = exchange_id;
        let mut visited = HashSet::new();
        loop {
            ensure!(
                visited.insert(current),
                "checkpoint ownership contains a cycle"
            );
            let exchange = by_id
                .get(current)
                .context("selected exchange is missing from this session")?;
            let mut parents = records.iter().filter(|parent| {
                parent.node_list.iter().any(|node| {
                    matches!(node,
                        ExchangeNode::AgentReference { agent }
                            if agent.child_exchange_id == exchange.id
                                && agent.child_agent_id == exchange.agent_id
                    )
                })
            });
            let Some(parent) = parents.next() else {
                return Ok(exchange.id.clone());
            };
            ensure!(
                parents.next().is_none(),
                "child exchange has multiple checkpoint owners"
            );
            current = &parent.id;
        }
    }
}

impl SqliteStore {
    pub(crate) fn capture_timeline_owner(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<crate::timeline::TimelineOwner> {
        let exchange = self
            .load_exchange_metadata(exchange_id)?
            .context("timeline event owner does not exist")?;
        ensure!(
            exchange.session_id == session_id,
            "timeline event crosses session ownership"
        );
        Ok(crate::timeline::TimelineOwner::exchange(&exchange))
    }

    pub(crate) fn validate_timeline_owner(
        &self,
        owner: &crate::timeline::TimelineOwner,
    ) -> Result<()> {
        ensure!(
            !owner.session_id().is_empty(),
            "timeline owner requires a session identity"
        );
        if let crate::timeline::TimelineOwner::Exchange {
            exchange_id,
            node_count,
            ..
        } = owner
        {
            let exchange = if self.uses_event_history() && *node_count != 0 {
                self.load_event_exchange_with_message_nodes(exchange_id)?
            } else {
                self.load_exchange_metadata(exchange_id)?
            }
            .context("timeline event owner does not exist")?;
            owner.validate_exchange(&exchange)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::{DescendantObligation, DescendantUnsettled};
    use crate::agent::{Agent, AgentSource, AgentTask};
    use crate::session::SessionStore;
    use anyhow::{Context, Result};

    /// An unfinished delegated child names itself, its owner, and its parent in the typed error,
    /// and settles the tree once it reaches a terminal outcome.
    #[test]
    fn unsettled_descendant_is_identified_until_it_finishes() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let mut store = super::SqliteStore::open(temporary.path())?;
        let root = super::super::test::session("session", "workspace");
        store.save_session(&root)?;
        store.save_agent_run(&Agent::primary("session", 0))?;
        let mut agent = Agent::pending("session", "explorer", "explorer", 1);
        agent.selection = Some(super::super::test::managed_child_selection(
            &root, "explorer",
        )?);
        let mut parent =
            crate::exchange::Exchange::agent_admission("session", 1, "delegate".into(), 1);
        let task = AgentTask {
            id: "child-task".into(),
            session_id: "session".into(),
            agent_id: agent.id.clone(),
            operation_id: "operation".into(),
            ordinal: 1,
            source: AgentSource::Model,
            parent_exchange_id: parent.id.clone(),
            message: "inspect".into(),
            state: crate::exchange::ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        let triggers = if store.uses_event_history() {
            store.save_event_exchange_opening(&parent)?;
            "CREATE TEMP TRIGGER forbid_delegation_parent_rewrite BEFORE UPDATE ON exchange
             WHEN OLD.session_id='session'
             BEGIN SELECT RAISE(ABORT,'delegation rewrote the parent'); END;
             CREATE TEMP TRIGGER refuse_admitted_task BEFORE INSERT ON session_event
             WHEN NEW.kind='assignment_opened'
             BEGIN SELECT RAISE(ABORT,'child task unavailable'); END;"
        } else {
            store.save_exchange(&parent)?;
            "CREATE TEMP TRIGGER forbid_delegation_parent_rewrite BEFORE UPDATE ON exchange_record
             WHEN OLD.agent_id='session:agent:primary'
             BEGIN SELECT RAISE(ABORT,'delegation rewrote the parent'); END;
             CREATE TEMP TRIGGER refuse_admitted_task BEFORE INSERT ON agent_task_record
             BEGIN SELECT RAISE(ABORT,'child task unavailable'); END;"
        };
        parent.append_agent_task(&task)?;
        store.connection().execute_batch(triggers)?;
        let failed = store
            .admit_agent_task(&agent, &task, &parent, None)
            .unwrap_err();
        assert!(format!("{failed:#}").contains("child task unavailable"));
        assert!(store.load_exchange(&task.id)?.is_none());
        let before = store.load_exchange(&parent.id)?.context("stored parent")?;
        assert_eq!(before.source_node_count(), 0);
        assert!(store.list_agent_task("session")?.is_empty());
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_admitted_task")?;
        store.admit_agent_task(&agent, &task, &parent, None)?;
        let saved = store
            .load_exchange(&parent.id)?
            .context("committed parent")?;
        assert_eq!(saved.source_node_count(), 1);
        assert_eq!(
            saved.source_node(0).map(crate::exchange::ExchangeNode::id),
            parent.source_node(0).map(crate::exchange::ExchangeNode::id)
        );
        let mut child = store.load_exchange(&task.id)?.context("child admitted")?;
        if store.uses_event_history() {
            assert_eq!(child.session_id, agent.id);
        }
        let error = store.require_settled_descendants(&parent).unwrap_err();
        let unsettled = error
            .downcast_ref::<DescendantUnsettled>()
            .context("the guard reports a typed descendant")?;
        assert_eq!(unsettled.exchange_id, task.id);
        assert_eq!(unsettled.agent_id, child.agent_id);
        assert_eq!(
            unsettled.parent_exchange_id.as_deref(),
            Some(parent.id.as_str())
        );
        assert_eq!(unsettled.obligation, DescendantObligation::Unfinished);
        assert!(!format!("{error:#}").contains("rollback"));
        child.finish(crate::exchange::ExchangeOutcome::Cancelled, 2)?;
        let mut cancelled = task.clone();
        cancelled.state = crate::exchange::ExchangeState::Cancelled;
        cancelled.completed_at_ms = Some(2);
        store.complete_agent_task(&agent, &cancelled, &child)?;
        store.require_settled_descendants(&parent)?;
        Ok(())
    }
}
