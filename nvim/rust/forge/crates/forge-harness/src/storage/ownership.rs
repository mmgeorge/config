use super::SqliteStore;
use crate::exchange::Exchange;
use anyhow::{Context, Result, ensure};

/// Freeze the exact history and replacement session for an atomic rollback commit.
pub(crate) struct PreparedRollback(IndexedRollback);

/// Carry the indexed provider, history, and task boundary until rollback commits.
pub(in crate::storage) struct IndexedRollback {
    pub(in crate::storage) replacement: crate::session::HarnessSession,
    pub(in crate::storage) evidence: String,
    pub(in crate::storage) roots: Vec<String>,
}

impl PreparedRollback {
    pub(super) fn validate_owner(&self, store: &SqliteStore, session_id: &str) -> Result<()> {
        ensure!(
            self.0.replacement.id == session_id,
            "rollback belongs to another session"
        );
        let owner = self
            .0
            .replacement
            .lease_owner
            .as_deref()
            .context("rollback has no session lease")?;
        store.session_owner(session_id, owner)?;
        Ok(())
    }

    pub(super) fn apply(&self, transaction: &rusqlite::Transaction<'_>) -> Result<()> {
        SqliteStore::apply_indexed_rollback(transaction, &self.0)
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
        return self.read_snapshot(|| {
            Self::indexed_rollback_scope(&self.connection, session_id, roots).map(|_| ())
        });
    }

    /// Require every exchange that `parent` delegated, transitively, to be terminal.
    ///
    /// The parent itself may still be finalizing; this is the precondition for committing it.
    pub(crate) fn require_settled_descendants(&self, parent: &Exchange) -> Result<()> {
        return self.require_event_descendants(&parent.session_id, &parent.id);
    }

    fn require_event_descendants(&self, session_id: &str, parent_id: &str) -> Result<()> {
        use super::event_store::{admission::read_id, state_code::StateCode};
        use rusqlite::{OptionalExtension, params};
        let pending = self
            .connection
            .query_row(
                "WITH RECURSIVE tree(id, session_id, assigning_exchange_id, state) AS (
                 SELECT id, session_id, assigning_exchange_id, state FROM exchange
                 WHERE id = ?1 AND session_id = ?2
                 UNION
                 SELECT child.id, child.session_id, child.assigning_exchange_id, child.state
                 FROM tree JOIN exchange AS child ON child.assigning_exchange_id = tree.id
             )
             SELECT child.assigning_exchange_id, child.session_id, child.id, child.state,
                 EXISTS (
                     SELECT 1 FROM turn WHERE turn.exchange_id = child.id AND turn.state IN (0, 1)
                 ) AS has_open_turn,
                 0 AS broken_assignment
             FROM tree AS child
             WHERE child.id <> ?1 AND (child.state IN (0, 1, 2) OR has_open_turn)
             UNION ALL
             SELECT owner.id, json_extract(admitted.details, '$.child_session_id'),
                 CAST(admitted.item_id AS INTEGER), child.state, 0, 1
             FROM tree AS owner
             JOIN session_event AS admitted ON admitted.session_id = owner.session_id
                 AND admitted.exchange_id = owner.id AND admitted.kind = 'delegation'
             LEFT JOIN exchange AS child ON child.id = admitted.item_id
             WHERE child.id IS NULL OR child.assigning_exchange_id IS NOT owner.id
                 OR child.session_id IS NOT json_extract(admitted.details, '$.child_session_id')
             LIMIT 1",
                params![parent_id, session_id],
                |row| {
                    Ok((
                        read_id(row, 0)?,
                        row.get::<_, String>(1)?,
                        read_id(row, 2)?,
                        row.get::<_, Option<StateCode<crate::exchange::ExchangeState>>>(3)?
                            .map(|state| state.0),
                        row.get::<_, bool>(4)?,
                        row.get::<_, bool>(5)?,
                    ))
                },
            )
            .optional()?;
        if let Some((
            parent_id,
            child_session,
            exchange_id,
            state,
            has_open_turn,
            broken_assignment,
        )) = pending
        {
            let obligation = match (state, broken_assignment, has_open_turn) {
                (None, true, _) => DescendantObligation::Missing,
                (Some(_), true, _) => DescendantObligation::OwnerMismatch,
                (_, false, true) => DescendantObligation::RunningTurn,
                (_, false, false) => DescendantObligation::Unfinished,
            };
            return Err(DescendantUnsettled {
                parent_exchange_id: Some(parent_id),
                agent_id: crate::session::HarnessSession::primary_agent_id(&child_session),
                exchange_id,
                state,
                obligation,
            }
            .into());
        }
        Ok(())
    }

    /// Capture rollback evidence without changing task or conversation state.
    pub(crate) fn prepare_rollback(
        &self,
        session: &crate::session::HarnessSession,
        roots: &[String],
    ) -> Result<PreparedRollback> {
        let owner = self
            .session_lock
            .get(&session.id)
            .context("rollback requires the session lock")?;
        ensure!(
            session.lease_owner.as_deref() == Some(owner.client_id.as_str()),
            "Harness session lease ownership changed"
        );
        return Ok(PreparedRollback(
            self.prepare_indexed_rollback(session, roots)?,
        ));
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
        return self.indexed_checkpoint_owner(session_id, exchange_id);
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
            let exchange = if *node_count != 0 {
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
        store.save_allocated_exchange_opening(&mut parent, None, None)?;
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
        let triggers = {
            "CREATE TEMP TRIGGER forbid_delegation_parent_rewrite BEFORE UPDATE ON exchange
             WHEN OLD.session_id='session'
             BEGIN SELECT RAISE(ABORT,'delegation rewrote the parent'); END;
             CREATE TEMP TRIGGER refuse_admitted_task BEFORE INSERT ON session_event
             WHEN NEW.kind='assignment_opened'
             BEGIN SELECT RAISE(ABORT,'child task unavailable'); END;"
        };
        store.connection().execute_batch(triggers)?;
        let failed = store
            .admit_agent_task(&agent, &task, &parent, None)
            .unwrap_err();
        assert!(format!("{failed:#}").contains("child task unavailable"));
        assert!(store.list_agent_exchange(&agent.id)?.is_empty());
        let before = store.load_exchange(&parent.id)?.context("stored parent")?;
        assert_eq!(before.source_node_count(), 0);
        assert!(store.list_agent_task("session")?.is_empty());
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_admitted_task")?;
        let task = store.admit_agent_task(&agent, &task, &parent, None)?;
        parent.append_agent_task(&task)?;
        let saved = store
            .load_exchange(&parent.id)?
            .context("committed parent")?;
        assert_eq!(saved.source_node_count(), 1);
        assert_eq!(
            saved.source_node(0).map(crate::exchange::ExchangeNode::id),
            parent.source_node(0).map(crate::exchange::ExchangeNode::id)
        );
        let mut child = store.load_exchange(&task.id)?.context("child admitted")?;
        {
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
