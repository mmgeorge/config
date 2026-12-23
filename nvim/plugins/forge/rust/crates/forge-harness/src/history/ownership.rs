use super::SqliteStore;
use crate::error::{Context, Result, ensure};

/// Freeze the exact history and replacement session for an atomic rollback commit.
pub(crate) struct PreparedRollback(IndexedRollback);

/// Carry the indexed provider, history, and task boundary until rollback commits.
pub(in crate::history) struct IndexedRollback {
    pub(in crate::history) replacement: crate::session::HarnessSession,
    pub(in crate::history) evidence: String,
    pub(in crate::history) roots: Vec<String>,
}

/// Name a pending provider input removed by a committed rollback.
pub(in crate::history) struct RemovedRollbackInput {
    /// Exact recipient generation captured during the rollback.
    pub(in crate::history) inbox: std::sync::Arc<super::pending_messages::PendingInbox>,
    /// Identity of the queued input.
    pub(in crate::history) id: String,
}

/// Collect the resident updates to publish after rollback commits.
pub(in crate::history) struct RollbackPublication {
    /// Inputs to retire from their original inboxes.
    pub(in crate::history) removed_inputs: Vec<RemovedRollbackInput>,
    /// Owners whose stored questions may have changed.
    pub(in crate::history) question_sessions: Vec<String>,
    /// Retired standalone notice row IDs and original operation identities.
    pub(in crate::history) retired_notices: Vec<(i64, String)>,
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

    pub(super) fn apply(
        &self,
        transaction: &rusqlite::Transaction<'_>,
        writer: Option<&super::writer::HistoryWriter>,
    ) -> Result<RollbackPublication> {
        SqliteStore::apply_indexed_rollback(transaction, &self.0, writer)
    }
}

pub(crate) use forge_history::exchange::rollback::DescendantUnsettled;
use forge_history::exchange::rollback::{indexed_checkpoint_owner, indexed_rollback_scope};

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
        self.read_snapshot(|| {
            indexed_rollback_scope(&self.connection, session_id, roots)
                .map(|_| ())
                .map_err(crate::HarnessError::from)
        })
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
        Ok(PreparedRollback(
            self.prepare_indexed_rollback(session, roots)?,
        ))
    }

    /// Commit rollback history and the replacement provider identity together.
    pub(crate) fn record_rollback(
        &mut self,
        session: &crate::session::HarnessSession,
        roots: &[String],
    ) -> Result<()> {
        let prepared = self.prepare_rollback(session, roots)?;
        prepared.validate_owner(self, &session.id)?;
        let writer = super::writer::HistoryWriter::started(&self.data_root);
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let publication = prepared.apply(&transaction, writer.as_ref())?;
        let question_refreshes = publication
            .question_sessions
            .iter()
            .map(|session| {
                crate::session::questions::prepare_snapshot_refresh(
                    &self.data_root,
                    session,
                    &transaction,
                )
            })
            .collect::<Result<Vec<_>>>()?;
        transaction.commit()?;
        self.publish_rollback_input_removal(publication.removed_inputs);
        for refresh in question_refreshes.into_iter().flatten() {
            refresh.publish();
        }
        self.refresh_admission_membership(&session.id)
    }

    /// Remove the committed rollback inputs from any attached recipient inboxes.
    pub(super) fn publish_rollback_input_removal(&self, removed: Vec<RemovedRollbackInput>) {
        for input in removed {
            input.inbox.remove(&input.id);
        }
    }

    /// Resolve a child selection to the primary exchange that owns its checkpoint.
    pub(crate) fn checkpoint_owner(&self, session_id: &str, exchange_id: &str) -> Result<String> {
        indexed_checkpoint_owner(&self.connection, session_id, exchange_id)
            .map_err(crate::HarnessError::from)
    }
}

impl SqliteStore {
    pub(crate) fn capture_timeline_owner(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<forge_exchange::timeline::TimelineOwner> {
        let exchange = self
            .load_exchange_metadata(exchange_id)?
            .context("timeline event owner does not exist")?;
        ensure!(
            exchange.session_id == session_id,
            "timeline event crosses session ownership"
        );
        Ok(forge_exchange::timeline::TimelineOwner::exchange(&exchange))
    }

    pub(crate) fn validate_timeline_owner(
        &self,
        owner: &forge_exchange::timeline::TimelineOwner,
    ) -> Result<()> {
        ensure!(
            !owner.session_id().is_empty(),
            "timeline owner requires a session identity"
        );
        if let forge_exchange::timeline::TimelineOwner::Exchange {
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
