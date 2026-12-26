use crate::error::{Context, Result, ensure};
use crate::session_info::SessionInfo;
use forge_exchange::HistoryDisposition;
use forge_history::exchange::rollback::{
    RollbackExchange, checkpoint_exchange_id, indexed_rollback_scope, record_rewind, snapshot,
};
use forge_provider_api::CheckpointId;
use rusqlite::Connection;
use std::collections::BTreeSet;

use super::{HistoryStore, exchange::ExchangeKey, notice, question, session::resume};

/// Freeze the exact history and replacement session for an atomic rollback commit.
pub(crate) struct PreparedRollback {
    replacement: SessionInfo,
    evidence: String,
    roots: Vec<String>,
}

/// Name a pending provider input removed by a committed rollback.
pub(in crate::history) struct RemovedRollbackInput {
    /// Exact recipient generation captured during the rollback.
    pub(in crate::history) pending_inputs: std::sync::Arc<super::pending_messages::PendingInputs>,
    /// Identity of the queued input.
    pub(in crate::history) id: String,
}

/// Collect live updates to publish after rollback commits.
pub(in crate::history) struct RollbackChanges {
    /// Inputs to retire from their original inboxes.
    pub(in crate::history) removed_inputs: Vec<RemovedRollbackInput>,
    /// Sessions whose stored questions may have changed.
    pub(in crate::history) question_sessions: Vec<String>,
    /// Retired standalone notice row IDs and original operation identities.
    pub(in crate::history) retired_notices: Vec<(i64, String)>,
}

impl PreparedRollback {
    /// Check that the captured lease still authorizes this rollback.
    pub(super) fn validate_lease(&self, store: &HistoryStore, session_id: &str) -> Result<()> {
        ensure!(
            self.replacement.id == session_id,
            "rollback belongs to another session"
        );
        let client_id = self
            .replacement
            .lease_owner
            .as_deref()
            .context("rollback has no session lease")?;
        store.session_lease(session_id, client_id)?;
        Ok(())
    }

    /// Retire history and generated inputs with the task change and native rewind boundary.
    pub(super) fn apply(
        &self,
        connection: &rusqlite::Transaction<'_>,
        writer: Option<&crate::history::writer::HistoryWriter>,
    ) -> Result<RollbackChanges> {
        ensure!(
            !connection.is_autocommit(),
            "rollback requires a write transaction"
        );
        let session = &self.replacement;
        let scope = indexed_rollback_scope(connection, &session.id, &self.roots)?;
        ensure!(
            snapshot(connection, &session.id, &scope)? == self.evidence,
            "rollback history or provider boundary changed before commit"
        );
        let now = session.updated_at_ms;
        for entry in &scope {
            let exchange_key = ExchangeKey {
                session_id: &entry.session_id,
                exchange_id: &entry.id,
            };
            if entry.disposition != HistoryDisposition::Current {
                continue;
            }
            let disposition = if entry.root == 0 {
                HistoryDisposition::RolledBack
            } else {
                HistoryDisposition::Superseded
            };
            exchange_key.record_rollback(connection, disposition, now)?;
        }
        let mut changes = retire_pending_work(connection, &scope, writer)?;
        if let Some(root) = self.roots.first()
            && let Some(first) = scope.iter().find(|entry| entry.id == *root)
        {
            changes.retired_notices =
                notice::retire_standalone_tasks(connection, &session.id, first.created_at_ms, now)?;
        }
        record_rewind(
            connection,
            &session.id,
            session.provider.as_str(),
            session.provider_session_id.as_deref(),
            now,
        )?;
        let checkpoint = session
            .provider_checkpoint_id
            .as_deref()
            .map(CheckpointId::new)
            .transpose()?;
        resume::set_checkpoint(connection, &session.id, checkpoint, now)?;
        Ok(changes)
    }
}

impl HistoryStore {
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

    /// Capture rollback evidence while the session holds its lease.
    pub(crate) fn prepare_rollback(
        &self,
        session: &SessionInfo,
        roots: &[String],
    ) -> Result<PreparedRollback> {
        let lease = self
            .session_leases
            .get(&session.id)
            .context("rollback requires the session lock")?;
        ensure!(
            session.lease_owner.as_deref() == Some(lease.client_id.as_str()),
            "Harness session lease ownership changed"
        );
        self.read_snapshot(|| {
            let scope = indexed_rollback_scope(&self.connection, &session.id, roots)?;
            if let Some(root) = roots.first() {
                ensure!(
                    scope.iter().any(|entry| &entry.id == root
                        && entry.disposition == HistoryDisposition::Current),
                    "rollback exchange has already been retired"
                );
            }
            let evidence = snapshot(&self.connection, &session.id, &scope)?;
            Ok(PreparedRollback {
                replacement: session.clone(),
                roots: roots.to_vec(),
                evidence,
            })
        })
    }

    /// Commit rollback history and the replacement provider identity together.
    #[cfg(test)]
    pub(crate) fn record_rollback(
        &mut self,
        session: &SessionInfo,
        roots: &[String],
    ) -> Result<()> {
        let prepared = self.prepare_rollback(session, roots)?;
        prepared.validate_lease(self, &session.id)?;
        let writer = super::writer::HistoryWriter::started(&self.data_root);
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let changes = prepared.apply(&transaction, writer.as_ref())?;
        let question_refreshes = changes
            .question_sessions
            .iter()
            .map(|session| {
                super::question_cache::prepare_snapshot_refresh(
                    &self.session_caches,
                    session,
                    &transaction,
                )
            })
            .collect::<Result<Vec<_>>>()?;
        transaction.commit()?;
        remove_queued_inputs(changes.removed_inputs);
        for refresh in question_refreshes.into_iter().flatten() {
            refresh.publish();
        }
        self.refresh_cached_exchanges(&session.id)
    }

    /// Resolve a child selection to the primary exchange that owns its checkpoint.
    /// Verify that the selected exchange belongs to this session and return its stored ID.
    pub(crate) fn checkpoint_exchange_id(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<String> {
        checkpoint_exchange_id(&self.connection, session_id, exchange_id)
            .map_err(crate::HarnessError::from)
    }
}

/// Remove inputs from live queues after committing the rollback.
pub(super) fn remove_queued_inputs(removed: Vec<RemovedRollbackInput>) {
    for input in removed {
        input.pending_inputs.remove(&input.id);
    }
}

fn retire_pending_work(
    connection: &Connection,
    scope: &[RollbackExchange],
    writer: Option<&crate::history::writer::HistoryWriter>,
) -> Result<RollbackChanges> {
    let mut recipients = BTreeSet::new();
    let mut removed_exchanges = BTreeSet::new();
    for entry in scope {
        question::retire_for_exchange(
            connection,
            ExchangeKey {
                session_id: &entry.session_id,
                exchange_id: &entry.id,
            },
            "The owning exchange was rolled back.",
        )?;
        recipients.insert(entry.session_id.as_str());
        removed_exchanges.insert(entry.id.as_str());
    }
    let mut removed = Vec::new();
    for &recipient in &recipients {
        let Some(pending_inputs) = writer.and_then(|writer| writer.pending(recipient)) else {
            continue;
        };
        for pending in pending_inputs.snapshot() {
            if pending.invalidated_by(connection, recipient, &removed_exchanges)? {
                removed.push(RemovedRollbackInput {
                    pending_inputs: pending_inputs.clone(),
                    id: pending.id.clone(),
                });
            }
        }
    }
    Ok(RollbackChanges {
        removed_inputs: removed,
        question_sessions: recipients.into_iter().map(str::to_owned).collect(),
        retired_notices: Vec::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::history::exchange::ExchangeFixture as _;
    use crate::history::test::session;
    use crate::session::provider::ProviderInput;

    #[test]
    fn rollback_requires_the_prepared_frontier_and_commits_the_rewind_with_history() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = HistoryStore::open(directory.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut replacement = store
            .acquire_session_settings("session", "test-owner")?
            .session;
        let transaction = store.connection.transaction()?;
        transaction.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
             VALUES (1, 'session', 3, 1, 3, 0, '/workspace'), (2, 'session', 3, 4, 15, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
               VALUES (1, 2, 'codex', 2, 5, 14);
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
                                    outcome)
               VALUES ('session', 2, 1, 'tool', 6, 0, 'Command', 0);",
        )?;
        transaction.commit()?;
        let writer = crate::history::writer::HistoryWriter::for_root(directory.path())?;
        let pending_inputs = std::sync::Arc::default();
        writer.attach_pending("session", &pending_inputs)?;
        for (id, exchange_id) in [("kept-report", "1"), ("removed-report", "2")] {
            let input = crate::history::pending_messages::PendingMessage::prepare_steering(
                id.to_owned(),
                "session".to_owned(),
                &ProviderInput::from_user_text("Report"),
                exchange_id,
            )?;
            pending_inputs.publish(input);
        }
        let roots = ["2".to_owned()];
        replacement.updated_at_ms = 18;
        replacement.provider_checkpoint_id = Some("rewound".into());
        let prepared = store.prepare_rollback(&replacement, &roots)?;
        store.connection.execute(
            "UPDATE tool_call SET input_text = 'changed arguments' WHERE exchange_id = 2 AND item_id = 'tool'",
            [],
        )?;
        let transaction = store.connection.transaction()?;
        let error = prepared
            .apply(&transaction, Some(&writer))
            .err()
            .context("stale rollback was accepted")?;
        assert!(
            error
                .to_string()
                .contains("rollback history or provider boundary changed")
        );
        transaction.rollback()?;
        let exchange_key = ExchangeKey {
            session_id: "session",
            exchange_id: "2",
        };
        assert_eq!(
            exchange_key.disposition(&store.connection)?,
            HistoryDisposition::Current
        );
        assert_eq!(pending_inputs.snapshot().len(), 2);
        store.record_rollback(&replacement, &roots)?;
        assert_eq!(
            exchange_key.disposition(&store.connection)?,
            HistoryDisposition::RolledBack
        );
        let pending = pending_inputs.snapshot();
        assert_eq!(
            pending
                .iter()
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            ["kept-report"]
        );
        let loaded = store
            .acquire_session_settings("session", "test-owner")?
            .session;
        assert_eq!(loaded.provider_checkpoint_id.as_deref(), Some("rewound"));
        Ok(())
    }
}
