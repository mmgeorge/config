#[cfg(test)]
use crate::storage::event_store::exchange::ExchangeFixture as _;
use std::collections::BTreeSet;

use crate::error::{Result, ensure};
use forge_harness_storage::exchange::rollback::{
    RollbackExchange, indexed_rollback_scope, record_rewind, snapshot,
};
use forge_provider_api::CheckpointId;
use rusqlite::Connection;

use crate::{
    exchange::HistoryDisposition,
    session::HarnessSession,
    storage::{
        SqliteStore,
        ownership::{IndexedRollback, RemovedRollbackInput, RollbackPublication},
    },
};

use super::super::{notice, question, session::observation};
use super::ExchangeOwner;

impl SqliteStore {
    /// Capture the exact committed conversation before publishing a rewound provider boundary.
    pub(in crate::storage) fn prepare_indexed_rollback(
        &self,
        session: &HarnessSession,
        roots: &[String],
    ) -> Result<IndexedRollback> {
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
            Ok(IndexedRollback {
                replacement: session.clone(),
                roots: roots.to_vec(),
                evidence,
            })
        })
    }

    /// Retire history and generated inputs with the task change and native rewind boundary.
    pub(in crate::storage) fn apply_indexed_rollback(
        connection: &Connection,
        rollback: &IndexedRollback,
        writer: Option<&crate::storage::writer::HistoryWriter>,
    ) -> Result<RollbackPublication> {
        ensure!(
            !connection.is_autocommit(),
            "rollback requires a write transaction"
        );
        let session = &rollback.replacement;
        let scope = indexed_rollback_scope(connection, &session.id, &rollback.roots)?;
        ensure!(
            snapshot(connection, &session.id, &scope)? == rollback.evidence,
            "rollback history or provider boundary changed before commit"
        );
        let now = session.updated_at_ms;
        for entry in &scope {
            let owner = ExchangeOwner {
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
            owner.record_rollback(connection, disposition, now)?;
        }
        let mut publication = retire_pending_work(connection, &scope, writer)?;
        if let Some(root) = rollback.roots.first()
            && let Some(first) = scope.iter().find(|entry| entry.id == *root)
        {
            publication.retired_notices =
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
        observation::set_checkpoint(connection, &session.id, checkpoint, now)?;
        observation::set_compaction_attempt(connection, &session.id, None)?;
        Ok(publication)
    }
}

fn retire_pending_work(
    connection: &Connection,
    scope: &[RollbackExchange],
    writer: Option<&crate::storage::writer::HistoryWriter>,
) -> Result<RollbackPublication> {
    let mut recipients = BTreeSet::new();
    let mut removed_exchanges = BTreeSet::new();
    for entry in scope {
        question::retire_for_exchange(
            connection,
            ExchangeOwner {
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
        let Some(inbox) = writer.and_then(|writer| writer.pending(recipient)) else {
            continue;
        };
        for pending in inbox.snapshot() {
            if pending
                .decode()?
                .invalidated_by(connection, recipient, &removed_exchanges)?
            {
                removed.push(RemovedRollbackInput {
                    inbox: inbox.clone(),
                    id: pending.id.clone(),
                });
            }
        }
    }
    Ok(RollbackPublication {
        removed_inputs: removed,
        question_sessions: recipients.into_iter().map(str::to_owned).collect(),
        retired_notices: Vec::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;
    use crate::provider::ProviderInput;
    use crate::session::SessionStore;
    use crate::storage::test::session;

    #[test]
    fn rollback_requires_the_prepared_frontier_and_commits_the_rewind_with_history() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut replacement = store.acquire_session_lease("session", "test-owner")?;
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
        let writer = crate::storage::writer::HistoryWriter::for_root(directory.path())?;
        let inbox = writer.attach_pending("session", Default::default())?;
        for (id, owner) in [("kept-report", "1"), ("removed-report", "2")] {
            let input = crate::storage::pending_messages::PendingMessage::prepare_steering(
                id.to_owned(),
                "session".to_owned(),
                &ProviderInput::from_user_text("Report"),
                owner,
            )?;
            inbox.publish(input);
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
        let owner = ExchangeOwner {
            session_id: "session",
            exchange_id: "2",
        };
        assert_eq!(
            owner.disposition(&store.connection)?,
            HistoryDisposition::Current
        );
        assert_eq!(inbox.snapshot().len(), 2);
        store.record_rollback(&replacement, &roots)?;
        assert_eq!(
            owner.disposition(&store.connection)?,
            HistoryDisposition::RolledBack
        );
        let pending = inbox.snapshot();
        assert_eq!(
            pending
                .iter()
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            ["kept-report"]
        );
        let loaded = store.acquire_session_lease("session", "test-owner")?;
        assert_eq!(loaded.provider_checkpoint_id.as_deref(), Some("rewound"));
        Ok(())
    }
}
