use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

use crate::{
    exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition},
    session::HarnessSession,
    storage::{
        SqliteStore,
        ownership::{
            DescendantObligation, DescendantUnsettled, IndexedRollback, RemovedRollbackInput,
            RollbackPublication,
        },
    },
};

use super::super::{
    admission::{read_id, row_id},
    notice, pending_messages, question,
    session::observation,
    state_code::StateCode,
};
use super::ExchangeOwner;

/// Freeze the owning exchange and row facts that can invalidate a prepared rollback.
#[derive(Debug, Serialize)]
pub(in crate::storage) struct RollbackExchange {
    session_id: String,
    id: String,
    root: usize,
    created_at_ms: i64,
    disposition: HistoryDisposition,
    frontier: String,
}

impl SqliteStore {
    pub(in crate::storage) fn indexed_checkpoint_owner(
        &self,
        session: &str,
        selected: &str,
    ) -> Result<String> {
        self.connection
            .query_row(
                "WITH RECURSIVE ancestry(id) AS (
                 SELECT ?2 UNION
                 SELECT child.assigning_exchange_id FROM exchange AS child JOIN ancestry
                   ON child.id = ancestry.id
                 WHERE child.assigning_exchange_id IS NOT NULL
             )
             SELECT exchange.id FROM ancestry JOIN exchange ON exchange.id = ancestry.id
             WHERE exchange.session_id = ?1
               AND exchange.assigning_exchange_id IS NULL",
                params![session, row_id(selected)?],
                |row| read_id(row, 0),
            )
            .optional()?
            .context("selected exchange has no checkpoint owner in this session")
    }

    /// Validate local roots and every managed child before a native rewind.
    pub(in crate::storage) fn indexed_rollback_scope(
        connection: &Connection,
        session_id: &str,
        roots: &[String],
    ) -> Result<Vec<RollbackExchange>> {
        let mut statement = connection.prepare_cached(
            "WITH RECURSIVE tree(id, root) AS (
                 SELECT value, CAST(key AS INTEGER) FROM json_each(?1)
                 UNION
                 SELECT child.id, tree.root
                 FROM tree JOIN exchange AS child ON child.assigning_exchange_id = tree.id
             ), unique_scope AS (SELECT id, min(root) AS root FROM tree GROUP BY id)
             SELECT scope.id, scope.root, work.session_id, work.state, work.opened_at_ms,
                    work.history_disposition,
                    json_array(
                        work.closed_at_ms, work.close_cause, work.close_intent_json,
                        work.retracted_at_ms, work.baseline_checkpoint_id, work.closing_checkpoint_id,
                        (SELECT json_group_array(json_array(id, state, finished_at_ms, provider_boundary_id,
                                                           interruption_cause, input_tokens, output_tokens)
                                                 ORDER BY id)
                         FROM turn WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, outcome, output_stream_id, output_end_byte,
                                                           output_digest, completion_output_stream_id,
                                                           completion_output_end_byte, file_changes_stream_id)
                                                 ORDER BY id)
                         FROM tool_call WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, kind, stream_id, text_end_byte) ORDER BY id)
                         FROM exchange_text WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, state, result_artifact_id) ORDER BY id)
                         FROM \"check\" WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, state, revision) ORDER BY id)
                         FROM question WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, kind, artifact_id, retired_at_ms) ORDER BY id)
                         FROM notice WHERE exchange_id = work.id)
                    ),
                    EXISTS (SELECT 1 FROM turn
                            WHERE exchange_id = work.id AND finished_at_ms IS NULL)
             FROM unique_scope AS scope LEFT JOIN exchange AS work ON work.id = scope.id
             ORDER BY scope.root, work.opened_at_ms, scope.id",
        )?;
        let root_rows = roots
            .iter()
            .map(|id| row_id(id))
            .collect::<Result<Vec<_>>>()?;
        let mut rows = statement.query([serde_json::to_string(&root_rows)?])?;
        let mut scope = Vec::new();
        while let Some(row) = rows.next()? {
            let id = read_id(row, 0)?;
            let root = usize::try_from(row.get::<_, i64>(1)?)?;
            let owner: Option<String> = row.get(2)?;
            let state = row
                .get::<_, Option<StateCode<ExchangeState>>>(3)?
                .map(|code| code.0);
            let obligation = match (&owner, state, row.get::<_, bool>(7)?) {
                (None, _, _) => Some(DescendantObligation::Missing),
                (Some(owner), _, _) if roots[root] == id && owner != session_id => {
                    Some(DescendantObligation::OwnerMismatch)
                }
                (_, Some(state), _) if ExchangeOutcome::try_from(state).is_err() => {
                    Some(DescendantObligation::Unfinished)
                }
                (_, _, true) => Some(DescendantObligation::RunningTurn),
                _ => None,
            };
            if let Some(obligation) = obligation {
                return Err(DescendantUnsettled {
                    parent_exchange_id: (roots[root] != id).then(|| roots[root].clone()),
                    agent_id: HarnessSession::primary_agent_id(
                        owner.as_deref().unwrap_or(session_id),
                    ),
                    exchange_id: id,
                    state,
                    obligation,
                }
                .into());
            }
            let owner = owner.context("rollback exchange has no owner")?;
            scope.push(RollbackExchange {
                session_id: owner,
                id,
                root,
                created_at_ms: row.get(4)?,
                disposition: row.get::<_, StateCode<HistoryDisposition>>(5)?.0,
                frontier: row.get(6)?,
            });
        }
        for root in roots {
            ensure!(
                scope
                    .iter()
                    .any(|entry| &entry.id == root && entry.session_id == session_id),
                "rollback root belongs to another session"
            );
        }
        Ok(scope)
    }

    /// Capture the exact committed conversation before publishing a rewound provider boundary.
    pub(in crate::storage) fn prepare_indexed_rollback(
        &self,
        session: &HarnessSession,
        roots: &[String],
    ) -> Result<IndexedRollback> {
        self.read_snapshot(|| {
            let scope = Self::indexed_rollback_scope(&self.connection, &session.id, roots)?;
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
    ) -> Result<RollbackPublication> {
        ensure!(
            !connection.is_autocommit(),
            "rollback requires a write transaction"
        );
        let session = &rollback.replacement;
        let scope = Self::indexed_rollback_scope(connection, &session.id, &rollback.roots)?;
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
            owner.record_rollback(connection, disposition)?;
        }
        let mut publication = retire_pending_work(connection, &scope)?;
        if let Some(root) = rollback.roots.first()
            && let Some(first) = scope.iter().find(|entry| entry.id == *root)
        {
            publication.retired_notices =
                notice::retire_standalone_tasks(connection, &session.id, first.created_at_ms, now)?;
        }
        let updated = connection.execute(
            "UPDATE session SET updated_at_ms = max(updated_at_ms,?4)
             WHERE id = ?1 AND deleted = 0 AND provider = ?2 AND provider_thread_id IS ?3",
            params![
                session.id,
                session.provider.as_str(),
                session.provider_session_id,
                now
            ],
        )?;
        ensure!(
            updated == 1,
            "rollback cannot replace the native conversation owner"
        );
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

fn snapshot(
    connection: &Connection,
    session_id: &str,
    scope: &[RollbackExchange],
) -> Result<String> {
    let session: Option<String> = connection.query_row(
        "SELECT json_array(id, workspace_path, name, session_type, provider, provider_thread_id, parent_id,
                (SELECT json_array(state, source_turn_id, provider_session_id, provider_checkpoint_id, error)
                 FROM fork WHERE session_id = ?1),
                task, settings, deleted, created_at_ms, updated_at_ms,
                question_revision, provider_resume_json, auto_compaction_attempt_turn_id,
                (SELECT json_group_array(json_array(id, state, history_disposition, retracted_at_ms,
                                                    baseline_checkpoint_id, closing_checkpoint_id)
                                         ORDER BY id)
                 FROM exchange WHERE session_id = ?1),
                (SELECT json_group_array(json_array(turn.id, turn.state, turn.provider_boundary_id)
                                         ORDER BY turn.id)
                 FROM exchange JOIN turn ON turn.exchange_id = exchange.id
                 WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0),
                (SELECT json_group_array(json_array(id, state, started_at_ms, completed_at_ms)
                                         ORDER BY id)
                 FROM compaction WHERE session_id = ?1))
         FROM session WHERE id = ?1 AND deleted = 0",
        [session_id], |row| row.get(0),
    ).optional()?;
    Ok(crate::codec::to_string(&(
        session.context("rollback session is unavailable")?,
        scope,
    ))?)
}

fn retire_pending_work(
    connection: &Connection,
    scope: &[RollbackExchange],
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
        for pending in pending_messages::load_for_recipient(connection, recipient)? {
            if pending
                .decode()?
                .invalidated_by(connection, recipient, &removed_exchanges)?
            {
                pending_messages::remove(connection, recipient, &pending.id)?;
                removed.push(RemovedRollbackInput {
                    recipient_session_id: pending.recipient_session_id,
                    id: pending.id,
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
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
               VALUES (1, 'session', 3, 1, 3, 0), (2, 'session', 3, 4, 15, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
               VALUES (1, 2, 'codex', 2, 5, 14);
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
                                    outcome, output_stream_id, output_end_byte)
               VALUES ('session', 2, 1, 'tool', 6, 0, 'Command', 0, 'output', 3);",
        )?;
        for (id, owner) in [("kept-report", "1"), ("removed-report", "2")] {
            let input = pending_messages::PendingMessage::prepare_child_report(
                id.to_owned(),
                "session".to_owned(),
                &ProviderInput::from_user_text("Report"),
                owner,
            )?;
            pending_messages::enqueue(&transaction, &input)?;
        }
        transaction.commit()?;
        let roots = ["2".to_owned()];
        replacement.updated_at_ms = 18;
        replacement.provider_checkpoint_id = Some("rewound".into());
        let prepared = store.prepare_rollback(&replacement, &roots)?;
        store.connection.execute(
            "UPDATE tool_call SET output_end_byte = 5 WHERE exchange_id = 2 AND item_id = 'tool'",
            [],
        )?;
        let transaction = store.connection.transaction()?;
        let error = prepared.apply(&transaction).unwrap_err();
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
        assert_eq!(
            pending_messages::load_for_recipient(&store.connection, "session")?.len(),
            2
        );
        store.record_rollback(&replacement, &roots)?;
        assert_eq!(
            owner.disposition(&store.connection)?,
            HistoryDisposition::RolledBack
        );
        let pending = pending_messages::load_for_recipient(&store.connection, "session")?;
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
