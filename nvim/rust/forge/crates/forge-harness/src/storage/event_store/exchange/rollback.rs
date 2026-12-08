use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

use crate::{
    exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition},
    session::HarnessSession,
    storage::{
        SqliteStore,
        ownership::{DescendantObligation, DescendantUnsettled, IndexedRollback},
    },
};

use super::super::{
    admission::{read_id, row_id},
    delivery, notice, question,
    session::observation,
    state_code::StateCode,
};
use super::ExchangeOwner;

/// Freeze the owning exchange and its last event so a late result invalidates the prepared rollback.
#[derive(Debug, Serialize)]
pub(in crate::storage) struct RollbackExchange {
    session_id: String,
    id: String,
    root: usize,
    created_at_ms: i64,
    frontier: i64,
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
             SELECT scope.id, scope.root, work.session_id, work.state,
                    opened.occurred_at_ms,
                    (SELECT max(event_id) FROM session_event WHERE exchange_id = work.id),
                    EXISTS (
                        SELECT 1 FROM session_event AS requested
                        WHERE requested.exchange_id = work.id AND requested.kind = 'turn_requested'
                          AND NOT EXISTS (SELECT 1 FROM session_event AS finished
                             WHERE finished.session_id = requested.session_id
                               AND finished.exchange_id = requested.exchange_id
                               AND finished.turn_id = requested.turn_id AND finished.kind = 'turn_finished')
                    )
             FROM unique_scope AS scope LEFT JOIN exchange AS work ON work.id = scope.id
             LEFT JOIN session_event AS opened ON opened.exchange_id = work.id
                  AND opened.session_id = work.session_id AND opened.kind = 'exchange_opened'
             ORDER BY scope.root, opened.event_id, scope.id",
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
            let obligation = match (&owner, state, row.get::<_, bool>(6)?) {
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
                frontier: row.get(5)?,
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
                let owner = ExchangeOwner {
                    session_id: &session.id,
                    exchange_id: root,
                };
                ensure!(
                    owner.disposition(&self.connection, i64::MAX)? == HistoryDisposition::Current,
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
    ) -> Result<()> {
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
            if owner.disposition(connection, i64::MAX)? != HistoryDisposition::Current {
                continue;
            }
            let disposition = if entry.root == 0 {
                HistoryDisposition::RolledBack
            } else {
                HistoryDisposition::Superseded
            };
            owner.record_rollback(connection, now, disposition)?;
        }
        retire_pending_work(connection, &scope, now)?;
        if let Some(root) = rollback.roots.first()
            && let Some(first) = scope.iter().find(|entry| entry.id == *root)
        {
            let opening: i64 = connection.query_row(
                "SELECT opening_source_event_id FROM exchange WHERE id = ?1",
                [row_id(&first.id)?],
                |row| row.get(0),
            )?;
            notice::retire_standalone_tasks(connection, &session.id, opening, now)?;
            // The task timeline keeps the source event identity, including through historical cutoffs.
            connection.execute(
                "INSERT INTO session_event (session_id,exchange_id,item_id,kind,occurred_at_ms,details)
                 SELECT session_id,?2,item_id,'task_timeline_retired',?3,json_object('source_event_id',event_id)
                 FROM session_event WHERE session_id = ?1 AND kind = 'task_timeline'
                   AND exchange_id IS NULL AND occurred_at_ms >= ?4
                   AND NOT EXISTS (SELECT 1 FROM session_event AS retired
                     WHERE retired.session_id = ?1 AND retired.item_id = session_event.item_id
                       AND retired.kind = 'task_timeline_retired')",
                params![session.id, first.id, now, first.created_at_ms],
            )?;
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
        observation::retain(connection, session)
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
                (SELECT max(event_id) FROM session_event WHERE session_id = ?1))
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
    now: i64,
) -> Result<()> {
    let mut sessions = std::collections::BTreeSet::new();
    for entry in scope {
        if !sessions.insert(&entry.session_id) {
            continue;
        }
        let close = super::latest_local_close(connection, &entry.session_id)?;
        for pending in question::recover(connection, &entry.session_id, close.as_ref())? {
            if scope.iter().any(|entry| entry.id == pending.exchange_id) {
                question::withdraw(
                    connection,
                    &entry.session_id,
                    &pending.id,
                    pending.content.revision,
                    crate::question::QuestionResolution::Retired {
                        reason: "The owning exchange was rolled back".into(),
                    },
                    now,
                )?;
            }
        }
        let boundary = close.as_ref().map(|close| delivery::RecoveryBoundary {
            event_id: close.event_id,
            pending: &close.details.pending_deliveries,
        });
        for pending in delivery::recover(connection, &entry.session_id, boundary)? {
            let original = pending.original_exchange_id.as_deref();
            let attached = match &pending.route {
                delivery::Route::Inbox => None,
                delivery::Route::Attached(exchange) => Some(exchange.as_str()),
            };
            if scope.iter().any(|entry| {
                original == Some(entry.id.as_str()) || attached == Some(entry.id.as_str())
            }) {
                let key = delivery::RecipientDelivery {
                    session_id: &entry.session_id,
                    delivery_id: &pending.identity.delivery_id,
                };
                key.transition(
                    connection,
                    now,
                    pending.latest_event_id,
                    delivery::Transition::Retire,
                )?;
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use crate::storage::test::{running_exchange, session};

    #[test]
    fn rollback_requires_the_prepared_frontier_and_commits_the_rewind_with_history() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut replacement = store.acquire_session_lease("session", "test-owner")?;
        let mut exchange = running_exchange("work");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        exchange.finish(ExchangeOutcome::Complete, 15)?;
        store.save_event_exchange_close(&exchange)?;
        let roots = [exchange.id.clone()];
        replacement.updated_at_ms = 18;
        replacement.provider_checkpoint_id = Some("rewound".into());
        let prepared = store.prepare_rollback(&replacement, &roots)?;
        store.connection.execute(
            "INSERT INTO session_event (session_id, kind, occurred_at_ms)
             VALUES ('session', 'intervening_observation', 17)",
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
        assert_eq!(
            store
                .load_event_exchange(&exchange.id)?
                .unwrap()
                .disposition(),
            HistoryDisposition::Current
        );
        store.record_rollback(&replacement, &roots)?;
        assert_eq!(
            store
                .load_event_exchange(&exchange.id)?
                .unwrap()
                .disposition(),
            HistoryDisposition::RolledBack
        );
        let loaded = store.acquire_session_lease("session", "test-owner")?;
        assert_eq!(loaded.provider_checkpoint_id.as_deref(), Some("rewound"));
        Ok(())
    }
}
