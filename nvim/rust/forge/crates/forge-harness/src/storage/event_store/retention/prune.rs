use std::{collections::BTreeSet, fs::OpenOptions, io::ErrorKind};

use anyhow::{Context, Result, ensure};
use rusqlite::{
    Connection, TransactionBehavior, params,
    types::{FromSql, ToSql},
};

#[cfg(test)]
use super::reachable;
use super::{Retained, reachable_with_pending_deletions};
use crate::{plan::PlanFileStore, storage::SqliteStore};

impl SqliteStore {
    /// Commit the deletion marker before any dependent work can be reclaimed.
    pub(in crate::storage) fn mark_event_session_deleted(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        super::super::session::mark_deleted(&self.connection, session_id, now_ms)?;
        Ok(())
    }

    /// Reclaim unreachable facts while the caller holds each candidate's runtime lock.
    ///
    /// The cleanup callback removes only the unreachable session's files. If it fails, retain
    /// the marker and database references so the same cleanup can restart.
    pub(in crate::storage) fn sweep_event_session_deletions<Cleanup: FnOnce() -> Result<()>>(
        &mut self,
        candidates: impl IntoIterator<Item = (String, Cleanup)>,
    ) -> Result<()> {
        let version_root = crate::storage::state::version_directory(
            &self.data_root,
            crate::storage::state::VERSION,
        );
        let state_root = version_root
            .parent()
            .context("history version has no state directory")?;
        ensure!(
            !crate::storage::layout::is_link(state_root)?
                && !crate::storage::layout::is_link(&version_root)?,
            "session deletion requires a plain state version directory"
        );
        let plan_files = self.event_plan_files()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut eligible = BTreeSet::new();
        let mut callbacks = Vec::new();
        {
            let mut query = transaction
                .prepare("SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 1)")?;
            for (session_id, cleanup) in candidates {
                let deleted: bool = query.query_row([&session_id], |row| row.get(0))?;
                if deleted && eligible.insert(session_id.clone()) {
                    callbacks.push((session_id, cleanup));
                }
            }
        }
        if eligible.is_empty() {
            return Ok(());
        }
        let mut retained = reachable_with_pending_deletions(&transaction, Some(&eligible))?;
        reclaim_submitted_revisions(&transaction, &plan_files, &eligible, &mut retained)?;
        for (session_id, cleanup) in callbacks {
            if !retained.sessions.contains(&session_id) {
                cleanup().with_context(|| {
                    format!("clean up deleting Harness session {session_id}; deletion remains pending and can be retried")
                })?;
            }
        }
        prune(&transaction, &retained)?;
        let pending = version_root.join(crate::storage::OBJECT_RECLAMATION_PENDING);
        match OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&pending)
        {
            Ok(marker) => marker
                .sync_all()
                .context("persist pending object reclamation")?,
            Err(error) if error.kind() == ErrorKind::AlreadyExists => {
                ensure!(
                    pending.symlink_metadata()?.is_file()
                        && !crate::storage::layout::is_link(&pending)?,
                    "object reclamation marker is not a plain file"
                );
            }
            Err(error) => return Err(error).context("record pending object reclamation"),
        }
        transaction.commit()?;
        Ok(())
    }
}

fn reclaim_submitted_revisions(
    connection: &Connection,
    files: &PlanFileStore,
    deleting: &BTreeSet<String>,
    retained: &mut Retained,
) -> Result<()> {
    let mut query = connection.prepare(
        "SELECT frozen.event_id, frozen.session_id, frozen.item_id,
                json_extract(frozen.details, '$.revision'), plan.submitted_revision, plan.accepted_revision
         FROM session_event AS frozen
         LEFT JOIN plan ON plan.id = frozen.item_id AND plan.session_id = frozen.session_id
         WHERE frozen.kind = 'plan_revision_frozen'
           AND frozen.session_id IN (SELECT value FROM json_each(?1))
         ORDER BY frozen.event_id",
    )?;
    let mut rows = query.query([serde_json::to_string(deleting)?])?;
    while let Some(row) = rows.next()? {
        let event_id: i64 = row.get(0)?;
        let session_id: String = row.get(1)?;
        if retained.events.contains(&event_id) || !retained.sessions.contains(&session_id) {
            continue;
        }
        let plan_id: String = row.get(2)?;
        let revision: u32 = row.get(3)?;
        let submitted: Option<u32> = row.get(4)?;
        let accepted: Option<u32> = row.get(5)?;
        let current_revision =
            retained.plans.contains(&plan_id) && [submitted, accepted].contains(&Some(revision));
        if current_revision
            || !files.remove_unreachable_submitted_revision(&session_id, &plan_id, revision)?
        {
            // These files still have an owner. Keep the event so later cleanup can recheck it.
            retained.events.insert(event_id);
        }
    }
    Ok(())
}

/// Reclaim unreachable database history from committed deletion flags.
///
/// The caller takes the maintenance write lease, then starts an immediate transaction
/// before calling this operation. Surviving forks retain their source rows and shared
/// streams. The caller can commit this cleanup before reconciling physical file roots.
#[cfg(test)]
pub(in crate::storage::event_store) fn prune_deleted_history(
    transaction: &Connection,
) -> Result<()> {
    let retained = reachable(transaction)?;
    prune(transaction, &retained)
}

fn prune(transaction: &Connection, retained: &Retained) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "history pruning requires a write transaction"
    );
    let dead_sessions = candidates::<String>(
        transaction,
        "SELECT id FROM session WHERE deleted = 1",
        &retained.sessions,
    )?;
    let events = candidates::<i64>(transaction,
        "SELECT event.event_id FROM session_event AS event JOIN session ON session.id = event.session_id
         WHERE session.deleted = 1", &retained.events)?;
    let prompts = candidates::<String>(
        transaction,
        "SELECT prompt.id FROM prompt JOIN session ON session.id = prompt.session_id WHERE session.deleted = 1",
        &retained.prompts,
    )?;
    let plans = candidates::<String>(
        transaction,
        "SELECT plan.id FROM plan JOIN session ON session.id = plan.session_id WHERE session.deleted = 1",
        &retained.plans,
    )?;
    let checks = candidates::<String>(
        transaction,
        "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         JOIN session ON session.id = exchange.session_id WHERE session.deleted = 1",
        &retained.checks,
    )?;
    let delegations = candidates::<String>(
        transaction,
        "SELECT assignment.child_exchange_id FROM delegation AS assignment
         JOIN exchange AS parent ON parent.id = assignment.parent_exchange_id
         JOIN exchange AS child ON child.id = assignment.child_exchange_id
         JOIN session AS parent_session ON parent_session.id = parent.session_id
         JOIN session AS child_session ON child_session.id = child.session_id
         WHERE parent_session.deleted = 1 OR child_session.deleted = 1",
        &retained.delegations,
    )?;
    let exchanges = candidates::<String>(
        transaction,
        "SELECT exchange.id FROM exchange JOIN session ON session.id = exchange.session_id WHERE session.deleted = 1",
        &retained.exchanges,
    )?;
    let streams = candidates::<String>(transaction,
        "SELECT event.stream_id FROM session_event AS event JOIN session ON session.id = event.session_id
         WHERE session.deleted = 1 AND event.stream_id IS NOT NULL
         UNION
         SELECT prompt.body_stream_id FROM prompt JOIN session ON session.id = prompt.session_id
         WHERE session.deleted = 1", &retained.streams)?;
    let checkpoints = candidates::<String>(
        transaction,
        "SELECT id FROM checkpoint",
        &retained.checkpoints,
    )?;
    let artifacts =
        candidates::<String>(transaction, "SELECT id FROM artifact", &retained.artifacts)?;

    // Release unreachable child pointers before removing their referenced events.
    for session in &dead_sessions {
        transaction.execute(
            "UPDATE session SET parent_id = NULL, fork_event_id = NULL, fork_state = NULL WHERE id = ?1",
            [session],
        )?;
    }
    prune_artifact_references(transaction, &retained.artifact_owners)?;
    remove(
        transaction,
        "DELETE FROM checkpoint WHERE id = ?1",
        &checkpoints,
    )?;
    remove(
        transaction,
        "DELETE FROM artifact WHERE id = ?1",
        &artifacts,
    )?;

    // Remove referencing rows before their owned exchange and session records.
    remove(
        transaction,
        "DELETE FROM session_event WHERE event_id = ?1",
        &events,
    )?;
    remove(transaction, "DELETE FROM prompt WHERE id = ?1", &prompts)?;
    remove(transaction, "DELETE FROM plan WHERE id = ?1", &plans)?;
    remove(transaction, "DELETE FROM \"check\" WHERE id = ?1", &checks)?;
    remove(
        transaction,
        "DELETE FROM delegation WHERE child_exchange_id = ?1",
        &delegations,
    )?;
    remove(
        transaction,
        "DELETE FROM exchange WHERE id = ?1",
        &exchanges,
    )?;
    remove(
        transaction,
        "DELETE FROM session WHERE id = ?1",
        &dead_sessions,
    )?;
    remove(
        transaction,
        "DELETE FROM content_chunk WHERE stream_id = ?1",
        &streams,
    )?;
    Ok(())
}

fn prune_artifact_references(
    transaction: &Connection,
    retained: &BTreeSet<(String, String)>,
) -> Result<()> {
    let mut statement =
        transaction.prepare("SELECT DISTINCT owner_kind, owner_id FROM artifact_reference")?;
    let owners = statement
        .query_map([], |row| Ok((row.get(0)?, row.get(1)?)))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let mut remove = transaction
        .prepare("DELETE FROM artifact_reference WHERE owner_kind = ?1 AND owner_id = ?2")?;
    for owner in owners {
        if !retained.contains(&owner) {
            remove.execute(params![owner.0, owner.1])?;
        }
    }
    Ok(())
}

fn candidates<Key: FromSql + Ord>(
    transaction: &Connection,
    sql: &str,
    retained: &BTreeSet<Key>,
) -> Result<Vec<Key>> {
    let mut statement = transaction.prepare(sql)?;
    let mut candidates = Vec::new();
    for key in statement.query_map([], |row| row.get(0))? {
        let key = key?;
        if !retained.contains(&key) {
            candidates.push(key);
        }
    }
    Ok(candidates)
}

fn remove<Key: ToSql>(transaction: &Connection, sql: &str, keys: &[Key]) -> Result<()> {
    let mut statement = transaction.prepare(sql)?;
    for key in keys {
        statement.execute([key])?;
    }
    Ok(())
}
