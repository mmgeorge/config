//! Reclaim unreachable sessions under an idle state lease.
use super::{
    graph::{RetainedHistory, retained_history},
    prune::prune_reachable,
};
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OpenFlags, TransactionBehavior, params};
use std::{collections::BTreeSet, fs, io::ErrorKind};

/// Validate the existing current schema without initializing or upgrading history.
pub fn open_history(lease: &crate::state::IdleVersion) -> Result<Connection> {
    let path = lease.directory().join(crate::state::HISTORY_DATABASE_NAME);
    ensure!(
        super::objects::plain_database(&path)?,
        "indexed store has no history database"
    );
    let connection = crate::database::connection_open(&path, OpenFlags::SQLITE_OPEN_READ_WRITE)?;
    crate::schema::validate_current(&connection)?;
    Ok(connection)
}

/// Remove a pending marker left by an older host after an explicit prune succeeds.
pub fn remove_old_reclamation_marker(lease: &crate::state::IdleVersion) -> Result<()> {
    let marker = lease.directory().join("object-reclamation.pending");
    match marker.symlink_metadata() {
        Err(error) if error.kind() == ErrorKind::NotFound => return Ok(()),
        Err(error) => return Err(error).context("inspect old reclamation marker"),
        Ok(metadata) => ensure!(
            metadata.is_file() && !crate::layout::is_link(&marker)?,
            "object reclamation marker is not a plain file"
        ),
    }
    fs::remove_file(&marker).context("remove old reclamation marker")
}

/// Keep the deletion marker and references intact if any cleanup fails.
pub fn sweep<Cleanup: FnOnce() -> Result<()>>(
    connection: &mut Connection,
    candidates: impl IntoIterator<Item = (String, Cleanup)>,
    task_checkpoints: fn(&str, &mut BTreeSet<String>) -> Result<()>,
    remove_revision: impl Fn(&str, &str, u32) -> Result<bool>,
) -> Result<()> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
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
    let retained = retained_history(&transaction, &eligible, task_checkpoints)?;
    reclaim_submitted_revisions(&transaction, remove_revision, &eligible, &retained)?;
    for (session_id, cleanup) in callbacks {
        if !retained.sessions.contains(&session_id) {
            cleanup().with_context(|| {
                    format!("clean up deleting Harness session {session_id}; deletion remains pending and can be retried")
                })?;
        }
    }
    // A retained parent shell keeps its identity and cannot accept new work.
    let deleting = serde_json::to_string(&eligible)?;
    for statement in [
        "DELETE FROM pending_messages WHERE recipient_session_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM question_operation WHERE session_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM command_receipt WHERE session_id IN (SELECT value FROM json_each(?1))",
    ] {
        transaction.execute(statement, [&deleting])?;
    }
    prune_reachable(&transaction, &retained)?;
    transaction.commit()?;
    Ok(())
}

fn reclaim_submitted_revisions(
    connection: &Connection,
    remove_revision: impl Fn(&str, &str, u32) -> Result<bool>,
    deleting: &BTreeSet<String>,
    retained: &RetainedHistory,
) -> Result<()> {
    type FrozenRevisionRow = (String, String, u32, Option<u32>, Option<u32>);

    let mut query = connection.prepare(
        "SELECT plan.session_id, plan.id, CAST(frozen.key AS INTEGER),
                plan.submitted_revision, plan.accepted_revision
         FROM plan JOIN json_each(plan.frozen_revisions_json) AS frozen
         WHERE plan.session_id IN (SELECT value FROM json_each(?1))
         ORDER BY plan.session_id, plan.id, CAST(frozen.key AS INTEGER)",
    )?;
    let revisions: Vec<FrozenRevisionRow> = query
        .query_map([serde_json::to_string(deleting)?], |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
            ))
        })?
        .collect::<rusqlite::Result<_>>()?;
    for (session, plan, revision, submitted, accepted) in revisions {
        if !retained.sessions.contains(&session)
            || (retained.plans.contains(&plan) && [submitted, accepted].contains(&Some(revision)))
            || retained.plan_revisions.contains(&(plan.clone(), revision))
            || !remove_revision(&session, &plan, revision)?
        {
            continue;
        }
        connection.execute(
            "UPDATE plan SET frozen_revisions_json = json_remove(frozen_revisions_json, ?3)
             WHERE id = ?1 AND session_id = ?2",
            params![plan, session, crate::plan::revision_key(revision)],
        )?;
    }
    Ok(())
}
