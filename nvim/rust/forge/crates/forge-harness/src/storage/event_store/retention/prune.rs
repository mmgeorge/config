use std::{collections::BTreeSet, fs::OpenOptions, io::ErrorKind};

use anyhow::{Context, Result, ensure};
use rusqlite::{
    Connection, TransactionBehavior, params,
    types::{FromSql, ToSql},
};

use super::graph::{RetainedHistory, retained_history};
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
        let retained = retained_history(&transaction, &eligible)?;
        reclaim_submitted_revisions(&transaction, &plan_files, &eligible, &retained)?;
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
            || !files.remove_unreachable_submitted_revision(&session, &plan, revision)?
        {
            continue;
        }
        connection.execute(
            "UPDATE plan SET frozen_revisions_json = json_remove(frozen_revisions_json, ?3)
             WHERE id = ?1 AND session_id = ?2",
            params![plan, session, super::super::plan::revision_key(revision)],
        )?;
    }
    Ok(())
}

/// Delete rows excluded by the retention graph before releasing their artifacts.
pub(super) fn prune_reachable(connection: &Connection, retained: &RetainedHistory) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "history pruning requires a write transaction"
    );
    let dead_sessions = candidates::<String>(
        connection,
        "SELECT id FROM session WHERE deleted = 1",
        &retained.sessions,
    )?;
    let dead_exchanges =
        candidates::<i64>(connection, "SELECT id FROM exchange", &retained.exchanges)?;
    let dead_turns = candidates::<i64>(connection, "SELECT id FROM turn", &retained.turns)?;
    let dead_prompts = candidates::<i64>(connection, "SELECT id FROM prompt", &retained.prompts)?;
    let dead_plans = candidates::<String>(connection, "SELECT id FROM plan", &retained.plans)?;
    let dead_checks =
        candidates::<String>(connection, "SELECT id FROM \"check\"", &retained.checks)?;
    let dead_notices = candidates::<i64>(connection, "SELECT id FROM notice", &retained.notices)?;
    let dead_compactions = candidates::<i64>(
        connection,
        "SELECT id FROM compaction",
        &retained.compactions,
    )?;
    let dead_checkpoints = candidates::<String>(
        connection,
        "SELECT id FROM checkpoint",
        &retained.checkpoints,
    )?;
    let dead_streams = candidates::<String>(
        connection,
        "SELECT DISTINCT stream_id FROM content_chunk",
        &retained.streams,
    )?;
    let exchanges = serde_json::to_string(&dead_exchanges)?;
    let sessions = serde_json::to_string(&dead_sessions)?;

    // Release dependent displays and structural links before removing their owners.
    remove(
        connection,
        "DELETE FROM notice WHERE id = ?1",
        &dead_notices,
    )?;
    remove(
        connection,
        "DELETE FROM compaction WHERE id = ?1",
        &dead_compactions,
    )?;
    connection.execute(
        "DELETE FROM fork WHERE session_id IN (SELECT value FROM json_each(?1))",
        [&sessions],
    )?;
    connection.execute(
        "DELETE FROM subagent WHERE session_id IN (SELECT value FROM json_each(?1))",
        [&sessions],
    )?;
    for statement in [
        "DELETE FROM exchange_summary WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM checklist_item WHERE checklist_id IN (
             SELECT id FROM checklist WHERE exchange_id IN (SELECT value FROM json_each(?1))
         )",
        "DELETE FROM checklist WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM question_message WHERE question_id IN (
             SELECT id FROM question WHERE exchange_id IN (SELECT value FROM json_each(?1))
         )",
        "DELETE FROM question_option WHERE question_id IN (
             SELECT id FROM question WHERE exchange_id IN (SELECT value FROM json_each(?1))
         )",
        "DELETE FROM question WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM skill_read WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM instruction_read WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM exchange_text WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM steer WHERE exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM tool_call WHERE exchange_id IN (SELECT value FROM json_each(?1))",
    ] {
        connection.execute(statement, [&exchanges])?;
    }
    remove(
        connection,
        "DELETE FROM \"check\" WHERE id = ?1",
        &dead_checks,
    )?;
    remove(connection, "DELETE FROM turn WHERE id = ?1", &dead_turns)?;
    remove(
        connection,
        "DELETE FROM exchange WHERE id = ?1",
        &dead_exchanges,
    )?;
    remove(
        connection,
        "DELETE FROM prompt WHERE id = ?1",
        &dead_prompts,
    )?;
    remove(connection, "DELETE FROM plan WHERE id = ?1", &dead_plans)?;
    connection.execute(
        "DELETE FROM session WHERE id IN (SELECT value FROM json_each(?1))",
        [&sessions],
    )?;

    // All still-owned references are present. Mark rows by identity and bytes by object key.
    prune_unowned_references(connection, retained)?;
    remove(
        connection,
        "DELETE FROM checkpoint WHERE id = ?1",
        &dead_checkpoints,
    )?;
    let unused_artifacts = candidates::<super::super::artifact::record::ArtifactId>(
        connection,
        "SELECT id FROM artifact AS candidate WHERE NOT EXISTS (
             SELECT 1 FROM artifact_reference WHERE artifact_id = candidate.id
         )",
        &retained.artifacts,
    )?;
    remove(
        connection,
        "DELETE FROM artifact WHERE id = ?1",
        &unused_artifacts,
    )?;
    remove(
        connection,
        "DELETE FROM content_chunk WHERE stream_id = ?1",
        &dead_streams,
    )?;
    Ok(())
}

fn prune_unowned_references(connection: &Connection, retained: &RetainedHistory) -> Result<()> {
    let mut statement =
        connection.prepare("SELECT DISTINCT owner_kind, owner_id FROM artifact_reference")?;
    let owners = statement
        .query_map([], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let mut delete = connection
        .prepare("DELETE FROM artifact_reference WHERE owner_kind = ?1 AND owner_id = ?2")?;
    for (kind, id) in owners {
        let survives = match kind.as_str() {
            "exchange" => retained.exchanges.contains(&id.parse()?),
            "turn" => retained.turns.contains(&id.parse()?),
            "notice" => retained.notices.contains(&id.parse()?),
            "session" => retained.sessions.contains(&id),
            "check" => retained.checks.contains(&id),
            "plan" => retained.plans.contains(&id),
            "checkpoint" => retained.checkpoints.contains(&id),
            _ => anyhow::bail!("unknown history artifact owner kind {kind}"),
        };
        if !survives {
            delete.execute(params![kind, id])?;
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
