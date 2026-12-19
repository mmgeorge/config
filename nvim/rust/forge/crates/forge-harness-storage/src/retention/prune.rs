//! Delete unreachable history in the same transaction as tombstone cleanup.
use super::graph::RetainedHistory;
use crate::Result;
use crate::ensure;
use rusqlite::{
    Connection, params,
    types::{FromSql, ToSql},
};
use std::collections::BTreeSet;

/// Delete rows excluded by the retention graph before releasing their artifacts.
pub fn prune_reachable(connection: &Connection, retained: &RetainedHistory) -> Result<()> {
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
        "UPDATE session SET source_turn_id = NULL WHERE id IN (SELECT value FROM json_each(?1))",
        [&sessions],
    )?;
    for statement in [
        "DELETE FROM exchange_summary WHERE exchange_id IN (SELECT value FROM json_each(?1))",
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
        "DELETE FROM turn WHERE agent_id IS NOT NULL AND exchange_id IN (SELECT value FROM json_each(?1))",
        "DELETE FROM agent WHERE exchange_id IN (SELECT value FROM json_each(?1))",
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
            _ => crate::bail!("unknown history artifact owner kind {kind}"),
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
