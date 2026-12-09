//! Scalar plan metadata and its typed v108 lifecycle.

use std::collections::HashMap;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, Row, params};

use super::{PlanRow, PlanState};
use crate::storage::event_store::state_code::StateCode;

/// Get plan metadata by ID without opening its files.
pub(in crate::storage::event_store) fn get(
    connection: &Connection,
    id: &str,
) -> Result<Option<PlanRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, session_id, title, state, draft_revision, submitted_revision, accepted_revision
         FROM plan WHERE id = ?1",
    )?;
    let mut rows = statement.query([id])?;
    rows.next()?.map(decode).transpose()
}

/// List the saved plans of one session in stable ID order.
pub(in crate::storage::event_store) fn list(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<PlanRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, session_id, title, state, draft_revision, submitted_revision, accepted_revision
         FROM plan WHERE session_id = ?1 ORDER BY id",
    )?;
    let mut rows = statement.query([session_id])?;
    let mut plans = Vec::new();
    while let Some(row) = rows.next()? {
        plans.push(decode(row)?);
    }
    Ok(plans)
}

/// Commit validated lifecycle metadata with the associated workflow mutation.
pub(in crate::storage::event_store) fn save(
    connection: &Connection,
    row: &PlanRow,
    expected: Option<&PlanRow>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "plan metadata requires a transaction"
    );
    let state = StateCode(row.state);
    let draft = i64::try_from(row.draft_revision)?;
    let updated = if let Some(expected) = expected {
        ensure!(
            expected.id == row.id && expected.session_id == row.session_id,
            "plan ownership changed"
        );
        connection.execute(
            "UPDATE plan SET title = ?3, state = ?4, draft_revision = ?5,
                 submitted_revision = ?6, accepted_revision = ?7
             WHERE id = ?1 AND session_id = ?2 AND title = ?8 AND state = ?9
               AND draft_revision = ?10 AND submitted_revision IS ?11 AND accepted_revision IS ?12",
            params![
                row.id,
                row.session_id,
                row.title,
                state,
                draft,
                row.submitted_revision,
                row.accepted_revision,
                expected.title,
                StateCode(expected.state),
                i64::try_from(expected.draft_revision)?,
                expected.submitted_revision,
                expected.accepted_revision,
            ],
        )?
    } else {
        connection.execute(
            "INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision, accepted_revision)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) ON CONFLICT(id) DO NOTHING",
            params![
                row.id, row.session_id, row.title, state, draft,
                row.submitted_revision, row.accepted_revision,
            ],
        )?
    };
    ensure!(updated == 1, "plan {} changed before its update", row.id);
    Ok(())
}

/// Count plans with a known visible lifecycle for the session picker.
pub(in crate::storage::event_store) fn counts(
    connection: &Connection,
) -> Result<HashMap<String, i64>> {
    let mut statement = connection.prepare_cached(
        "SELECT session_id, count(*) FROM plan
         WHERE state IN (?1, ?2, ?3, ?4, ?5, ?6, ?7) GROUP BY session_id",
    )?;
    Ok(statement
        .query_map(
            params![
                StateCode(PlanState::ConfiguringChecks),
                StateCode(PlanState::Generating),
                StateCode(PlanState::AwaitingInput),
                StateCode(PlanState::AwaitingReview),
                StateCode(PlanState::Revising),
                StateCode(PlanState::Accepted),
                StateCode(PlanState::Failed),
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

fn decode(row: &Row<'_>) -> Result<PlanRow> {
    let StateCode(state) = row.get(3).context("decode plan lifecycle state")?;
    Ok(PlanRow {
        id: row.get(0)?,
        session_id: row.get(1)?,
        title: row.get(2)?,
        state,
        draft_revision: u64::try_from(row.get::<_, i64>(4)?)
            .context("plan draft revision cannot be negative")?,
        submitted_revision: row.get(5)?,
        accepted_revision: row.get(6)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::storage::event_store::state_code::UnknownStateCode;

    #[test]
    fn plan_metadata_round_trips_review_state_and_revisions() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("../schema_v110.sql"))?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (
                id, workspace_path, name, session_type, provider, settings, deleted,
                created_at_ms, updated_at_ms
             ) VALUES ('owner', '.', 'owner', 0, 'mock', '{}', 0, 0, 0),
                 ('foreign', '.', 'foreign', 0, 'mock', '{}', 0, 0, 0);",
        )?;
        let mut plan = PlanRow {
            id: "plan".into(),
            session_id: "owner".into(),
            title: "Repair the parser".into(),
            state: PlanState::AwaitingReview,
            draft_revision: 9,
            submitted_revision: Some(4),
            accepted_revision: Some(2),
        };
        save(&transaction, &plan, None)?;
        let saved = get(&transaction, &plan.id)?.context("missing saved plan")?;
        assert_eq!(saved, plan);
        assert_eq!(list(&transaction, "owner")?, [saved]);
        assert_eq!(counts(&transaction)?.get("owner"), Some(&1));
        plan.session_id = "foreign".into();
        assert!(save(&transaction, &plan, None).is_err());

        transaction.execute("UPDATE plan SET state = 256", [])?;
        assert!(counts(&transaction)?.is_empty());
        let error = get(&transaction, &plan.id).unwrap_err();
        let rusqlite::Error::FromSqlConversionFailure(_, _, source) = error.downcast()? else {
            anyhow::bail!("expected SQLite conversion failure");
        };
        assert_eq!(
            source.downcast_ref::<UnknownStateCode>(),
            Some(&UnknownStateCode::new("PlanState", 256)),
        );
        Ok(())
    }
}
