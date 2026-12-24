//! Store plan metadata and read its review state in the same snapshot.

use std::collections::HashMap;

use crate::{Context, Result, ensure};
use forge_protocol::codec;
use rusqlite::{Connection, Row, params};
use serde::de::DeserializeOwned;

use super::{PlanRow, PlanState};
use crate::state_code::StateCode;

/// Get indexed metadata without loading review data or opening files.
pub fn metadata(connection: &Connection, id: &str) -> Result<Option<PlanRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, session_id, title, state, draft_revision, submitted_revision, accepted_revision
         FROM plan WHERE id = ?1",
    )?;
    let mut rows = statement.query([id])?;
    rows.next()?.map(decode).transpose()
}

/// A plan's indexed fields, review state and frozen version from one database row.
#[derive(Debug)]
pub struct SavedPlan<Runtime> {
    pub metadata: PlanRow,
    pub runtime: Runtime,
    pub submitted_version: Option<u64>,
}

const SAVED_PLAN: &str = r#"SELECT id, session_id, title, state, draft_revision,
    submitted_revision, accepted_revision, runtime_json,
    CASE WHEN submitted_revision IS NOT NULL THEN
        json_extract(frozen_revisions_json, '$."' || submitted_revision || '"')
    END
    FROM plan"#;

impl<Runtime: DeserializeOwned> SavedPlan<Runtime> {
    /// Load one plan without opening its working or submitted files.
    pub fn load(connection: &Connection, id: &str) -> Result<Option<Self>> {
        let mut statement = connection.prepare_cached(&format!("{SAVED_PLAN} WHERE id = ?1"))?;
        let mut rows = statement.query([id])?;
        rows.next()?.map(Self::decode).transpose()
    }

    /// List a session's plans in stable ID order with one query.
    pub fn list(connection: &Connection, session_id: &str) -> Result<Vec<Self>> {
        let sql = format!("{SAVED_PLAN} WHERE session_id = ?1 ORDER BY id");
        let mut statement = connection.prepare_cached(&sql)?;
        let mut rows = statement.query([session_id])?;
        let mut plans = Vec::new();
        while let Some(row) = rows.next()? {
            plans.push(Self::decode(row)?);
        }
        Ok(plans)
    }

    fn decode(row: &Row<'_>) -> Result<Self> {
        let metadata = decode(row)?;
        let runtime = codec::from_str(&row.get::<_, String>(7)?)
            .context("decode committed plan review state")?;
        let submitted_version = row.get::<_, Option<u64>>(8)?;
        ensure!(
            metadata.submitted_revision.is_none() || submitted_version.is_some(),
            "submitted plan has no frozen revision"
        );
        Ok(Self {
            metadata,
            runtime,
            submitted_version,
        })
    }
}

/// Commit validated lifecycle metadata with the associated workflow mutation.
pub fn save(connection: &Connection, row: &PlanRow, expected: Option<&PlanRow>) -> Result<()> {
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
pub fn counts(connection: &Connection) -> Result<HashMap<String, i64>> {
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
    use crate::state_code::UnknownStateCodeError;

    #[test]
    fn plan_metadata_round_trips_review_state_and_revisions() -> Result<()> {
        let mut connection = crate::tests::history_database()?;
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
        let saved = metadata(&transaction, &plan.id)?.context("missing saved plan")?;
        assert_eq!(saved, plan);
        type Plan = SavedPlan<HashMap<String, String>>;
        let missing = Plan::list(&transaction, "owner").unwrap_err();
        assert!(missing.to_string().contains("submitted plan has no frozen revision"));
        crate::plan::freeze_version(&transaction, &plan, 4, 8)?;
        let listed = Plan::list(&transaction, "owner")?;
        assert_eq!(listed.len(), 1);
        assert_eq!(listed[0].metadata, saved);
        assert_eq!(listed[0].submitted_version, Some(8));
        assert_eq!(counts(&transaction)?.get("owner"), Some(&1));
        plan.session_id = "foreign".into();
        assert!(save(&transaction, &plan, None).is_err());

        transaction.execute("UPDATE plan SET state = 256", [])?;
        assert!(counts(&transaction)?.is_empty());
        let error = metadata(&transaction, &plan.id).unwrap_err();
        let crate::StorageError::Context { message, source } = error else {
            crate::bail!("missing plan state context");
        };
        assert_eq!(message, "decode plan lifecycle state");
        let crate::StorageError::Sqlite(rusqlite::Error::FromSqlConversionFailure(_, _, source)) =
            *source
        else {
            crate::bail!("expected SQLite conversion failure");
        };
        assert_eq!(
            source.downcast_ref::<UnknownStateCodeError>(),
            Some(&UnknownStateCodeError::new("PlanState", 256)),
        );
        Ok(())
    }
}
