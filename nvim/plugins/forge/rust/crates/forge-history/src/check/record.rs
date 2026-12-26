//! Check rows used for lifecycle validation and saved timeline expansion.

use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};

use super::{CheckKey, CheckState, ExchangeKey, INVOCATION};
use crate::{
    artifact::{
        ReferenceScope,
        record::{ArtifactId, artifact_get, reference_list},
    },
    objects::ObjectStore,
    state_code::StateCode,
};
use forge_exchange::checks::CheckRun;
/// Locate the check's display result after its terminal commit.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct FinishedCheck {
    /// Recorded terminal timestamp.
    pub(crate) finished_at_ms: i64,
    /// Result object owned by this check.
    pub(crate) artifact_id: ArtifactId,
}

/// Current lifecycle and display data for one admitted check.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SavedCheck {
    /// Identity from the check supervisor.
    pub(crate) id: String,
    /// Definition name saved at admission.
    pub(crate) name: String,
    /// Current command state.
    pub(crate) state: CheckState,
    /// Admission timestamp used for display ordering.
    pub(crate) admitted_at_ms: i64,
    /// First recorded process start.
    pub(crate) started_at_ms: Option<i64>,
    /// Exit code observed for a single command.
    pub(crate) exit_code: Option<i32>,
    /// Result reference for a finished run.
    pub(crate) result: Option<FinishedCheck>,
}

impl SavedCheck {
    /// Load the display result directly from its owned artifact.
    pub(crate) fn load_result(
        &self,
        connection: &Connection,
        objects: &ObjectStore,
        key: ExchangeKey<'_>,
    ) -> Result<Option<CheckRun>> {
        let Some(result) = &self.result else {
            return Ok(None);
        };
        let artifact = artifact_get(connection, result.artifact_id)?.with_context(|| {
            format!(
                "check {} has no result artifact {}",
                self.id, result.artifact_id
            )
        })?;
        let run: CheckRun = forge_protocol::codec::from_slice(&artifact.read(objects, None)?)?;
        ensure!(
            run.id == self.id
                && run.placement.session_id() == key.session_id
                && run.placement.exchange_id() == Some(key.exchange_id)
                && self.state == run.state
                && run.completed_at_ms == Some(result.finished_at_ms),
            "check result does not match its saved execution"
        );
        Ok(Some(run))
    }
}

/// Admit a pending row in the same transaction as its operational evidence.
pub fn admit(
    connection: &Connection,
    key: CheckKey<'_>,
    admitted_at_ms: i64,
    name: &str,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "check admission requires a transaction"
    );
    let inserted = connection.execute(
        "INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
         SELECT ?1, id, ?2, ?3, ?4 FROM exchange WHERE id = ?5 AND session_id = ?6",
        params![
            key.check_id,
            name,
            StateCode(CheckState::Pending),
            admitted_at_ms,
            key.exchange.exchange_id,
            key.exchange.session_id,
        ],
    )?;
    ensure!(inserted == 1, "check has no owning exchange");
    Ok(())
}

/// Insert a check under an exchange already authorized by its cached owner.
pub(super) fn admit_live(
    connection: &Connection,
    key: CheckKey<'_>,
    admitted_at_ms: i64,
    name: &str,
) -> Result<()> {
    let exchange_id = crate::identity::row_id(key.exchange.exchange_id)?;
    connection.execute(
        "INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5)",
        params![
            key.check_id,
            exchange_id,
            name,
            StateCode(CheckState::Pending),
            admitted_at_ms,
        ],
    )?;
    Ok(())
}

/// Enter Running by the admitted check and exchange identities.
pub(super) fn start(connection: &Connection, key: CheckKey<'_>, started_at_ms: i64) -> Result<()> {
    let updated = connection.execute(
        "UPDATE \"check\"
         SET state = CASE WHEN started_at_ms IS NULL THEN ?1 ELSE state END,
             started_at_ms = COALESCE(started_at_ms, ?2)
         WHERE id = ?3 AND exchange_id = ?4 AND (state = ?5 OR started_at_ms IS NOT NULL)",
        params![
            StateCode(CheckState::Running),
            started_at_ms,
            key.check_id,
            key.exchange.exchange_id,
            StateCode(CheckState::Pending),
        ],
    )?;
    ensure!(updated == 1, "check is not admitted for start");
    Ok(())
}

/// Write terminal heading, keeping the original completion time on an exact retry.
pub(super) fn finish(
    connection: &Connection,
    key: CheckKey<'_>,
    outcome: CheckState,
    exit_code: Option<i32>,
    heading: Option<&forge_exchange::checks::heading::CheckRunHeading>,
    result: &FinishedCheck,
) -> Result<()> {
    ensure!(
        is_finished(outcome),
        "check finish requires a terminal outcome"
    );
    let heading = heading.map(forge_protocol::codec::to_string).transpose()?;
    let updated = connection.execute(
        "UPDATE \"check\"
         SET state = ?1, finished_at_ms = COALESCE(finished_at_ms, ?2),
             result_artifact_id = ?3, exit_code = ?4, result_facts_json = ?5
         WHERE id = ?6 AND exchange_id = ?7 AND (
              state IN (?8, ?9)
              OR (state = ?1 AND result_artifact_id = ?3 AND exit_code IS ?4
                  AND result_facts_json IS ?5)
         )",
        params![
            StateCode(outcome),
            result.finished_at_ms,
            result.artifact_id,
            exit_code,
            heading,
            key.check_id,
            key.exchange.exchange_id,
            StateCode(CheckState::Pending),
            StateCode(CheckState::Running),
        ],
    )?;
    ensure!(
        updated == 1,
        "check finish conflicts with its current state or saved result"
    );
    Ok(())
}

/// Get a check through its authenticated session and exchange owner.
pub fn current(connection: &Connection, key: CheckKey<'_>) -> Result<Option<SavedCheck>> {
    Ok(connection
        .query_row(
            "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id,
                    run.started_at_ms, run.exit_code
             FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
             WHERE run.id = ?1 AND run.exchange_id = ?2 AND exchange.session_id = ?3",
            params![
                key.check_id,
                key.exchange.exchange_id,
                key.exchange.session_id,
            ],
            decode,
        )
        .optional()?)
}

/// Read an exchange's check records in display order from the check table.
pub(crate) fn runs_in_order(
    connection: &Connection,
    key: ExchangeKey<'_>,
) -> Result<Vec<SavedCheck>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id,
                    run.started_at_ms, run.exit_code
         FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(params![key.exchange_id, key.session_id], decode)?
        .collect::<rusqlite::Result<_>>()?)
}

/// Load a check as it was admitted, before any result.
pub(super) fn stored_run(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
) -> Result<CheckRun> {
    let references = reference_list(
        connection,
        ReferenceScope {
            owner_kind: "check",
            owner_id: id,
            role: INVOCATION,
        },
    )?;
    let [invocation] = references.as_slice() else {
        crate::bail!("check {id} requires one saved invocation");
    };
    Ok(forge_protocol::codec::from_slice(
        &invocation.artifact.read(objects, None)?,
    )?)
}

fn decode(row: &Row<'_>) -> rusqlite::Result<SavedCheck> {
    let StateCode(state) = row.get(2)?;
    let result = match (is_finished(state), row.get(4)?, row.get(5)?) {
        (true, Some(finished_at_ms), Some(artifact_id)) => Some(FinishedCheck {
            finished_at_ms,
            artifact_id,
        }),
        (false, None, None) => None,
        _ => {
            return Err(rusqlite::Error::FromSqlConversionFailure(
                4,
                rusqlite::types::Type::Integer,
                "check terminal state and result reference disagree".into(),
            ));
        }
    };
    Ok(SavedCheck {
        id: row.get(0)?,
        name: row.get(1)?,
        state,
        admitted_at_ms: row.get(3)?,
        started_at_ms: row.get(6)?,
        exit_code: row.get(7)?,
        result,
    })
}

fn is_finished(state: CheckState) -> bool {
    match state {
        CheckState::Pending | CheckState::Running => false,
        CheckState::Passed
        | CheckState::Failed
        | CheckState::Blocked
        | CheckState::Interrupted
        | CheckState::Skipped
        | CheckState::ConfigurationError
        | CheckState::ExecutionError => true,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state_code::UnknownStateCodeError;

    const EXCHANGE: ExchangeKey<'_> = ExchangeKey {
        session_id: "source",
        exchange_id: "1",
    };

    #[test]
    fn reads_check_order_and_result_without_operational_events() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = crate::objects::open(directory.path())?;
        let transaction = connection.transaction()?;
        admit(&transaction, check("second"), 20, "lint")?;
        admit(&transaction, check("first"), 20, "format")?;
        admit(&transaction, check("earliest"), 10, "compile")?;
        let run = check_run("earliest", CheckState::Interrupted, Some(21));
        let artifact = crate::artifact::record::artifact_put(
            &transaction,
            &objects,
            &forge_protocol::codec::to_vec(&run)?,
        )?;
        let result = FinishedCheck {
            finished_at_ms: 21,
            artifact_id: artifact.id,
        };
        finish(
            &transaction,
            check("earliest"),
            CheckState::Interrupted,
            None,
            None,
            &result,
        )?;
        transaction.commit()?;
        let runs = runs_in_order(&connection, EXCHANGE)?;
        assert_eq!(
            runs.iter().map(|run| run.id.as_str()).collect::<Vec<_>>(),
            ["earliest", "first", "second"],
        );
        assert_eq!(runs[0].result.as_ref(), Some(&result));
        assert_eq!(runs[0].state, CheckState::Interrupted);
        let display_run = runs[0]
            .load_result(&connection, &objects, EXCHANGE)?
            .context("missing saved check result")?;
        assert_eq!(display_run.state, CheckState::Interrupted);
        assert_eq!(display_run.completed_at_ms, Some(21));
        assert_eq!(runs[1].result, None);
        assert_eq!(
            current(&connection, check("earliest"))?,
            Some(SavedCheck {
                id: "earliest".into(),
                name: "compile".into(),
                state: CheckState::Interrupted,
                admitted_at_ms: 10,
                started_at_ms: None,
                exit_code: None,
                result: Some(result),
            })
        );
        Ok(())
    }

    #[test]
    fn result_and_owed_message_commit_together() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = crate::objects::open(directory.path())?;
        let key = check("lint");
        let mut run = check_run(key.check_id, CheckState::Running, None);
        super::super::runtime::admit_check(&mut connection, &objects, &run)?;

        run.state = CheckState::Passed;
        run.completed_at_ms = Some(20);
        connection.execute_batch(
            "CREATE TRIGGER reject_pending BEFORE UPDATE ON \"check\"
             BEGIN SELECT RAISE(ABORT, 'fixture rejects pending message'); END;",
        )?;
        assert!(
            super::super::runtime::finish_check(&mut connection, &objects, &run, true).is_err()
        );
        assert!(current(&connection, key)?.unwrap().result.is_none());
        connection.execute_batch("DROP TRIGGER reject_pending")?;

        let message = super::super::runtime::finish_check(&mut connection, &objects, &run, true)?;
        assert!(message.is_some());
        assert!(current(&connection, key)?.unwrap().result.is_some());
        Ok(())
    }

    #[test]
    fn future_check_state_fails_decoding() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        admit(&transaction, check("future"), 20, "compile")?;
        transaction.execute("UPDATE \"check\" SET state = 256 WHERE id = 'future'", [])?;
        let error = current(&transaction, check("future")).unwrap_err();
        let crate::StorageError::Sqlite(rusqlite::Error::FromSqlConversionFailure(_, _, source)) =
            error
        else {
            crate::bail!("expected SQLite conversion failure");
        };
        assert_eq!(
            source.downcast_ref::<UnknownStateCodeError>(),
            Some(&UnknownStateCodeError::new("CheckState", 256)),
        );
        Ok(())
    }

    fn database() -> Result<Connection> {
        let connection = crate::tests::history_database()?;
        connection.execute_batch(
            "INSERT INTO session (
                 id, workspace_path, name, session_type, provider, settings, deleted,
                 created_at_ms, updated_at_ms
             ) VALUES ('source', '.', 'source', 0, 'mock', '{}', 0, 0, 0);
             SAVEPOINT fixture_exchange;
             INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES ('source', 1, 0, 0, '.');
             INSERT INTO exchange_summary(exchange_id) VALUES (last_insert_rowid());
             RELEASE fixture_exchange;",
        )?;
        Ok(connection)
    }

    fn check(check_id: &str) -> CheckKey<'_> {
        CheckKey {
            exchange: EXCHANGE,
            check_id,
        }
    }

    /// Place a check at the lifecycle point under test.
    fn check_run(id: &str, state: CheckState, completed_at_ms: Option<i64>) -> CheckRun {
        CheckRun {
            state,
            completed_at_ms,
            ..forge_exchange::test_support::check_run(
                id,
                EXCHANGE.session_id,
                EXCHANGE.exchange_id,
                10,
            )
        }
    }
}
