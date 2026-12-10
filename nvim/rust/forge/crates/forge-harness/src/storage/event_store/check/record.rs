//! Check rows used for lifecycle validation and saved timeline expansion.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};

use super::{CheckOwner, CheckRunState, CheckState, ExchangeOwner, FINDING, INVOCATION};
use crate::{
    checks::CheckRun,
    storage::{
        event_store::{
            artifact::{
                ReferenceScope,
                record::{ArtifactId, artifact_get, artifact_put, reference_list},
            },
            exchange_summary::record::CompletedExchangeSummary,
            state_code::StateCode,
        },
        objects::ObjectStore,
    },
};

/// Locate the check's display result after its terminal commit.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct FinishedCheck {
    /// Recorded terminal timestamp.
    pub(in crate::storage::event_store) finished_at_ms: i64,
    /// Result object owned by this check.
    pub(in crate::storage::event_store) artifact_id: ArtifactId,
}

/// Current lifecycle and display data for one admitted check.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct SavedCheck {
    /// Identity from the check supervisor.
    pub(in crate::storage::event_store) id: String,
    /// Definition name saved at admission.
    pub(in crate::storage::event_store) name: String,
    /// Current command or collection state.
    pub(in crate::storage::event_store) state: CheckRunState,
    /// Admission timestamp used for display ordering.
    pub(in crate::storage::event_store) admitted_at_ms: i64,
    /// First recorded process start.
    pub(in crate::storage::event_store) started_at_ms: Option<i64>,
    /// Process exit observed while collecting.
    pub(in crate::storage::event_store) collected_at_ms: Option<i64>,
    /// Exit code observed for a single command.
    pub(in crate::storage::event_store) exit_code: Option<i32>,
    /// Result reference for a finished run.
    pub(in crate::storage::event_store) result: Option<FinishedCheck>,
}

impl SavedCheck {
    /// Load the display result directly from its owned artifact.
    pub(in crate::storage::event_store) fn load_result(
        &self,
        connection: &Connection,
        objects: &ObjectStore,
        owner: ExchangeOwner<'_>,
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
        let run: CheckRun = crate::codec::from_slice(&artifact.read(objects, None)?)?;
        ensure!(
            run.id == self.id
                && run.owner.session_id() == owner.session_id
                && run.owner.exchange_id() == Some(owner.exchange_id)
                && self.state == CheckRunState::Command(run.state)
                && run.completed_at_ms == Some(result.finished_at_ms),
            "check result does not match its saved execution"
        );
        Ok(Some(run))
    }
}

/// Admit a pending row in the same transaction as its operational evidence.
pub(in crate::storage::event_store) fn admit(
    connection: &Connection,
    owner: CheckOwner<'_>,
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
            owner.check_id,
            name,
            StateCode(CheckRunState::Command(CheckState::Pending)),
            admitted_at_ms,
            owner.exchange.exchange_id,
            owner.exchange.session_id,
        ],
    )?;
    ensure!(inserted == 1, "check has no owning exchange");
    Ok(())
}

/// Insert a check under an exchange already authorized by its resident owner.
pub(super) fn admit_live(
    connection: &Connection,
    owner: CheckOwner<'_>,
    admitted_at_ms: i64,
    name: &str,
) -> Result<()> {
    let exchange_id = super::super::admission::row_id(owner.exchange.exchange_id)?;
    connection.execute(
        "INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5)",
        params![
            owner.check_id,
            exchange_id,
            name,
            StateCode(CheckRunState::Command(CheckState::Pending)),
            admitted_at_ms,
        ],
    )?;
    Ok(())
}

/// Enter Running by the admitted check and exchange identities.
pub(super) fn start(
    connection: &Connection,
    owner: CheckOwner<'_>,
    started_at_ms: i64,
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE \"check\"
         SET state = CASE WHEN started_at_ms IS NULL THEN ?1 ELSE state END,
             started_at_ms = COALESCE(started_at_ms, ?2)
         WHERE id = ?3 AND exchange_id = ?4 AND (state = ?5 OR started_at_ms IS NOT NULL)",
        params![
            StateCode(CheckRunState::Command(CheckState::Running)),
            started_at_ms,
            owner.check_id,
            owner.exchange.exchange_id,
            StateCode(CheckRunState::Command(CheckState::Pending)),
        ],
    )?;
    ensure!(updated == 1, "check is not admitted for start");
    Ok(())
}

/// Enter collection while retaining the first process exit.
pub(super) fn collect(
    connection: &Connection,
    owner: CheckOwner<'_>,
    collected_at_ms: i64,
    exit_code: Option<i32>,
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE \"check\"
         SET state = CASE WHEN collected_at_ms IS NULL THEN ?1 ELSE state END,
             collected_at_ms = COALESCE(collected_at_ms, ?2),
             exit_code = ?3
         WHERE id = ?4 AND exchange_id = ?5
           AND (state = ?6 OR (collected_at_ms IS NOT NULL AND exit_code IS ?3))",
        params![
            StateCode(CheckRunState::Collecting),
            collected_at_ms,
            exit_code,
            owner.check_id,
            owner.exchange.exchange_id,
            StateCode(CheckRunState::Command(CheckState::Running)),
        ],
    )?;
    ensure!(
        updated == 1,
        "check cannot collect or its recorded exit code changed"
    );
    Ok(())
}

/// Write terminal facts, keeping the original completion time on an exact retry.
pub(super) fn finish(
    connection: &Connection,
    owner: CheckOwner<'_>,
    outcome: CheckState,
    exit_code: Option<i32>,
    facts: Option<&crate::buffer::projection::CheckRunFacts>,
    result: &FinishedCheck,
) -> Result<()> {
    let next = CheckRunState::Command(outcome);
    ensure!(
        is_finished(next),
        "check finish requires a terminal outcome"
    );
    let facts = facts.map(crate::codec::to_string).transpose()?;
    let updated = connection.execute(
        "UPDATE \"check\"
         SET state = ?1, finished_at_ms = COALESCE(finished_at_ms, ?2),
             result_artifact_id = ?3, exit_code = ?4, result_facts_json = ?5
         WHERE id = ?6 AND exchange_id = ?7 AND (
              (state IN (?8, ?9, ?10) AND (collected_at_ms IS NULL OR exit_code IS ?4))
              OR (state = ?1 AND result_artifact_id = ?3 AND exit_code IS ?4
                  AND result_facts_json IS ?5)
         )",
        params![
            StateCode(next),
            result.finished_at_ms,
            result.artifact_id,
            exit_code,
            facts,
            owner.check_id,
            owner.exchange.exchange_id,
            StateCode(CheckRunState::Command(CheckState::Pending)),
            StateCode(CheckRunState::Command(CheckState::Running)),
            StateCode(CheckRunState::Collecting),
        ],
    )?;
    ensure!(
        updated == 1,
        "check finish conflicts with its current state or saved result"
    );
    Ok(())
}

/// Get a check through its authenticated session and exchange owner.
pub(in crate::storage::event_store) fn current(
    connection: &Connection,
    owner: CheckOwner<'_>,
) -> Result<Option<SavedCheck>> {
    Ok(connection
        .query_row(
            "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id,
                    run.started_at_ms, run.collected_at_ms, run.exit_code
             FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
             WHERE run.id = ?1 AND run.exchange_id = ?2 AND exchange.session_id = ?3",
            params![
                owner.check_id,
                owner.exchange.exchange_id,
                owner.exchange.session_id,
            ],
            decode,
        )
        .optional()?)
}

/// Read an exchange's check records in display order from the check table.
pub(in crate::storage::event_store) fn runs_in_order(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<SavedCheck>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id,
                    run.started_at_ms, run.collected_at_ms, run.exit_code
         FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(params![owner.exchange_id, owner.session_id], decode)?
        .collect::<rusqlite::Result<_>>()?)
}

/// Read the unfinished check rows owned by this exchange.
pub(in crate::storage::event_store) fn outstanding(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<SavedCheck>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id,
                    run.started_at_ms, run.collected_at_ms, run.exit_code
         FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
           AND run.state IN (?3, ?4, ?5)
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(
            params![
                owner.exchange_id,
                owner.session_id,
                StateCode(CheckRunState::Command(CheckState::Pending)),
                StateCode(CheckRunState::Command(CheckState::Running)),
                StateCode(CheckRunState::Collecting),
            ],
            decode,
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Apply committed check facts while the writer builds the collapsed summary.
pub(in crate::storage::event_store) fn apply_summary(
    connection: &Connection,
    summary: &mut CompletedExchangeSummary,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT result_facts_json FROM \"check\"
         WHERE exchange_id = ?1 AND result_facts_json IS NOT NULL
         ORDER BY admitted_at_ms, id",
    )?;
    let mut rows = statement.query([summary.exchange_id])?;
    let mut facts = Vec::new();
    while let Some(row) = rows.next()? {
        facts.push(crate::codec::from_str::<
            crate::buffer::projection::CheckRunFacts,
        >(&row.get::<_, String>(0)?)?);
    }
    let Some(group) = crate::buffer::projection::CheckRunFacts::settled(&facts) else {
        return Ok(());
    };
    summary.check_latest_state = Some(group.state);
    summary.check_latest_diagnostic = group.diagnostic;
    summary.check_has_detail = group.has_details;
    summary.check_duration_ms = Some(group.duration_ms);
    summary.check_run_count = group.run_count;
    (
        summary.check_definition_passed_count,
        summary.check_definition_count,
    ) = group.definitions;
    (summary.check_case_passed_count, summary.check_case_count) = group.cases;
    Ok(())
}

/// Close this exchange's unfinished check rows after acquiring a replacement owner.
pub(in crate::storage::event_store) fn interrupt_detached_for_exchange(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: ExchangeOwner<'_>,
    stopped: bool,
    now_ms: i64,
) -> Result<()> {
    if stopped {
        use crate::storage::pending_messages::{self, PendingPayload};
        for message in pending_messages::load_for_recipient(connection, exchange.session_id)? {
            let payload @ PendingPayload::Provider(_) = message.decode()? else {
                continue;
            };
            let (input, _) = payload.into_input_and_source()?;
            if input
                .turn()
                .check_results()
                .any(|result| result.exchange_id == exchange.exchange_id)
            {
                pending_messages::remove(connection, exchange.session_id, &message.id)?;
            }
        }
    }
    for run in outstanding(connection, exchange)? {
        interrupt_detached(
            connection,
            objects,
            CheckOwner {
                exchange,
                check_id: &run.id,
            },
            now_ms,
        )?;
    }
    Ok(())
}

/// Preserve committed findings when an admitted check loses its collection worker.
pub(in crate::storage::event_store) fn interrupt_detached(
    connection: &Connection,
    objects: &ObjectStore,
    owner: CheckOwner<'_>,
    finished_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "check recovery requires a transaction"
    );
    let saved = current(connection, owner)?.context("recover a check with no admitted row")?;
    if saved.result.is_some() {
        return Ok(());
    }
    let mut run = stored_run(connection, objects, owner.check_id)?;
    ensure!(
        run.id == owner.check_id
            && run.owner.session_id() == owner.exchange.session_id
            && run.owner.exchange_id() == Some(owner.exchange.exchange_id),
        "recovered check evidence belongs to another execution"
    );
    ensure!(
        run.completed_at_ms.is_none(),
        "unfinished check has a completed invocation"
    );
    run.interrupt();
    run.completed_at_ms = Some(finished_at_ms);
    if let Some(event) = run.lifecycle.last_mut() {
        event.created_at_ms = finished_at_ms;
    }
    for command in &mut run.commands {
        if matches!(command.state, CheckState::Pending | CheckState::Running) {
            command.state = CheckState::Interrupted;
            command.completed_at_ms = Some(finished_at_ms);
        }
    }
    let artifact = artifact_put(connection, objects, &crate::codec::to_vec(&run)?)?;
    owner.finish(
        connection,
        finished_at_ms,
        CheckState::Interrupted,
        saved.exit_code,
        Some(&crate::buffer::projection::CheckRunFacts::capture(&run)),
        artifact.id,
    )?;
    connection.execute(
        "DELETE FROM artifact_reference WHERE owner_kind = 'check' AND owner_id = ?1 AND role = ?2",
        params![owner.check_id, FINDING],
    )?;
    Ok(())
}

/// Reconstruct an admitted check and its collected command findings.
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
        anyhow::bail!("check {id} requires one saved invocation");
    };
    let mut run: CheckRun = crate::codec::from_slice(&invocation.artifact.read(objects, None)?)?;
    for finding in reference_list(
        connection,
        ReferenceScope {
            owner_kind: "check",
            owner_id: id,
            role: FINDING,
        },
    )? {
        let command = run
            .commands
            .get_mut(usize::try_from(finding.ordinal)?)
            .context("check finding has no admitted command")?;
        let evidence: crate::checks::CommandCheck =
            crate::codec::from_slice(&finding.artifact.read(objects, None)?)?;
        ensure!(
            command.id == evidence.id && evidence.completed_at_ms.is_some(),
            "check finding has the wrong command identity"
        );
        *command = evidence;
    }
    Ok(run)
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
        collected_at_ms: row.get(7)?,
        exit_code: row.get(8)?,
        result,
    })
}

fn is_finished(state: CheckRunState) -> bool {
    match state {
        CheckRunState::Collecting
        | CheckRunState::Command(CheckState::Pending | CheckState::Running) => false,
        CheckRunState::Command(
            CheckState::Passed
            | CheckState::Failed
            | CheckState::Blocked
            | CheckState::Interrupted
            | CheckState::Skipped
            | CheckState::ConfigurationError
            | CheckState::ExecutionError
            | CheckState::Stale
            | CheckState::Stopped,
        ) => true,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::storage::event_store::{
        artifact::record::reference_put, state_code::UnknownStateCode,
    };

    const EXCHANGE: ExchangeOwner<'_> = ExchangeOwner {
        session_id: "source",
        exchange_id: "1",
    };

    #[test]
    fn reads_check_order_and_result_without_operational_events() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        admit(&transaction, check("second"), 20, "lint")?;
        admit(&transaction, check("first"), 20, "format")?;
        admit(&transaction, check("earliest"), 10, "compile")?;
        let run = check_run("earliest", CheckState::Interrupted, Some(21))?;
        let artifact = artifact_put(&transaction, &objects, &crate::codec::to_vec(&run)?)?;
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
        assert_eq!(
            runs[0].state,
            CheckRunState::Command(CheckState::Interrupted)
        );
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
                state: CheckRunState::Command(CheckState::Interrupted),
                admitted_at_ms: 10,
                started_at_ms: None,
                collected_at_ms: None,
                exit_code: None,
                result: Some(result),
            })
        );
        Ok(())
    }

    #[test]
    fn interrupted_collection_saves_a_display_result_without_delivery_authority() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        let owner = check("collecting");
        admit(&transaction, owner, 10, "lint")?;
        start(&transaction, owner, 10)?;
        collect(&transaction, owner, 11, Some(1))?;
        let mut admitted = check_run(owner.check_id, CheckState::Running, None)?;
        let command: crate::checks::CommandCheck = serde_json::from_value(serde_json::json!({
            "id":"lint", "command":"lint", "selected":true, "state":"pending", "output_bytes":0
        }))?;
        let mut next = command.clone();
        next.id = "tests".into();
        admitted.commands.extend([command.clone(), next]);
        reference_put(
            &transaction,
            &objects,
            ReferenceScope {
                owner_kind: "check",
                owner_id: owner.check_id,
                role: INVOCATION,
            },
            0,
            None,
            &crate::codec::to_vec(&admitted)?,
        )?;
        record_tool_receipt(&transaction, &objects, owner)?;

        let mut failed = command;
        failed.state = CheckState::Failed;
        failed.completed_at_ms = Some(11);
        failed.exit_code = Some(1);
        super::super::runtime::write_finding(&transaction, &objects, owner.check_id, 0, &failed)?;

        interrupt_detached(&transaction, &objects, owner, 20)?;
        interrupt_detached(&transaction, &objects, owner, 21)?;
        transaction.commit()?;

        let saved = current(&connection, owner)?.context("missing recovered check")?;
        let result = saved
            .load_result(&connection, &objects, EXCHANGE)?
            .context("missing interrupted result")?;
        assert_eq!(result.state, CheckState::Interrupted);
        assert_eq!(result.completed_at_ms, Some(20));
        assert_eq!(result.commands[0].state, CheckState::Failed);
        assert_eq!(result.commands[0].completed_at_ms, Some(11));
        assert_eq!(result.commands[0].exit_code, Some(1));
        assert_eq!(result.commands[1].state, CheckState::Interrupted);
        assert_eq!(result.commands[1].completed_at_ms, Some(20));
        assert_eq!(saved.exit_code, Some(1));
        assert_eq!(saved.collected_at_ms, Some(11));
        assert!(
            crate::storage::pending_messages::load_for_recipient(&connection, EXCHANGE.session_id)?
                .is_empty()
        );
        Ok(())
    }

    #[test]
    fn result_and_owed_message_commit_together() -> Result<()> {
        use crate::storage::pending_messages;

        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let owner = check("lint");
        let mut run = check_run(owner.check_id, CheckState::Running, None)?;
        let transaction = connection.transaction()?;
        super::super::runtime::write(&transaction, &objects, &run)?;
        record_tool_receipt(&transaction, &objects, owner)?;
        transaction.commit()?;

        run.state = CheckState::Passed;
        run.completed_at_ms = Some(20);
        connection.execute_batch(
            "CREATE TRIGGER reject_pending BEFORE INSERT ON pending_messages
             BEGIN SELECT RAISE(ABORT, 'fixture rejects pending message'); END;",
        )?;
        let transaction = connection.transaction()?;
        assert!(super::super::runtime::write(&transaction, &objects, &run).is_err());
        transaction.rollback()?;
        assert!(current(&connection, owner)?.unwrap().result.is_none());
        assert!(pending_messages::load_for_recipient(&connection, EXCHANGE.session_id)?.is_empty());
        connection.execute_batch("DROP TRIGGER reject_pending")?;

        let transaction = connection.transaction()?;
        assert_eq!(
            super::super::runtime::write(&transaction, &objects, &run)?.len(),
            1
        );
        transaction.commit()?;
        assert!(current(&connection, owner)?.unwrap().result.is_some());
        let pending = pending_messages::load_for_recipient(&connection, EXCHANGE.session_id)?;
        let [result] = pending.as_slice() else {
            anyhow::bail!("expected one queued check result");
        };
        pending_messages::remove(&connection, EXCHANGE.session_id, &result.id)?;
        let transaction = connection.transaction()?;
        assert!(super::super::runtime::write(&transaction, &objects, &run)?.is_empty());
        transaction.commit()?;
        assert!(pending_messages::load_for_recipient(&connection, EXCHANGE.session_id)?.is_empty());
        Ok(())
    }

    #[test]
    fn future_check_state_fails_decoding_and_cannot_enter_active_selection() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        admit(&transaction, check("active"), 10, "lint")?;
        admit(&transaction, check("future"), 20, "compile")?;
        transaction.execute("UPDATE \"check\" SET state = 256 WHERE id = 'future'", [])?;
        let active = outstanding(&transaction, EXCHANGE)?;
        assert_eq!(active.len(), 1);
        assert_eq!(active[0].id, "active");

        let error = current(&transaction, check("future")).unwrap_err();
        let rusqlite::Error::FromSqlConversionFailure(_, _, source) = error.downcast()? else {
            anyhow::bail!("expected SQLite conversion failure");
        };
        assert_eq!(
            source.downcast_ref::<UnknownStateCode>(),
            Some(&UnknownStateCode::new("CheckRunState", 256)),
        );
        Ok(())
    }

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("../schema_v114.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (
                 id, workspace_path, name, session_type, provider, settings, deleted,
                 created_at_ms, updated_at_ms
             ) VALUES ('source', '.', 'source', 0, 'mock', '{}', 0, 0, 0);
             INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
             VALUES ('source', 1, 0, 0);",
        )?;
        Ok(connection)
    }

    fn check(check_id: &str) -> CheckOwner<'_> {
        CheckOwner {
            exchange: EXCHANGE,
            check_id,
        }
    }

    fn check_run(id: &str, state: CheckState, completed_at_ms: Option<i64>) -> Result<CheckRun> {
        Ok(serde_json::from_value(serde_json::json!({
            "id": id,
            "owner": {
                "kind": "exchange",
                "session_id": EXCHANGE.session_id,
                "exchange_id": EXCHANGE.exchange_id,
                "node_count": 0
            },
            "revision": 0, "shell": "system", "workspace": ".", "environment_digest": "fixture",
            "started_at_ms": 10, "completed_at_ms": completed_at_ms, "state": state,
            "workspace_digest": {}, "commands": [],
            "progress": crate::plan::execution::SemanticProgress::default()
        }))?)
    }

    fn record_tool_receipt(
        connection: &Connection,
        objects: &ObjectStore,
        owner: CheckOwner<'_>,
    ) -> Result<()> {
        reference_put(
            connection,
            objects,
            ReferenceScope {
                owner_kind: "check",
                owner_id: owner.check_id,
                role: "tool_receipt",
            },
            0,
            None,
            b"tool receipt",
        )?;
        Ok(())
    }
}
