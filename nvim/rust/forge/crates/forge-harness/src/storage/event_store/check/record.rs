//! Check rows used for lifecycle validation and saved timeline expansion.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};

use super::{
    CheckEvent, CheckFinish, CheckFinishOrigin, CheckOwner, CheckRunState, CheckState,
    ExchangeOwner, INVOCATION, PROGRESS,
};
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

/// Commit a validated transition in the same transaction as its lifecycle observation.
pub(in crate::storage::event_store) fn transition(
    connection: &Connection,
    owner: CheckOwner<'_>,
    previous: CheckRunState,
    next: CheckRunState,
    result: Option<&FinishedCheck>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "check transition requires a transaction"
    );
    ensure!(
        is_finished(next) == result.is_some(),
        "check terminal state and result reference must be committed together"
    );
    let updated = connection.execute(
        "UPDATE \"check\" SET state = ?1, finished_at_ms = ?2, result_artifact_id = ?3
         WHERE id = ?4 AND state = ?5 AND exchange_id = (
             SELECT id FROM exchange WHERE id = ?6 AND session_id = ?7
         )",
        params![
            StateCode(next),
            result.map(|result| result.finished_at_ms),
            result.map(|result| result.artifact_id),
            owner.check_id,
            StateCode(previous),
            owner.exchange.exchange_id,
            owner.exchange.session_id,
        ],
    )?;
    ensure!(updated == 1, "check state or ownership changed");
    Ok(())
}

/// Get a check through its authenticated session and exchange owner.
pub(in crate::storage::event_store) fn current(
    connection: &Connection,
    owner: CheckOwner<'_>,
) -> Result<Option<SavedCheck>> {
    Ok(connection
        .query_row(
            "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id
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
        "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id
         FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(params![owner.exchange_id, owner.session_id], decode)?
        .collect::<rusqlite::Result<_>>()?)
}

/// Read work that can still block exchange settlement.
pub(in crate::storage::event_store) fn outstanding(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<SavedCheck>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id, run.name, run.state, run.admitted_at_ms, run.finished_at_ms, run.result_artifact_id
         FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
           AND run.state IN (?3, ?4, ?5)
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retired
               WHERE retired.item_id = run.id AND retired.session_id = ?2
                 AND retired.exchange_id = ?1 AND retired.kind = 'check_retired'
                 AND retired.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
           )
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

/// Get collected result IDs in the order an unfinished exchange should replay them.
///
/// Acceptance by a prior owner leaves the result replayable. Explicit retirement and
/// terminal diagnostics created by recovery remove its delivery authority.
pub(in crate::storage::event_store) fn replayable_results(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
        "SELECT run.id FROM \"check\" AS run
         JOIN exchange ON exchange.id = run.exchange_id
         JOIN session_event AS finished ON finished.item_id = run.id
           AND finished.session_id = exchange.session_id AND finished.exchange_id = exchange.id
           AND finished.kind = 'check_finished'
           AND finished.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
         WHERE run.exchange_id = ?1 AND exchange.session_id = ?2
           AND exchange.state IN (?3, ?4, ?5)
           AND run.state IN (?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14)
           AND exchange.history_disposition = ?15 AND exchange.retracted_at_ms IS NULL
           AND run.result_artifact_id IS NOT NULL
           AND COALESCE(json_extract(finished.details, '$.origin'), 'collected') = 'collected'
           AND EXISTS (
               SELECT 1 FROM artifact_reference AS receipt
               WHERE receipt.owner_kind = 'check' AND receipt.owner_id = run.id AND receipt.role = 'tool_receipt'
           )
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retired
               WHERE retired.item_id = run.id AND retired.session_id = ?2
                 AND retired.exchange_id = ?1 AND retired.kind = 'check_retired'
                 AND retired.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
           )
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    Ok(statement
        .query_map(
            params![
                owner.exchange_id,
                owner.session_id,
                StateCode(crate::exchange::ExchangeState::Queued),
                StateCode(crate::exchange::ExchangeState::Running),
                StateCode(crate::exchange::ExchangeState::Finalizing),
                StateCode(CheckRunState::Command(CheckState::Passed)),
                StateCode(CheckRunState::Command(CheckState::Failed)),
                StateCode(CheckRunState::Command(CheckState::Blocked)),
                StateCode(CheckRunState::Command(CheckState::Interrupted)),
                StateCode(CheckRunState::Command(CheckState::Skipped)),
                StateCode(CheckRunState::Command(CheckState::ConfigurationError)),
                StateCode(CheckRunState::Command(CheckState::ExecutionError)),
                StateCode(CheckRunState::Command(CheckState::Stale)),
                StateCode(CheckRunState::Command(CheckState::Stopped)),
                StateCode(crate::exchange::HistoryDisposition::Current),
            ],
            |row| row.get(0),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Apply committed check facts while the writer builds the collapsed summary.
pub(in crate::storage::event_store) fn apply_summary(
    connection: &Connection,
    summary: &mut CompletedExchangeSummary,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT finished.details FROM \"check\" AS run
         JOIN session_event AS finished ON finished.item_id = run.id
           AND finished.exchange_id = run.exchange_id
           AND finished.kind = 'check_finished'
           AND finished.kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished')
         WHERE run.exchange_id = ?1 AND run.result_artifact_id IS NOT NULL
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    let mut rows = statement.query([summary.exchange_id])?;
    let mut facts = Vec::new();
    while let Some(row) = rows.next()? {
        let details: String = row.get(0)?;
        let finish: CheckFinish = crate::codec::from_str(&details)?;
        if let Some(finish_facts) = finish.facts {
            facts.push(finish_facts);
        }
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

/// Settle an admitted check whose worker was lost, preserving its saved progress for display.
///
/// The caller holds the session recovery authority and rolls back its transaction on error.
/// The operational finish records that this result is ineligible for provider delivery.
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
        "unfinished check has a completed invocation or progress artifact"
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
    transition(
        connection,
        owner,
        saved.state,
        CheckRunState::Command(CheckState::Interrupted),
        Some(&FinishedCheck {
            finished_at_ms,
            artifact_id: artifact.id,
        }),
    )?;
    let exit_code = if saved.state == CheckRunState::Collecting {
        owner
            .history(connection)?
            .into_iter()
            .find_map(|entry| match entry.event {
                CheckEvent::Collecting { exit_code } => Some(exit_code),
                _ => None,
            })
            .context("recover collecting check without a process exit observation")?
    } else {
        None
    };
    owner.append(
        connection,
        finished_at_ms,
        "check_finished",
        Some(&crate::codec::to_string(&CheckFinish {
            outcome: CheckState::Interrupted,
            exit_code,
            diagnostic: None,
            facts: Some(crate::buffer::projection::CheckRunFacts::capture(&run)),
            origin: CheckFinishOrigin::OwnerLost,
        })?),
    )?;
    Ok(())
}

/// Read saved progress or its originating check invocation.
pub(super) fn stored_run(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
) -> Result<CheckRun> {
    for role in [PROGRESS, INVOCATION] {
        let references = reference_list(
            connection,
            ReferenceScope {
                owner_kind: "check",
                owner_id: id,
                role,
            },
        )?;
        match references.as_slice() {
            [] => continue,
            [reference] => {
                return Ok(crate::codec::from_slice(
                    &reference.artifact.read(objects, None)?,
                )?);
            }
            _ => anyhow::bail!("check {id} has multiple {role} artifacts"),
        }
    }
    anyhow::bail!("check {id} has no saved invocation")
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
        transaction.execute_batch("DROP TABLE session_event")?;
        admit(&transaction, check("second"), 20, "lint")?;
        admit(&transaction, check("first"), 20, "format")?;
        admit(&transaction, check("earliest"), 10, "compile")?;
        let run = check_run("earliest", CheckState::Interrupted, Some(21))?;
        let artifact = artifact_put(&transaction, &objects, &crate::codec::to_vec(&run)?)?;
        let result = FinishedCheck {
            finished_at_ms: 21,
            artifact_id: artifact.id,
        };
        transition(
            &transaction,
            check("earliest"),
            CheckRunState::Command(CheckState::Pending),
            CheckRunState::Command(CheckState::Interrupted),
            Some(&result),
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
        transition(
            &transaction,
            owner,
            CheckRunState::Command(CheckState::Pending),
            CheckRunState::Collecting,
            None,
        )?;
        owner.append(
            &transaction,
            11,
            "check_collecting",
            Some(r#"{"exit_code":1}"#),
        )?;
        let pending = check_run(owner.check_id, CheckState::Running, None)?;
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
            &crate::codec::to_vec(&pending)?,
        )?;
        record_tool_receipt(&transaction, &objects, owner)?;
        interrupt_detached(&transaction, &objects, owner, 20)?;
        interrupt_detached(&transaction, &objects, owner, 21)?;
        transaction.commit()?;

        let saved = current(&connection, owner)?.context("missing recovered check")?;
        let result = saved
            .load_result(&connection, &objects, EXCHANGE)?
            .context("missing interrupted result")?;
        assert_eq!(result.state, CheckState::Interrupted);
        assert_eq!(result.completed_at_ms, Some(20));
        let history = owner.history(&connection)?;
        let [_, finished] = history.as_slice() else {
            anyhow::bail!("expected one collection observation and one recovered finish");
        };
        let CheckEvent::Finished(finish) = &finished.event else {
            anyhow::bail!("expected an interrupted check finish");
        };
        assert_eq!(finish.outcome, CheckState::Interrupted);
        assert_eq!(finish.exit_code, Some(1));
        assert_eq!(finish.origin, CheckFinishOrigin::OwnerLost);
        assert!(finish.facts.is_some());
        assert!(replayable_results(&connection, EXCHANGE)?.is_empty());
        Ok(())
    }

    #[test]
    fn accepted_check_result_stays_replayable_until_retired_or_exchange_completed() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        for (id, admitted_at_ms) in [("second", 11), ("first", 10)] {
            let owner = check(id);
            admit(&transaction, owner, admitted_at_ms, "lint")?;
            let run = check_run(id, CheckState::Passed, Some(20))?;
            let artifact = artifact_put(&transaction, &objects, &crate::codec::to_vec(&run)?)?;
            transition(
                &transaction,
                owner,
                CheckRunState::Command(CheckState::Pending),
                CheckRunState::Command(CheckState::Passed),
                Some(&FinishedCheck {
                    finished_at_ms: 20,
                    artifact_id: artifact.id,
                }),
            )?;
            owner.append(
                &transaction,
                20,
                "check_finished",
                Some(&crate::codec::to_string(&CheckFinish {
                    outcome: CheckState::Passed,
                    exit_code: None,
                    diagnostic: None,
                    facts: Some(crate::buffer::projection::CheckRunFacts::capture(&run)),
                    origin: CheckFinishOrigin::Collected,
                })?),
            )?;
            record_tool_receipt(&transaction, &objects, owner)?;
            owner.append(&transaction, 21, "check_result_delivered", None)?;
        }
        assert_eq!(
            replayable_results(&transaction, EXCHANGE)?,
            ["first", "second"]
        );
        let restored = crate::storage::SqliteStore::restore_collected_check_queue(
            &transaction,
            directory.path(),
            EXCHANGE.session_id,
            7,
        )?;
        let run_ids = restored
            .iter()
            .flat_map(|input| {
                input
                    .turn()
                    .into_iter()
                    .flat_map(|turn| turn.check_results())
            })
            .map(|result| result.run_id.as_str())
            .collect::<Vec<_>>();
        assert_eq!(run_ids, ["first", "second"]);
        assert_eq!(
            super::super::pending_result_ids(&transaction, EXCHANGE)?,
            ["first", "second"]
        );

        check("first").append(&transaction, 22, "check_retired", None)?;
        assert_eq!(replayable_results(&transaction, EXCHANGE)?, ["second"]);
        let restored_again = crate::storage::SqliteStore::restore_collected_check_queue(
            &transaction,
            directory.path(),
            EXCHANGE.session_id,
            8,
        )?;
        assert_eq!(restored_again.len(), 1);
        assert_ne!(restored_again[0].id, restored[1].id);
        assert_eq!(
            super::super::pending_result_ids(&transaction, EXCHANGE)?,
            ["second"]
        );
        transaction.execute(
            "UPDATE exchange SET state = ?1, closed_at_ms = 23 WHERE id = ?2",
            params![
                StateCode(crate::exchange::ExchangeState::Complete),
                EXCHANGE.exchange_id
            ],
        )?;
        assert!(replayable_results(&transaction, EXCHANGE)?.is_empty());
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
        connection.execute_batch(include_str!("../schema_v108.sql"))?;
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
