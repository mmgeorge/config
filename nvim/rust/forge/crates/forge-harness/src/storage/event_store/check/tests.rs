use super::*;
use crate::exchange::ExchangeOutcome;

const EXCHANGE: ExchangeOwner<'static> = ExchangeOwner {
    session_id: "root",
    exchange_id: "1",
};

#[test]
fn collected_tool_check_blocks_close_until_delivery_or_stop() -> Result<()> {
    use crate::session::SessionStore;
    use serde_json::json;

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"collected-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "completed_at_ms":40, "state":"passed", "workspace_digest":{},
        "commands":[], "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    let scope = crate::provider::InvocationScope::new(
        crate::provider::ThreadOwner::root(&exchange.session_id),
        exchange.id.as_str(),
    );
    let receipt = crate::codec::to_vec(&json!({
        "scope":scope, "call_id":"tool", "request":crate::checks::RunRequest::default(),
        "run_id":run.id, "state":"admitted"
    }))?;
    assert!(store.event_check_write(&run, Some(&receipt))?);
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    assert!(outstanding(&store.connection, owner)?.is_empty());

    let error = exchange
        .commit_finish(ExchangeOutcome::Complete, 50, |closed, _| {
            store.save_event_exchange_close(closed)
        })
        .expect_err("a collected check still owes a result to its exchange");
    assert!(format!("{error:#}").contains("outstanding check results"));
    assert_eq!(exchange.state(), ExchangeState::Running);
    exchange.cancellation_requested = true;
    exchange.finish(ExchangeOutcome::Cancelled, 60)?;
    store.save_event_stopped_exchange(&exchange)?;
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("indexed check history")?;
    assert_eq!(history[0].state, CheckState::Passed);
    assert_eq!(history[0].completed_at_ms, Some(40));
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("stopped exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    Ok(())
}

#[test]
fn stopped_exchange_closes_before_its_retired_check_finishes() -> Result<()> {
    use crate::session::SessionStore;
    use forge_buffer::{identity::FoldId, width::WidthProfile};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let original_log = directory.path().join("check.log");
    let log = b"fixture check output\n";
    std::fs::write(&original_log, log)?;
    let mut run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id":"retired-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"running", "workspace_digest":{},
        "commands":[{"id":"command", "command":"fixture check command", "state":"running",
            "selected":true, "started_at_ms":30, "stdout":"unused.stdout", "stderr":"unused.stderr",
            "output":original_log, "output_bytes":log.len(), "preview":""}],
        "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    assert!(store.event_check_write(&run, None)?);

    exchange.cancellation_requested = true;
    exchange.finish(ExchangeOutcome::Cancelled, 40)?;
    store.save_event_stopped_exchange(&exchange)?;
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("no indexed checks")?;
    assert_eq!(history[0].state, CheckState::Running);
    let width = WidthProfile::default();
    let group = format!("{}:results:checks", exchange.id);
    let before = store
        .indexed_transcript_summary(&exchange.session_id, &exchange.id, &width)?
        .context("missing stopped exchange summary")?;
    assert!(before.entry.block.iter().all(|block| block.id.0 != group));

    run.state = CheckState::Passed;
    run.completed_at_ms = Some(50);
    run.commands[0].state = CheckState::Passed;
    run.commands[0].completed_at_ms = Some(50);
    run.commands[0].exit_code = Some(0);
    assert!(store.event_check_write(&run, None)?);
    assert!(store.event_check_write(&run, None)?);
    std::fs::remove_file(&original_log)?;
    let after = store
        .indexed_transcript_summary(&exchange.session_id, &exchange.id, &width)?
        .context("missing refreshed check summary")?;
    let heading = after
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == group)
        .context("missing collapsed Checks heading")?;
    assert!(
        heading
            .text
            .row(0)
            .is_some_and(|row| row.contains("1 run · 1/1 checks passed"))
    );
    assert!(after.entry.block.iter().all(|block| {
        block
            .text
            .rows()
            .all(|row| !row.contains("fixture check command"))
    }));
    let expanded = store
        .indexed_transcript_expansion(
            &exchange.session_id,
            &exchange.id,
            &width,
            &[FoldId(group)].into_iter().collect(),
        )?
        .context("missing expanded check summary")?;
    assert!(expanded.entry.block.iter().any(|block| {
        block
            .text
            .rows()
            .any(|row| row.contains("fixture check command"))
    }));
    let (saved_log, bytes) = store
        .saved_check_log(&run.id, 0, false)?
        .context("saved check log is unavailable")?;
    assert_eq!(bytes, u64::try_from(log.len())?);
    assert_eq!(std::fs::read(saved_log)?, log);
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("no indexed checks")?;
    assert_eq!(history[0].state, CheckState::Passed);
    assert_eq!(history[0].completed_at_ms, Some(50));
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    Ok(())
}

#[test]
fn automatic_check_collection_and_repair_keep_the_exchange_finalizing() -> Result<()> {
    use super::super::{
        exchange::PendingWork,
        exchange_summary,
        turn::{TurnFinish, TurnOwner},
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    EXCHANGE.begin_finalization(&transaction, 1, ExchangeOutcome::Complete)?;
    let check = CheckOwner {
        exchange: EXCHANGE,
        check_id: "automatic-run",
    };
    assert!(check.admit(&transaction, 2, "lint").is_err());
    check.admit_with_policy(&transaction, 2, "lint", true)?;
    check.start(&transaction, 3)?;
    check.collect(&transaction, 4, Some(1))?;
    assert!(
        EXCHANGE
            .close(
                &transaction,
                4,
                ExchangeOutcome::Complete,
                None,
                PendingWork::default()
            )
            .is_err()
    );
    assert_eq!(EXCHANGE.state(&transaction)?, ExchangeState::Finalizing);
    let artifact = result_artifact(&transaction)?;
    let finished = check.finish(&transaction, 5, finish_with_exit_code(1), artifact)?;
    transaction.commit()?;

    assert_eq!(EXCHANGE.state(&connection)?, ExchangeState::Finalizing);
    assert!(
        super::super::exchange::latest_local_close(&connection, EXCHANGE.session_id)?.is_none()
    );
    let transaction = connection.transaction()?;
    let repair = TurnOwner {
        session_id: EXCHANGE.session_id,
        exchange_id: EXCHANGE.exchange_id,
        turn_id: "1",
    };
    assert!(repair.request(&transaction, 6)? > finished);
    repair.finish(
        &transaction,
        7,
        &TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    EXCHANGE.close(
        &transaction,
        8,
        ExchangeOutcome::Complete,
        None,
        PendingWork::default(),
    )?;
    assert!(
        TurnOwner {
            turn_id: "2",
            ..repair
        }
        .request(&transaction, 9)
        .is_err()
    );
    transaction.commit()?;
    assert_eq!(EXCHANGE.state(&connection)?, ExchangeState::Complete);
    let summary =
        exchange_summary::read_one(&connection, EXCHANGE.session_id, EXCHANGE.exchange_id)?
            .context("settled repair exchange has no summary")?;
    assert_eq!(summary.exchange_outcome, ExchangeOutcome::Complete);
    Ok(())
}

#[test]
fn committed_run_keeps_its_exchange_and_retains_output_after_scratch_cleanup() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = crate::storage::objects::ObjectStore::open(directory.path())?;
    let output = directory.path().join("output");
    std::fs::write(&output, b"lint failed\n")?;
    let mut connection = fixture()?;
    let mut run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id": "run",
        "owner": {"kind": "exchange", "session_id": EXCHANGE.session_id, "exchange_id": EXCHANGE.exchange_id, "node_count": 0},
        "revision": 0, "shell": "system", "executable": null, "workspace": ".",
        "environment_digest": "test", "started_at_ms": 1, "completed_at_ms": null,
        "state": "running", "progress": crate::plan::execution::SemanticProgress::default(),
        "workspace_identity": null, "workspace_digest": {},
        "commands": [{
            "id": "lint", "command": "lint", "state": "running", "started_at_ms": 1,
            "completed_at_ms": null, "exit_code": null, "error": null,
            "output": output, "stdout": directory.path().join("stdout"),
            "stderr": directory.path().join("stderr"), "output_bytes": 12, "preview": ""
        }]
    }))?;
    let transaction = connection.transaction()?;
    runtime::write(&transaction, &objects, &run)?;
    transaction.commit()?;
    assert_eq!(outstanding(&connection, EXCHANGE)?.len(), 1);

    run.state = CheckState::Failed;
    run.completed_at_ms = Some(2);
    run.commands[0].state = CheckState::Failed;
    run.commands[0].completed_at_ms = Some(2);
    run.commands[0].exit_code = Some(1);
    let transaction = connection.transaction()?;
    runtime::write(&transaction, &objects, &run)?;
    transaction.rollback()?;
    assert_eq!(outstanding(&connection, EXCHANGE)?.len(), 1);
    assert_eq!(
        runtime::history(&connection, &objects, "root")?[0].state,
        CheckState::Running
    );

    let transaction = connection.transaction()?;
    runtime::write(&transaction, &objects, &run)?;
    runtime::write(&transaction, &objects, &run)?;
    transaction.commit()?;
    assert!(outstanding(&connection, EXCHANGE)?.is_empty());
    std::fs::remove_file(&output)?;
    assert!(runtime::history(&connection, &objects, "other")?.is_empty());
    let retained = runtime::history(&connection, &objects, "root")?;
    assert_eq!(retained[0].owner.exchange_id(), Some(EXCHANGE.exchange_id));
    assert_eq!(retained[0].state, CheckState::Failed);
    assert_eq!(
        std::fs::read(&retained[0].commands[0].output)?,
        b"lint failed\n"
    );
    Ok(())
}

#[test]
fn collection_blocks_settlement_until_result_evidence_commits() -> Result<()> {
    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    let check = CheckOwner {
        exchange: EXCHANGE,
        check_id: "run",
    };
    let admitted = check.admit(&transaction, 1, "lint")?;
    let started = check.start(&transaction, 2)?;
    let collected = check.collect(&transaction, 3, Some(1))?;
    assert_eq!(
        outstanding(&transaction, EXCHANGE)?,
        [CheckRecord {
            id: "run".into(),
            name: "lint".into(),
            state: CheckRunState::Collecting,
            admitted_at_ms: 1,
            result: None,
        }]
    );
    assert!(check.collect(&transaction, 4, Some(0)).is_err());
    let artifact = result_artifact(&transaction)?;
    assert!(
        check
            .finish(&transaction, 4, finish_with_exit_code(0), artifact)
            .is_err()
    );
    let finished = check.finish(&transaction, 5, finish_with_exit_code(1), artifact)?;
    assert!(outstanding(&transaction, EXCHANGE)?.is_empty());
    assert_eq!(
        check.finish(&transaction, 6, finish_with_exit_code(1), artifact)?,
        finished
    );
    assert_eq!(check.admit(&transaction, 7, "lint")?, admitted);
    assert_eq!(check.start(&transaction, 7)?, started);
    assert_eq!(check.collect(&transaction, 7, Some(1))?, collected);
    transaction.commit()?;

    assert_eq!(
        check.history(&connection)?,
        [
            CheckHistoryEntry {
                event_id: admitted,
                occurred_at_ms: 1,
                event: CheckEvent::Admitted {
                    name: "lint".into()
                }
            },
            CheckHistoryEntry {
                event_id: started,
                occurred_at_ms: 2,
                event: CheckEvent::Started
            },
            CheckHistoryEntry {
                event_id: collected,
                occurred_at_ms: 3,
                event: CheckEvent::Collecting { exit_code: Some(1) }
            },
            CheckHistoryEntry {
                event_id: finished,
                occurred_at_ms: 5,
                event: CheckEvent::Finished(finish_with_exit_code(1))
            },
        ]
    );
    let turn_attributions: i64 = connection.query_row(
        "SELECT count(*) FROM session_event WHERE item_id = 'run' AND turn_id IS NOT NULL",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(turn_attributions, 0);
    Ok(())
}

#[test]
fn retries_and_history_preserve_exchange_ownership_and_run_identity() -> Result<()> {
    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    let original = CheckOwner {
        exchange: EXCHANGE,
        check_id: "run-z",
    };
    let repeated_definition = CheckOwner {
        exchange: EXCHANGE,
        check_id: "run-a",
    };
    let other_exchange = ExchangeOwner {
        session_id: "other",
        exchange_id: "2",
    };
    let other = CheckOwner {
        exchange: other_exchange,
        ..original
    };
    let wrong_session = CheckOwner {
        exchange: ExchangeOwner {
            session_id: "other",
            ..EXCHANGE
        },
        ..original
    };

    assert!(original.start(&transaction, 0).is_err());
    original.admit(&transaction, 1, "lint")?;
    repeated_definition.admit(&transaction, 2, "lint")?;
    assert!(original.admit(&transaction, 3, "format").is_err());
    assert!(other.admit(&transaction, 3, "lint").is_err());
    assert!(other.start(&transaction, 3).is_err());
    assert!(wrong_session.current(&transaction)?.is_none());
    assert!(other.history(&transaction)?.is_empty());
    assert!(outstanding(&transaction, other_exchange)?.is_empty());
    assert_eq!(
        runs_in_order(&transaction, EXCHANGE)?
            .into_iter()
            .map(|run| run.id)
            .collect::<Vec<_>>(),
        ["run-z", "run-a"]
    );
    Ok(())
}

fn finish_with_exit_code(exit_code: i32) -> CheckFinish {
    CheckFinish {
        outcome: CheckState::Failed,
        exit_code: Some(exit_code),
        diagnostic: Some("lint failed".into()),
        facts: None,
        origin: CheckFinishOrigin::Collected,
    }
}

fn fixture() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    super::super::schema::initialize_current(&mut connection)?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('root', '/workspace', 'Root', 0, 'mock', '{}', 0, 0, 0),
                ('other', '/other', 'Other', 0, 'mock', '{}', 0, 0, 0);",
    )?;
    let transaction = connection.transaction()?;
    EXCHANGE.open(&transaction, 0, ExchangeState::Running)?;
    ExchangeOwner {
        session_id: "other",
        exchange_id: "2",
    }
    .open(&transaction, 0, ExchangeState::Running)?;
    transaction.commit()?;
    Ok(connection)
}

fn result_artifact(connection: &Connection) -> Result<ArtifactId> {
    Ok(connection.query_row(
        "INSERT INTO artifact (storage_kind, object_key, byte_length)
         VALUES ('object', 'result-fixture', 0) RETURNING id",
        [],
        |row| row.get(0),
    )?)
}
