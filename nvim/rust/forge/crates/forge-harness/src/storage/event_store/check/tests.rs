use super::record::{SavedCheck as CheckRecord, outstanding, runs_in_order};
use super::*;
use anyhow::Context;

const EXCHANGE: ExchangeOwner<'static> = ExchangeOwner {
    session_id: "root",
    exchange_id: "1",
};

#[test]
fn recovered_check_setup_can_carry_into_a_new_exchange() -> Result<()> {
    use crate::{checks::CheckSetupState, session::SessionStore};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    let mut exchange = crate::storage::test::running_exchange("check-setup");
    store.save_session(&crate::storage::test::session(&exchange.session_id, "."))?;
    exchange.check_setup = Some(CheckSetupState::Discovery);
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("fixture exchange")?
            .check_setup,
        Some(CheckSetupState::Discovery),
    );

    exchange.check_setup = Some(CheckSetupState::Reviewed);
    let transaction = store.connection.transaction()?;
    crate::storage::SqliteStore::write_event_check_setup(&transaction, &exchange)?;
    transaction.commit()?;
    store.lock_session(&exchange.session_id, "replacement")?;
    store.interrupt_detached_execution(&exchange.session_id)?;
    let state = store.current_exchange_state(&exchange.session_id)?;
    assert_eq!(
        state.follow_up_check_setup(),
        Some((CheckSetupState::Reviewed, exchange.created_at_ms))
    );
    assert!(
        store
            .load_exchange(&exchange.id)?
            .context("recovered exchange")?
            .is_finished()
    );
    Ok(())
}

#[test]
fn live_check_lifecycle_and_result_commit_without_selects() -> Result<()> {
    use crate::session::SessionStore;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    use serde_json::json;

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let mut run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"collected-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"pending", "workspace_digest":{},
        "commands":[{"id":"lint", "command":"lint", "selected":true, "state":"pending", "output_bytes":0}], "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    store.connection.flush_prepared_statement_cache();
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    store.admit_live_check(&run, Some(b"admitted tool"))?;
    run.state = CheckState::Running;
    store.start_live_check(&run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(
                context.action,
                AuthAction::Select
                    | AuthAction::Insert {
                        table_name: "pending_messages"
                    }
            ) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    assert!(store.save_live_check_finding(0, &finding, true).is_err());
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    let early = store
        .save_live_check_finding(0, &finding, true)?
        .context("missing early failure")?;
    assert_eq!(early.id, format!("check-result:{}:failure:0", run.id));
    finding.completed_at_ms = Some(50);
    let pending = store.finish_live_check(&finding, true)?;
    assert_eq!(pending.len(), 1);
    store
        .connection
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("missing check history")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(store.execution_checks(&exchange.session_id, 30)?[0].id, run.id);
    assert!(store.execution_checks(&exchange.session_id, 31)?.is_empty());
    assert_eq!(
        crate::storage::pending_messages::load_for_recipient(
            &store.connection,
            &exchange.session_id
        )?,
        std::iter::once(early).chain(pending).collect::<Vec<_>>()
    );
    Ok(())
}

#[test]
fn stop_cancels_the_owed_result_and_preserves_collected_evidence() -> Result<()> {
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
    let pending = store
        .event_check_write(&run, Some(&receipt))?
        .context("pending check")?;
    let result_ids: Vec<_> = pending.into_iter().map(|message| message.id).collect();
    assert_eq!(result_ids.len(), 1);
    exchange.cancellation_requested = true;
    exchange.commit_stop(60, |stopped, edits| {
        store.save_event_stopped_exchange(stopped, edits, &result_ids, false)
    })?;
    assert!(
        crate::storage::pending_messages::load_for_recipient(
            &store.connection,
            &exchange.session_id
        )?
        .is_empty()
    );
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
    let log = b"fixture check output\n";
    let mut run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id":"retired-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"running", "workspace_digest":{},
        "commands":[{"id":"command", "command":"fixture check command", "state":"running",
            "selected":true, "started_at_ms":30, "stdout":"unused.stdout", "stderr":"unused.stderr",
            "output_bytes":log.len(), "preview":""}],
        "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    run.commands[0].live_output = crate::checks::LiveCheckOutput::new();
    run.commands[0].live_output.stdout(log, true);
    assert!(store.event_check_write(&run, None)?.is_some());

    exchange.cancellation_requested = true;
    exchange.commit_stop(40, |stopped, edits| {
        store.save_event_stopped_exchange(stopped, edits, &[], false)
    })?;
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
    assert!(store.event_check_write(&run, None)?.is_some());
    assert!(store.event_check_write(&run, None)?.is_some());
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
    let folds = [FoldId(group)].into_iter().collect();
    let expanded = store
        .indexed_transcript_expansion(&exchange.session_id, &exchange.id, &width, &folds)?
        .context("missing expanded check summary")?;
    assert!(expanded.entry.block.iter().any(|block| {
        block
            .text
            .rows()
            .any(|row| row.contains("fixture check command"))
    }));
    let read_log = |entry: &crate::buffer::projection::ProjectedEntry| -> Result<Vec<String>> {
        let mut log = entry
            .tool
            .values()
            .next()
            .context("saved check log row missing")?
            .complete_snapshot();
        log.expand();
        Ok(log
            .next_batch(10, 100)?
            .context("check log contains no rows")?
            .row)
    };
    assert_eq!(
        read_log(&expanded)?,
        ["Raw output is available only from the live run."]
    );

    let run = std::sync::Arc::new(run);
    let live = crate::checks::ResidentCheckRuns::default();
    live.remember(&run);
    let expanded = store
        .indexed_transcript_expansion_with_checks(
            &exchange.session_id,
            &exchange.id,
            &width,
            &folds,
            crate::buffer::projection::HeadingDisplay::default(),
            Some(&live),
        )?
        .context("missing expanded resident check summary")?;
    assert_eq!(read_log(&expanded)?, ["fixture check output"]);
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
fn committed_run_keeps_its_exchange_and_structured_result_without_raw_output() -> Result<()> {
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
    assert_eq!(retained[0].commands[0].exit_code, Some(1));
    assert_eq!(retained[0].commands[0].output_bytes, 12);
    assert!(
        retained[0].commands[0]
            .live_output
            .display(|_, _| ())
            .is_none()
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
    check.admit(&transaction, 1, "lint")?;
    check.start(&transaction, 2)?;
    check.collect(&transaction, 3, Some(1))?;
    assert_eq!(
        outstanding(&transaction, EXCHANGE)?,
        [CheckRecord {
            id: "run".into(),
            name: "lint".into(),
            state: CheckRunState::Collecting,
            admitted_at_ms: 1,
            started_at_ms: Some(2),
            collected_at_ms: Some(3),
            exit_code: Some(1),
            result: None,
        }]
    );
    assert!(check.collect(&transaction, 4, Some(0)).is_err());
    let artifact = result_artifact(&transaction)?;
    assert!(
        check
            .finish(&transaction, 4, CheckState::Failed, Some(0), None, artifact)
            .is_err()
    );
    check.finish(&transaction, 5, CheckState::Failed, Some(1), None, artifact)?;
    assert!(outstanding(&transaction, EXCHANGE)?.is_empty());
    check.finish(&transaction, 6, CheckState::Failed, Some(1), None, artifact)?;
    check.admit(&transaction, 7, "lint")?;
    check.start(&transaction, 7)?;
    check.collect(&transaction, 7, Some(1))?;
    transaction.commit()?;

    assert_eq!(
        check.current(&connection)?,
        Some(CheckRecord {
            id: "run".into(),
            name: "lint".into(),
            state: CheckRunState::Command(CheckState::Failed),
            admitted_at_ms: 1,
            started_at_ms: Some(2),
            collected_at_ms: Some(3),
            exit_code: Some(1),
            result: Some(record::FinishedCheck {
                finished_at_ms: 5,
                artifact_id: artifact
            }),
        })
    );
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
    assert!(other.current(&transaction)?.is_none());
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

fn fixture() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    super::super::schema::initialize_current(&mut connection)?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('root', '/workspace', 'Root', 0, 'mock', '{}', 0, 0, 0),
                ('other', '/other', 'Other', 0, 'mock', '{}', 0, 0, 0);",
    )?;
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'root', 1, 0, 0), (2, 'other', 1, 0, 0);",
    )?;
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
