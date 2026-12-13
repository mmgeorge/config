use super::record::{SavedCheck as CheckRecord, outstanding, runs_in_order};
use super::*;

const EXCHANGE: ExchangeOwner<'static> = ExchangeOwner {
    session_id: "root",
    exchange_id: "1",
};

#[test]
fn committed_run_keeps_its_exchange_and_structured_result_without_raw_output() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = crate::objects::open(directory.path())?;
    let output = directory.path().join("output");
    std::fs::write(&output, b"lint failed\n")?;
    let mut connection = fixture()?;
    let mut run: forge_exchange::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id": "run",
        "owner": {"kind": "exchange", "session_id": EXCHANGE.session_id, "exchange_id": EXCHANGE.exchange_id, "node_count": 0},
        "revision": 0, "shell": "system", "executable": null, "workspace": ".",
        "environment_digest": "test", "started_at_ms": 1, "completed_at_ms": null,
        "state": "running", "progress": forge_plan::SemanticProgress::default(),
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
    let connection = crate::tests::history_database()?;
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
