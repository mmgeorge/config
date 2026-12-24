use forge_history::{
    Result,
    state_code::StateCode,
    turn::{InterruptionCause, TurnFinish, TurnKey, record},
};
use forge_provider_api::{TurnId, turn::TurnOutcome};

#[test]
fn turn_evidence_remains_on_its_original_exchange() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.'), (2, 'other', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);",
    )?;
    let turn = TurnKey {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let other = TurnKey {
        session_id: "other",
        exchange_id: "2",
        turn_id: "1",
    };
    let native_id = TurnId::new("native-turn")?;
    let finish = TurnFinish {
        outcome: TurnOutcome::Interrupted,
        checkpoint_id: None,
        elapsed_ms: Some(3),
        reported_duration_ms: None,
        cause: Some(InterruptionCause::OwnerLost),
    };
    assert!(record::start(&transaction, turn, 2, Some(&native_id), None).is_err());
    assert!(!record::settle(&transaction, turn, 2, None, &finish)?);
    transaction.execute(
        "INSERT INTO turn(id,exchange_id,provider,state,requested_at_ms) VALUES(1,1,'codex',0,2)",
        [],
    )?;
    assert!(record::start(&transaction, other, 3, Some(&native_id), None).is_err());
    record::start(&transaction, turn, 3, Some(&native_id), None)?;
    assert!(record::settle(&transaction, turn, 5, None, &finish)?);
    assert!(!record::settle(&transaction, turn, 6, None, &finish)?);
    assert!(!record::settle(&transaction, other, 6, None, &finish)?);
    transaction.commit()?;

    assert_eq!(
        record::retained_finish(&connection, turn)?,
        Some((5, finish))
    );
    let saved = connection.query_row(
        "SELECT state, native_turn_id, started_at_ms, finished_at_ms, observed_duration_ms
         FROM turn WHERE id = 1",
        [],
        |row| {
            Ok((
                row.get::<_, StateCode<record::Lifecycle>>(0)?.0,
                row.get::<_, String>(1)?,
                row.get::<_, i64>(2)?,
                row.get::<_, i64>(3)?,
                row.get::<_, i64>(4)?,
            ))
        },
    )?;
    assert_eq!(
        saved,
        (
            record::Lifecycle::Interrupted,
            "native-turn".to_owned(),
            3,
            5,
            3
        )
    );
    Ok(())
}

#[test]
fn unknown_turn_result_remains_terminal_when_reloaded() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('orchard', '/orchard', 'Orchard', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'orchard', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms) VALUES (1, 1, 'codex', 0, 2);",
    )?;
    let turn = TurnKey {
        session_id: "orchard",
        exchange_id: "1",
        turn_id: "1",
    };
    let finish = TurnFinish {
        outcome: TurnOutcome::Unknown,
        checkpoint_id: None,
        elapsed_ms: Some(3),
        reported_duration_ms: None,
        cause: None,
    };
    record::start(&transaction, turn, 3, Some(&TurnId::new("survey")?), None)?;
    assert!(record::settle(&transaction, turn, 6, None, &finish)?);
    transaction.commit()?;

    assert_eq!(
        record::retained_finish(&connection, turn)?,
        Some((6, finish))
    );
    Ok(())
}
