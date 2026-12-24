use forge_history::{Result, prompt::PromptId, steering::retain_row, turn::TurnKey};

#[test]
fn accepted_steering_writes_original_prompt_and_turn_without_selects() -> Result<()> {
    let mut connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'source', 1), (2, 'other', 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path) VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 3), (2, 1, 'mock', 0, 4);
         COMMIT;",
    )?;
    let scope = TurnKey {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let retry = TurnKey {
        turn_id: "2",
        ..scope
    };
    let prompt = PromptId::new(1)?;
    super::deny_selects(&connection)?;

    let transaction = connection.transaction()?;
    for (confirmed, at) in [(false, 4), (true, 5), (false, 6)] {
        retain_row(
            &transaction,
            scope,
            prompt,
            "input",
            Some("attempt"),
            confirmed,
            at,
        )?;
    }
    retain_row(&transaction, scope, prompt, "prelude", None, true, 6)?;
    retain_row(
        &transaction,
        scope,
        prompt,
        "prelude",
        Some("late-attempt"),
        false,
        7,
    )?;
    assert!(retain_row(&transaction, retry, prompt, "input", Some("later"), true, 7).is_err());
    assert!(
        retain_row(
            &transaction,
            scope,
            PromptId::new(2)?,
            "other",
            Some("other"),
            false,
            8
        )
        .is_err()
    );
    transaction.commit()?;

    super::allow_reads(&connection)?;
    let saved = connection.query_row(
        "SELECT turn_id, prompt_id, display_at_ms, submission_id FROM steer WHERE input_id = 'input'",
        [],
        |row| Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?, row.get::<_, i64>(2)?, row.get::<_, String>(3)?)),
    )?;
    assert_eq!(saved, (1, 1, 5, "attempt".into()));
    let prelude: (i64, String) = connection.query_row(
        "SELECT display_at_ms, submission_id FROM steer WHERE input_id = 'prelude'",
        [],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!(prelude, (6, "late-attempt".into()));
    Ok(())
}
