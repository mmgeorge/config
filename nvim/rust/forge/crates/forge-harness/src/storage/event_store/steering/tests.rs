use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use crate::provider::ThreadOwner;

use super::*;

#[test]
fn accepted_steering_writes_original_prompt_and_turn_without_selects() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    connection.execute_batch(include_str!("../schema_v114.sql"))?;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 1, 1),
                ('other', '/workspace', 'Other', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'source', 1), (2, 'other', 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind) VALUES (1, 'source', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 3), (2, 1, 'mock', 0, 4);",
    )?;
    let scope = InvocationScope {
        thread_id: ThreadOwner::root("source").into(),
        exchange_id: "1".into(),
        turn_id: forge_provider_api::TurnId::new("1")?,
    };
    let retry = InvocationScope {
        turn_id: forge_provider_api::TurnId::new("2")?,
        ..scope.clone()
    };
    let prompt = PromptId::new(1)?;
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let transaction = connection.transaction()?;
    retain_row(
        &transaction,
        &scope,
        prompt,
        "input",
        Some("attempt"),
        false,
        4,
    )?;
    retain_row(
        &transaction,
        &scope,
        prompt,
        "input",
        Some("attempt"),
        true,
        5,
    )?;
    retain_row(
        &transaction,
        &scope,
        prompt,
        "input",
        Some("attempt"),
        false,
        6,
    )?;
    retain_row(&transaction, &scope, prompt, "prelude", None, true, 6)?;
    retain_row(
        &transaction,
        &scope,
        prompt,
        "prelude",
        Some("late-attempt"),
        false,
        7,
    )?;
    assert!(
        retain_row(
            &transaction,
            &retry,
            prompt,
            "input",
            Some("later"),
            true,
            7
        )
        .is_err()
    );
    assert!(
        retain_row(
            &transaction,
            &scope,
            PromptId::new(2)?,
            "other",
            Some("other"),
            false,
            8
        )
        .is_err()
    );
    transaction.commit()?;

    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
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
