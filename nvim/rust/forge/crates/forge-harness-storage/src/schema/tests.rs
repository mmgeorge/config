use super::*;
use crate::tests::history_database;
use crate::{database::HistoryConnection, preferences, state};
use std::path::Path;

const VERSION: u32 = REVISION;

#[test]
fn detached_and_explicit_reads_seek_by_entity_owner() -> Result<()> {
    let connection = history_database()?;
    for (query, index) in [
        (
            "SELECT id FROM exchange WHERE session_id = 'source' AND state IN (0, 1)",
            "exchange_session_state",
        ),
        (
            "SELECT id FROM exchange WHERE assigning_exchange_id = 5 AND state = 1
             ORDER BY opened_at_ms, id",
            "exchange_assigning",
        ),
        (
            "SELECT id FROM turn WHERE exchange_id = 1 AND state = 1 ORDER BY id",
            "turn_exchange_state",
        ),
        (
            "SELECT id FROM tool_call WHERE exchange_id = 1 AND outcome IS NULL ORDER BY id",
            "tool_call_exchange_outcome",
        ),
        (
            "SELECT id FROM tool_call WHERE session_id = 'source' AND background = 1 AND outcome IS NULL",
            "tool_call_background_owner",
        ),
        (
            "SELECT id FROM question WHERE exchange_id = 1 AND state = 0 ORDER BY id",
            "question_exchange_state",
        ),
        (
            "SELECT id, recipient_session_id, payload FROM pending_messages
             WHERE recipient_session_id = 'source' ORDER BY rowid",
            "pending_messages_recipient",
        ),
        (
            "SELECT command_id FROM command_receipt
             WHERE session_id = 'source' AND state = 'committed' AND acceptance_key = 'accepted'",
            "command_receipt_committed_acceptance",
        ),
        (
            "SELECT id FROM plan_execution WHERE plan_id = 'plan' ORDER BY created_at_ms, id",
            "plan_execution_plan_created",
        ),
        (
            "SELECT fork_session_id FROM thread
             WHERE source_kind = 'status' AND source_scope = 'worktree-and-base'",
            "thread_source",
        ),
    ] {
        assert_indexed(&connection, query, index)?;
    }
    Ok(())
}

#[test]
fn older_and_newer_databases_keep_their_version() -> Result<()> {
    for existing_version in [VERSION - 1, VERSION + 1] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
        connection.pragma_update(None, "user_version", existing_version)?;
        let expected = schema_objects(&connection)?;
        let message = format!("schema version {existing_version} is incompatible");
        assert_rejects_both_open_modes(root, &message)?;
        let version: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
        assert_eq!(version, existing_version);
        assert_eq!(schema_objects(&connection)?, expected);
    }
    Ok(())
}

#[test]
fn matching_version_rejects_missing_or_incompatible_tables_on_both_open_modes() -> Result<()> {
    reject_invalid_table("DROP TABLE thread", "thread")
}

#[test]
fn matching_version_rejects_pending_messages() -> Result<()> {
    reject_invalid_table("DROP TABLE pending_messages", "pending_messages")
}

#[test]
fn matching_version_rejects_malformed_pending_messages() -> Result<()> {
    reject_invalid_table(
        "DROP TABLE pending_messages;
             CREATE TABLE pending_messages (id TEXT PRIMARY KEY, payload TEXT)",
        "pending_messages",
    )
}

#[test]
fn matching_version_rejects_subagent_without_instructions() -> Result<()> {
    reject_invalid_table("ALTER TABLE subagent DROP COLUMN instructions", "subagent")
}

#[test]
fn matching_version_rejects_exchange_without_close_cause() -> Result<()> {
    reject_invalid_table("ALTER TABLE exchange DROP COLUMN close_cause", "exchange")
}

#[test]
fn matching_version_rejects_turn_without_provider_boundary_id() -> Result<()> {
    reject_invalid_table("ALTER TABLE turn DROP COLUMN provider_boundary_id", "turn")
}

#[test]
fn matching_version_rejects_turn_without_estimated_model_active_ms() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE turn DROP COLUMN estimated_model_active_ms",
        "turn",
    )
}

#[test]
fn matching_version_rejects_turn_without_native_model_active_ms() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE turn DROP COLUMN native_model_active_ms",
        "turn",
    )
}

#[test]
fn matching_version_rejects_turn_without_requested_service_tier() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE turn DROP COLUMN requested_service_tier",
        "turn",
    )
}

#[test]
fn matching_version_rejects_exchange_summary_without_estimated_model_active_ms() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE exchange_summary DROP COLUMN estimated_model_active_ms",
        "exchange_summary",
    )
}

#[test]
fn matching_version_rejects_exchange_summary_without_native_model_active_ms() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE exchange_summary DROP COLUMN native_model_active_ms",
        "exchange_summary",
    )
}

#[test]
fn matching_version_rejects_turn_without_context_compacted() -> Result<()> {
    reject_invalid_table("ALTER TABLE turn DROP COLUMN context_compacted", "turn")
}

#[test]
fn matching_version_rejects_exchange_summary_without_context_after() -> Result<()> {
    reject_invalid_table(
        "ALTER TABLE exchange_summary DROP COLUMN context_after",
        "exchange_summary",
    )
}

fn reject_invalid_table(statement: &str, table: &str) -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
    connection.execute_batch(statement)?;
    let expected = schema_objects(&connection)?;
    assert_rejects_both_open_modes(root, &format!("Required table {table}"))?;
    let version: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(version, VERSION, "{statement}");
    assert_eq!(schema_objects(&connection)?, expected, "{statement}");
    Ok(())
}

#[test]
fn matching_version_rejects_a_missing_index_on_both_open_modes() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
    connection.execute_batch("DROP INDEX pending_messages_recipient")?;
    assert_rejects_both_open_modes(root, "Required index pending_messages_recipient")
}

#[test]
fn fresh_history_coexists_with_an_older_owner_and_preserves_settings() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let older_version = state::VERSION - 1;
    let older = state::StateLease::open_version(root, older_version)?;
    let older_directory = state::version_directory(root, older_version);
    let older_database = older_directory.join("state.sqlite3");
    #[expect(
        clippy::disallowed_methods,
        reason = "create a retired history fixture without the retired store implementation"
    )]
    let marker = Connection::open(&older_database)?;
    marker.pragma_update(None, "application_id", APPLICATION_ID)?;
    marker.pragma_update(None, "user_version", REVISION - 1)?;
    marker.execute_batch(
        "CREATE TABLE session (id TEXT PRIMARY KEY);
         INSERT INTO session VALUES ('retired-session');",
    )?;
    drop(marker);
    let older_contents = std::fs::read(&older_database)?;
    let older_plan = older_directory.join("plan-workspaces/retired-session/draft/docs");
    std::fs::create_dir_all(&older_plan)?;
    let older_plan = older_plan.join("overview.md");
    std::fs::write(&older_plan, "Retained plan")?;
    preferences::host_set(root, "shared-setting", &"retained")?;

    let current = HistoryConnection::open_attaching(root, preferences::attach)?;
    assert_eq!(state::database(root), root.join("state/v116/state.sqlite3"));
    let version: u32 = current.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(version, VERSION);
    let session_count: i64 =
        current.query_row("SELECT count(*) FROM session", [], |row| row.get(0))?;
    assert_eq!(session_count, 0);
    let report = state::clear(root, crate::tests::JOURNALS, |_| Ok(()))?;
    assert!(
        report
            .retained
            .iter()
            .any(|failure| failure.path == older_directory)
    );
    assert_eq!(std::fs::read(&older_database)?, older_contents);
    assert_eq!(std::fs::read_to_string(&older_plan)?, "Retained plan");

    drop(older);
    let report = state::clear(root, crate::tests::JOURNALS, |_| Ok(()))?;
    assert!(report.removed.contains(&older_directory));
    assert!(!older_directory.exists());
    assert!(state::database(root).is_file());
    assert!(root.join("settings.db").is_file());
    let settings_tables: i64 = current.query_row(
        "SELECT count(*) FROM preferences.sqlite_schema
         WHERE type = 'table' AND name NOT GLOB 'sqlite_*'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(settings_tables, 9);
    let shared: String = current.query_row(
        "SELECT payload FROM preferences.host_preference WHERE name = 'shared-setting'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(shared, "\"retained\"");
    Ok(())
}

#[test]
#[expect(
    clippy::disallowed_methods,
    reason = "verify schema admission for disposable read-only handles"
)]
fn current_schema_declares_exactly_the_entity_history_tables() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let writer = HistoryConnection::open_attaching(root, preferences::attach)?;
    drop(writer);
    let connection = HistoryConnection::read_only(root)?;
    let tables = connection
        .prepare(
            "SELECT name FROM main.sqlite_schema WHERE type = 'table' AND name NOT GLOB 'sqlite_*'
             ORDER BY name",
        )?
        .query_map([], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(
        tables,
        [
            "artifact",
            "artifact_reference",
            "attachment",
            "check",
            "checkpoint",
            "command_receipt",
            "compaction",
            "exchange",
            "exchange_summary",
            "exchange_text",
            "fork",
            "instruction_read",
            "notice",
            "pending_messages",
            "plan",
            "plan_execution",
            "prompt",
            "question",
            "question_message",
            "question_operation",
            "question_option",
            "session",
            "skill_read",
            "steer",
            "subagent",
            "thread",
            "tool_call",
            "turn",
        ],
    );

    let retired_columns: Vec<(String, String)> = connection
        .prepare(
            "SELECT history.name, field.name FROM main.sqlite_schema AS history
             JOIN pragma_table_info(history.name) AS field WHERE history.type = 'table'
               AND field.name IN ('timeline_snapshot_artifact_id', 'opening_source_event_id',
                                  'source_event_id', 'source_relative_position',
                                  'introduction_event_id', 'response_source_event_id')",
        )?
        .query_map([], |row| Ok((row.get(0)?, row.get(1)?)))?
        .collect::<rusqlite::Result<_>>()?;
    assert!(retired_columns.is_empty(), "{retired_columns:?}");
    Ok(())
}

#[test]
fn entity_rows_enforce_ownership_and_accept_future_enum_codes() -> Result<()> {
    let connection = history_database()?;
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', 256, 'mock', '{}', 0, 0, 0),
                  ('another', '/workspace', 'Another owner', 0, 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 0, 0, 0), (2, 'another', 0, 1, 0), (3, 'source', 0, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 0);",
    )?;
    let stored_code: i64 = connection.query_row(
        "SELECT session_type FROM session WHERE id = 'source'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(stored_code, 256);
    for statement in [
        "UPDATE session SET session_type = -1",
        "UPDATE session SET session_type = 1.5",
        "UPDATE session SET session_type = 4",
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
         VALUES ('source', 0, 0, 3)",
        "INSERT INTO notice (session_id, exchange_id, turn_id, display_at_ms, kind, heading)
         VALUES ('source', 3, 1, 0, 1, 'wrong exchange for turn')",
        "INSERT INTO notice (session_id, exchange_id, display_at_ms, kind, heading)
         VALUES ('source', 2, 0, 1, 'wrong session for exchange')",
        "INSERT INTO notice (session_id, turn_id, display_at_ms, kind, heading)
         VALUES ('source', 1, 0, 1, 'missing exchange')",
        "INSERT INTO pending_messages VALUES ('pending', 'missing', X'12')",
    ] {
        let error = connection.execute_batch(statement).unwrap_err();
        assert_eq!(
            error.sqlite_error_code(),
            Some(rusqlite::ErrorCode::ConstraintViolation),
            "{statement}"
        );
    }
    Ok(())
}

#[test]
fn prompt_ids_increase_after_deletion_and_cascade_attachments() -> Result<()> {
    let connection = history_database()?;
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 0, 0);
         INSERT INTO prompt (session_id, recall_eligible) VALUES ('source', 1);",
    )?;
    let first_prompt = connection.last_insert_rowid();
    connection.execute(
        "INSERT INTO attachment (prompt_id, ordinal, path) VALUES (?1, 0, '/workspace/file')",
        [first_prompt],
    )?;
    connection.execute_batch(
        "DELETE FROM prompt;
         INSERT INTO prompt (session_id, recall_eligible) VALUES ('source', 0);",
    )?;
    let second_prompt = connection.last_insert_rowid();
    let attachments: i64 =
        connection.query_row("SELECT count(*) FROM attachment", [], |row| row.get(0))?;
    assert!(second_prompt > first_prompt);
    assert_eq!(attachments, 0);
    Ok(())
}

#[test]
fn saved_display_rows_and_prompt_recall_use_index_order() -> Result<()> {
    let connection = history_database()?;
    for (query, index) in [
        (
            "SELECT id FROM exchange WHERE session_id = 'source' AND (opened_at_ms, id) < (50, 6)
             ORDER BY opened_at_ms DESC, id DESC LIMIT 20",
            "exchange_session_opening",
        ),
        (
            "SELECT item_id, title FROM tool_call WHERE exchange_id = 1
             ORDER BY display_at_ms, id",
            "tool_call_exchange_position",
        ),
        (
            "SELECT heading FROM notice WHERE session_id = 'source'
             AND exchange_id IS NULL AND retired_at_ms IS NULL
             ORDER BY display_at_ms, id",
            "notice_session_position",
        ),
        (
            "SELECT id FROM prompt WHERE recall_eligible = 1 AND id < 50 ORDER BY id DESC LIMIT 20",
            "prompt_recall",
        ),
    ] {
        assert_indexed(&connection, query, index)?;
    }
    Ok(())
}

#[expect(
    clippy::disallowed_methods,
    reason = "verify schema admission for disposable read-only handles"
)]
fn assert_rejects_both_open_modes(root: &Path, message: &str) -> Result<()> {
    for open in [
        HistoryConnection::open_attaching(root, preferences::attach),
        HistoryConnection::read_only(root),
    ] {
        let error = open.err().context("incompatible history was admitted")?;
        assert!(error.to_string().contains(message), "{error}");
    }
    Ok(())
}

fn assert_indexed(connection: &Connection, query: &str, index: &str) -> Result<()> {
    let mut statement = connection.prepare(&format!("EXPLAIN QUERY PLAN {query}"))?;
    let steps = statement
        .query_map([], |row| row.get::<_, String>(3))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert!(
        steps.iter().any(|step| step.contains(index)),
        "expected {index}, got {steps:?}"
    );
    assert!(
        steps.iter().all(|step| !step.contains("USE TEMP B-TREE")),
        "unexpected sort for {index}: {steps:?}",
    );
    Ok(())
}
