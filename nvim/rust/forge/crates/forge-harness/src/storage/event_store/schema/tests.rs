use super::*;
use crate::storage::{database::HistoryConnection, preferences, state};
use std::path::Path;

const VERSION: u32 = REVISION;

/// Open a populated historical fixture without running the current writer.
fn legacy_history(root: &Path) -> Result<Connection> {
    let lease = state::StateLease::open(root)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "construct revision 115 before opening the current store"
    )]
    let connection = Connection::open(state::database(root))?;
    connection.execute_batch(PREVIOUS_SCHEMA)?;
    connection.pragma_update(None, "application_id", APPLICATION_ID)?;
    connection.pragma_update(None, "user_version", PREVIOUS_REVISION)?;
    connection.execute_batch(
        "PRAGMA foreign_keys = ON;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('origin', 'work', 'Origin', 0, NULL, 'mock', '{}', 0, 1, 2),
                ('discussion', 'work', 'Discussion', 6, 'origin', 'mock', '{}', 0, 2, 3);
         INSERT INTO fork (session_id, state) VALUES ('discussion', 0);
         INSERT INTO thread VALUES ('discussion', 'status', 'work/base', '{}', 'opening');
         INSERT INTO plan (id, session_id, title, state, draft_revision)
         VALUES ('plan', 'origin', 'Saved plan', 0, 7);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms)
         VALUES (1, 'origin', 3, 1, 0, 5);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, input_tokens)
         VALUES (1, 1, 'mock', 2, 2, 4, 1234);
         INSERT INTO exchange_summary (exchange_id, thinking_has_detail, tool_count, tool_success_count,
             tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
             check_definition_count, check_definition_passed_count, check_case_count,
             check_case_passed_count, checklist_item_count, checklist_completed_count,
             checklist_superseded_count, timeline_has_notices, token_input_count)
         VALUES (1, 0, 3, 2, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1234);
         UPDATE session SET auto_compaction_attempt_turn_id = 1 WHERE id = 'origin';
         CREATE INDEX local_session_name ON session(name);
         CREATE INDEX local_turn_provider ON turn(provider);",
    )?;
    drop(lease);
    Ok(connection)
}

/// Application-owned rows and relationships that span the rebuilt tables.
type RetainedHistory = (String, String, i64, String, String, i64, i64, i64, i64);

/// Read application-owned rows and their relationships across the rebuilt tables.
fn retained_history(connection: &Connection) -> Result<RetainedHistory> {
    Ok(connection.query_row(
        "SELECT origin.name, child.id, child.created_at_ms, plan.id, thread.opening_input_id, fork.state,
                turn.input_tokens, saved.tool_count, origin.auto_compaction_attempt_turn_id
         FROM session AS child
         JOIN session AS origin ON origin.id = child.parent_id
         JOIN plan ON plan.session_id = origin.id
         JOIN thread ON thread.fork_session_id = child.id
         JOIN fork ON fork.session_id = child.id
         JOIN exchange ON exchange.session_id = origin.id
         JOIN turn ON turn.exchange_id = exchange.id
         JOIN exchange_summary AS saved ON saved.exchange_id = exchange.id
         WHERE child.id = 'discussion' AND plan.draft_revision = 7",
        [],
        |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
                row.get(5)?,
                row.get(6)?,
                row.get(7)?,
                row.get(8)?,
            ))
        },
    )?)
}

/// Preserve the history graph, reject compatibility downgrades, and add empty context columns.
#[test]
fn writable_startup_migrates_revision_115_in_place() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    preferences::host_set(root, "migration-fixture", &"preserved")?;
    let legacy = legacy_history(root)?;
    let before = retained_history(&legacy)?;
    let old_objects = schema_objects(&legacy)?;
    assert!(HistoryConnection::read_only(root).is_err());
    assert_eq!(database_identity(&legacy)?.1, i64::from(PREVIOUS_REVISION));
    drop(legacy);

    let current = HistoryConnection::open(root)?;
    assert_eq!(retained_history(&current)?, before);
    let new_objects = schema_objects(&current)?;
    assert_eq!(
        new_objects.keys().collect::<Vec<_>>(),
        old_objects.keys().collect::<Vec<_>>()
    );
    for (object, definition) in old_objects {
        if object.1 != "turn" && object.1 != "exchange_summary" {
            assert_eq!(new_objects.get(&object), Some(&definition), "{object:?}");
        }
    }
    assert_eq!(
        new_objects
            .keys()
            .filter(|(kind, _)| kind == "table")
            .count(),
        29
    );
    for table in ["turn", "exchange_summary"] {
        let context: (Option<i64>, Option<i64>, Option<i64>) = current.query_row(
            &format!("SELECT context_before, context_after, context_compacted FROM {table}"),
            [],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!(context, (None, None, None), "{table}");
    }
    drop(current);
    let current = HistoryConnection::read_only(root)?;
    assert!(validate(&current, PREVIOUS_REVISION).is_err());
    assert_eq!(database_identity(&current)?.1, i64::from(REVISION));
    assert_eq!(retained_history(&current)?, before);
    assert_eq!(
        preferences::host_get::<String>(root, "migration-fixture")?.as_deref(),
        Some("preserved")
    );
    let reopened = HistoryConnection::open(root)?;
    assert_eq!(schema_objects(&reopened)?, new_objects);
    Ok(())
}

/// Reject an upgrade while the old host owns the state version, without touching history.
#[test]
fn writable_startup_requires_an_idle_revision_115_lease() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let legacy = legacy_history(root)?;
    let owner = state::StateLease::open(root)?;
    let before = std::fs::read(state::database(root))?;
    let error = HistoryConnection::open(root)
        .err()
        .context("migration acquired a live history lease")?;
    assert!(
        error.to_string().contains("Close that host and retry"),
        "{error:#}"
    );
    assert!(
        !error.to_string().contains("ForgeHistoryClear"),
        "{error:#}"
    );
    assert_eq!(std::fs::read(state::database(root))?, before);
    assert_eq!(database_identity(&legacy)?.1, i64::from(PREVIOUS_REVISION));
    drop(legacy);
    drop(owner);
    HistoryConnection::open(root)?;
    Ok(())
}

/// Roll back the rebuild if post-copy foreign-key validation rejects retained rows.
#[test]
fn failed_migration_keeps_revision_schema_and_content() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let legacy = legacy_history(root)?;
    legacy.execute_batch(
        "PRAGMA foreign_keys = OFF;
        INSERT INTO thread VALUES ('missing', 'status', 'other', '{}', 'orphan');",
    )?;
    let before = std::fs::read(state::database(root))?;
    let rows = retained_history(&legacy)?;
    drop(legacy);

    let error = HistoryConnection::open(root)
        .err()
        .context("invalid foreign key survived migration")?;
    let message = crate::storage::error_message(&error.into());
    assert!(
        message.starts_with("Forge history migration failed (115 to 116): foreign key violation"),
        "{message}"
    );
    assert!(message.contains("No history was cleared."), "{message}");
    assert_eq!(std::fs::read(state::database(root))?, before);
    let legacy = crate::storage::test::raw_connection(root)?;
    validate(&legacy, PREVIOUS_REVISION)?;
    assert_eq!(retained_history(&legacy)?, rows);
    Ok(())
}

/// Reject structural mismatches even when the previous revision marker is recognized.
#[test]
fn writable_startup_validates_the_exact_migration_input() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let legacy = legacy_history(root)?;
    legacy.execute_batch("DROP INDEX session_parent")?;
    let before = schema_objects(&legacy)?;
    drop(legacy);
    let error = HistoryConnection::open(root)
        .err()
        .context("malformed history was migrated")?;
    assert!(
        error.to_string().contains("Required index session_parent"),
        "{error:#}"
    );
    let legacy = crate::storage::test::raw_connection(root)?;
    assert_eq!(database_identity(&legacy)?.1, i64::from(PREVIOUS_REVISION));
    assert_eq!(schema_objects(&legacy)?, before);
    Ok(())
}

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
    for existing_version in [PREVIOUS_REVISION - 1, VERSION + 1] {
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
    for (statement, table) in [
        ("DROP TABLE thread", "thread"),
        ("DROP TABLE pending_messages", "pending_messages"),
        (
            "DROP TABLE pending_messages;
             CREATE TABLE pending_messages (id TEXT PRIMARY KEY, payload TEXT)",
            "pending_messages",
        ),
        ("ALTER TABLE subagent DROP COLUMN instructions", "subagent"),
        ("ALTER TABLE exchange DROP COLUMN close_cause", "exchange"),
        ("ALTER TABLE turn DROP COLUMN provider_boundary_id", "turn"),
        (
            "ALTER TABLE turn DROP COLUMN estimated_model_active_ms",
            "turn",
        ),
        (
            "ALTER TABLE turn DROP COLUMN native_model_active_ms",
            "turn",
        ),
        (
            "ALTER TABLE turn DROP COLUMN requested_service_tier",
            "turn",
        ),
        (
            "ALTER TABLE exchange_summary DROP COLUMN estimated_model_active_ms",
            "exchange_summary",
        ),
        (
            "ALTER TABLE exchange_summary DROP COLUMN native_model_active_ms",
            "exchange_summary",
        ),
        ("ALTER TABLE turn DROP COLUMN context_compacted", "turn"),
        (
            "ALTER TABLE exchange_summary DROP COLUMN context_after",
            "exchange_summary",
        ),
    ] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
        connection.execute_batch(statement)?;
        let expected = schema_objects(&connection)?;
        assert_rejects_both_open_modes(root, &format!("Required table {table}"))?;
        let version: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
        assert_eq!(version, VERSION, "{statement}");
        assert_eq!(schema_objects(&connection)?, expected, "{statement}");
    }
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
    marker.pragma_update(None, "user_version", older_version)?;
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
    assert_eq!(state::database(root), root.join("state/v114/state.sqlite3"));
    let version: u32 = current.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(version, VERSION);
    let session_count: i64 =
        current.query_row("SELECT count(*) FROM session", [], |row| row.get(0))?;
    assert_eq!(session_count, 0);
    let report = state::clear(root)?;
    assert!(
        report
            .retained
            .iter()
            .any(|failure| failure.path == older_directory)
    );
    assert_eq!(std::fs::read(&older_database)?, older_contents);
    assert_eq!(std::fs::read_to_string(&older_plan)?, "Retained plan");

    drop(older);
    let report = state::clear(root)?;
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
            "checklist",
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

fn history_database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    initialize_current(&mut connection)?;
    Ok(connection)
}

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
