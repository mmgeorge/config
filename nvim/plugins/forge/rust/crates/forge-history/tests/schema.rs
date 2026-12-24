use forge_checks::CheckState;
use forge_exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use forge_history::{
    Context, Result,
    check::CheckRunState,
    database::HistoryConnection,
    preferences,
    schema::REVISION,
    state,
    state_code::{StateCode, StoredState, UnknownStateCodeError},
};
use forge_plan::PlanState;
use forge_provider_api::ServiceTier;
use rusqlite::{Connection, params};
use std::path::Path;

#[expect(
    clippy::disallowed_methods,
    reason = "test the public admission boundary on a disposable history database"
)]
fn open(root: &Path) -> Result<HistoryConnection> {
    Ok(HistoryConnection::open(root)?)
}

fn markers(connection: &HistoryConnection) -> Result<(u32, u32)> {
    Ok((
        connection.pragma_query_value(None, "user_version", |row| row.get(0))?,
        connection.pragma_query_value(None, "schema_version", |row| row.get(0))?,
    ))
}

#[test]
fn current_build_rejects_a_retired_schema_in_its_state_directory() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let current = open(root)?;
    current.pragma_update(None, "user_version", 121)?;
    drop(current);

    let database_path = state::database(root);
    let before = std::fs::read(&database_path)?;
    assert_rejects_both_open_modes(root, "schema version")?;
    assert_eq!(std::fs::read(&database_path)?, before);
    Ok(())
}

#[test]
fn agent_line_count_migration_preserves_saved_rows() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    drop(revision_122(root)?);
    let error = HistoryConnection::read_only(root)
        .err()
        .context("read-only history admitted a legacy schema")?;
    assert!(error.to_string().contains("schema version 122"), "{error}");
    let _startup = open(root)?;
    let migrated = HistoryConnection::read_only(root)?;
    let agent = migrated.query_row(
        "SELECT id, file_changed_count, file_added_line_count, file_deleted_line_count FROM agent",
        [],
        |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, u64>(1)?,
                row.get::<_, Option<u64>>(2)?,
                row.get::<_, Option<u64>>(3)?,
            ))
        },
    )?;
    assert_eq!(agent, ("seed-sort".to_owned(), 2, None, None));
    assert_eq!(markers(&migrated)?.0, 123);
    Ok(())
}

#[test]
fn agent_line_count_migration_requires_an_idle_state_version() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let legacy = revision_122(root)?;
    let lease = state::StateLease::open(root)?;
    let error = open(root)
        .err()
        .context("migration admitted an active state version")?;
    assert!(
        error.to_string().contains("holds the state lease"),
        "{error}"
    );
    assert_legacy_agent_schema(&legacy)?;
    drop(lease);
    drop(legacy);
    assert_eq!(markers(&open(root)?)?.0, 123);
    Ok(())
}

#[test]
fn agent_line_count_migration_rolls_back_for_invalid_foreign_keys() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let legacy = revision_122(root)?;
    legacy.execute("UPDATE agent SET origin_turn_id = 99", [])?;
    drop(legacy);
    let error = open(root)
        .err()
        .context("migration preserved invalid ownership")?;
    assert!(
        error
            .to_string()
            .contains("foreign key violation from agent to turn"),
        "{error}"
    );
    #[expect(
        clippy::disallowed_methods,
        reason = "observe rollback in the disposable database"
    )]
    let unchanged = Connection::open(state::database(root))?;
    assert_legacy_agent_schema(&unchanged)
}

fn assert_legacy_agent_schema(connection: &Connection) -> Result<()> {
    let revision: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(revision, 122);
    let columns: u32 = connection.query_row(
        "SELECT count(*) FROM pragma_table_info('agent')
         WHERE name IN ('file_added_line_count', 'file_deleted_line_count')",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(columns, 0);
    Ok(())
}

#[expect(
    clippy::disallowed_methods,
    reason = "seed a disposable revision-122 database"
)]
fn revision_122(root: &Path) -> Result<Connection> {
    let _lease = state::StateLease::open(root)?;
    let connection = Connection::open(state::database(root))?;
    let schema = include_str!("../src/schema.sql").replace(
        ", file_added_line_count INTEGER, file_deleted_line_count INTEGER",
        "",
    );
    connection.execute_batch(&schema)?;
    connection.execute_batch(
        "PRAGMA application_id = 1179603527;
         PRAGMA user_version = 122;
         PRAGMA journal_mode = WAL;
         PRAGMA foreign_keys = OFF;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('garden', '.', 'Garden', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'garden', 0, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 1);
         INSERT INTO agent (exchange_id, id, origin_turn_id, invocation_key, native_id,
                            identity_json, state, started_at_ms, file_changed_count)
         VALUES (1, 'seed-sort', 1, 'garden-sort', 'a', '{}', 'completed', 2, 2);",
    )?;
    Ok(connection)
}

#[test]
fn exchange_and_summary_require_each_other_at_commit() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 0, 1, 0, '.')",
        [],
    )?;
    assert!(transaction.commit().is_err());
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 0, 1, 0, '.')",
        [],
    )?;
    transaction.execute("INSERT INTO exchange_summary (exchange_id) VALUES (1)", [])?;
    assert!(
        transaction
            .execute("INSERT INTO exchange_summary (exchange_id) VALUES (1)", [])
            .is_err()
    );
    transaction.commit()?;

    let transaction = connection.transaction()?;
    transaction.execute("DELETE FROM exchange_summary WHERE exchange_id = 1", [])?;
    assert!(transaction.commit().is_err());
    Ok(())
}

#[test]
fn current_build_rejects_newer_schema_without_rewriting_it() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let current = open(root)?;
    current.pragma_update(None, "user_version", REVISION + 1)?;
    drop(current);

    let database_path = state::database(root);
    let before = std::fs::read(&database_path)?;
    let error = open(root)
        .err()
        .context("newer history schema was admitted by an older build")?;
    assert!(error.to_string().contains("newer Forge build"), "{error}");
    assert_eq!(std::fs::read(&database_path)?, before);
    Ok(())
}

/// The schema validator compares whole definitions, so one changed column exercises every table.
#[test]
fn matching_revision_rejects_missing_and_incompatible_objects_without_repair() -> Result<()> {
    for (statement, message) in [
        ("DROP TABLE thread", "Required table thread"),
        (
            "ALTER TABLE exchange_summary DROP COLUMN edit_comparison",
            "Required table exchange_summary",
        ),
        (
            "ALTER TABLE turn DROP COLUMN provider_boundary_id",
            "Required table turn",
        ),
    ] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection = open(root)?;
        connection.execute_batch(statement)?;
        let before = markers(&connection)?;
        assert_eq!(before.0, REVISION);
        assert_rejects_both_open_modes(root, message)?;
        assert_eq!(markers(&connection)?, before, "{statement}");
    }
    Ok(())
}

#[expect(
    clippy::disallowed_methods,
    reason = "verify schema admission for disposable read-only handles"
)]
fn assert_rejects_both_open_modes(root: &Path, message: &str) -> Result<()> {
    for attempt in [
        HistoryConnection::open(root),
        HistoryConnection::read_only(root),
    ] {
        let error = attempt.err().context("incompatible history was admitted")?;
        assert!(error.to_string().contains(message), "{error}");
    }
    Ok(())
}

#[test]
fn fresh_history_coexists_with_an_older_state_lease_and_preserves_settings() -> Result<()> {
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
    let mut marker = Connection::open(&older_database)?;
    forge_history::schema::initialize_current(&mut marker)?;
    marker.pragma_update(None, "user_version", REVISION - 1)?;
    marker.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                            deleted, created_at_ms, updated_at_ms)
         VALUES ('retired-session', '.', 'retired', 0, 'mock', '{}', 0, 0, 0);",
    )?;
    drop(marker);
    let older_contents = std::fs::read(&older_database)?;
    let older_plan = older_directory.join("plan-workspaces/retired-session/draft/docs");
    std::fs::create_dir_all(&older_plan)?;
    let older_plan = older_plan.join("overview.md");
    std::fs::write(&older_plan, "Retained plan")?;
    preferences::host_set(root, "shared-setting", &"retained")?;

    let current = open(root)?;
    let version: u32 = current.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(version, REVISION);
    let history_tables: u32 = current.query_row(
        "SELECT count(*) FROM main.sqlite_schema WHERE type = 'table' AND name NOT GLOB 'sqlite_*'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(history_tables, 26);
    let retired_tables: u32 = current.query_row(
        "SELECT count(*) FROM main.sqlite_schema WHERE name IN ('fork', 'pending_messages', 'subagent')",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(retired_tables, 0);
    let session_count: i64 =
        current.query_row("SELECT count(*) FROM session", [], |row| row.get(0))?;
    assert_eq!(session_count, 0);
    let journals = state::RetiredJournals {
        preflight: || Ok(Vec::new()),
        remove: |_| unreachable!(),
    };
    let report = state::clear(root, journals, |_| Ok(()))?;
    assert!(
        report
            .retained
            .iter()
            .any(|failure| failure.path == older_directory)
    );
    assert_eq!(std::fs::read(&older_database)?, older_contents);
    assert_eq!(std::fs::read_to_string(&older_plan)?, "Retained plan");

    drop(older);
    let report = state::clear(root, journals, |_| Ok(()))?;
    assert!(report.removed.contains(&older_directory));
    assert!(!older_directory.exists());
    assert!(state::database(root).is_file());
    assert!(!root.join("settings.db").exists());
    assert_eq!(
        preferences::host_get::<String>(root, "shared-setting")?.as_deref(),
        Some("retained")
    );
    Ok(())
}

#[test]
fn entity_rows_enforce_ownership_and_accept_future_enum_codes() -> Result<()> {
    let connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (
            id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', 256, 'mock', '{}', 0, 0, 0),
                  ('another', '/workspace', 'Another owner', 0, 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 0, 0, 0, '/workspace'), (2, 'another', 0, 1, 0, '/workspace'),
                (3, 'source', 0, 1, 0, '/workspace');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2), (3);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 0);
         COMMIT;",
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
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES ('source', 0, 0, 3, '/workspace')",
        "INSERT INTO notice (session_id, exchange_id, turn_id, display_at_ms, kind, heading)
         VALUES ('source', 3, 1, 0, 1, 'wrong exchange for turn')",
        "INSERT INTO notice (session_id, exchange_id, display_at_ms, kind, heading)
         VALUES ('source', 2, 0, 1, 'wrong session for exchange')",
        "INSERT INTO notice (session_id, turn_id, display_at_ms, kind, heading)
         VALUES ('source', 1, 0, 1, 'missing exchange')",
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
fn history_queries_seek_by_scope_and_display_order() -> Result<()> {
    let connection = super::database(&[])?;
    for (query, index) in [
        (
            "SELECT id FROM exchange WHERE session_id = 'source' AND state IN (0, 1)",
            "exchange_session_state",
        ),
        (
            "SELECT id FROM session WHERE source_turn_id = 5",
            "session_source_turn",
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

#[test]
fn stored_states_round_trip_assigned_codes() -> Result<()> {
    let connection = super::database(&[])?;
    let check_states = [
        CheckState::Pending,
        CheckState::Running,
        CheckState::Passed,
        CheckState::Failed,
        CheckState::Blocked,
        CheckState::Interrupted,
        CheckState::Skipped,
        CheckState::ConfigurationError,
        CheckState::ExecutionError,
        CheckState::Stale,
        CheckState::Stopped,
    ];
    assert_codes(&connection, 0, check_states)?;
    assert_codes(&connection, 0, check_states.map(CheckRunState::Command))?;
    assert_codes(&connection, 11, [CheckRunState::Collecting])?;
    assert_codes(
        &connection,
        0,
        [
            PlanState::ConfiguringChecks,
            PlanState::Generating,
            PlanState::AwaitingInput,
            PlanState::AwaitingReview,
            PlanState::Revising,
            PlanState::Accepted,
            PlanState::Rejected,
            PlanState::Cancelled,
            PlanState::Failed,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            HistoryDisposition::Current,
            HistoryDisposition::RolledBack,
            HistoryDisposition::Superseded,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            ServiceTier::Standard,
            ServiceTier::Fast,
            ServiceTier::Ultrafast,
        ],
    )?;
    assert_codes(
        &connection,
        0,
        [
            ExchangeState::Queued,
            ExchangeState::Running,
            ExchangeState::Finalizing,
            ExchangeState::Complete,
            ExchangeState::Failed,
            ExchangeState::Cancelled,
            ExchangeState::Interrupted,
        ],
    )?;
    assert_codes(
        &connection,
        3,
        [
            ExchangeOutcome::Complete,
            ExchangeOutcome::Failed,
            ExchangeOutcome::Cancelled,
            ExchangeOutcome::Interrupted,
        ],
    )?;
    Ok(())
}

#[test]
fn nullable_codes_distinguish_unknown_values_and_zero_from_absence() -> Result<()> {
    let connection = super::database(&[])?;
    let absence = connection.query_row("SELECT NULL", [], |row| {
        row.get::<_, Option<StateCode<ServiceTier>>>(0)
    })?;
    assert_eq!(absence, None);
    let zero = connection.query_row("SELECT 0", [], |row| {
        row.get::<_, Option<StateCode<ServiceTier>>>(0)
    })?;
    assert_eq!(zero, Some(StateCode(ServiceTier::Standard)));
    let error = connection
        .query_row("SELECT 256", [], |row| {
            row.get::<_, Option<StateCode<ServiceTier>>>(0)
        })
        .unwrap_err();
    let rusqlite::Error::FromSqlConversionFailure(_, _, source) = error else {
        panic!("expected typed conversion error, found {error:?}");
    };
    assert_eq!(
        source.downcast_ref::<UnknownStateCodeError>(),
        Some(&UnknownStateCodeError::new("ServiceTier", 256))
    );
    assert!(ExchangeOutcome::decode_storage_code(2).is_err());
    assert!(CheckState::decode_storage_code(11).is_err());
    Ok(())
}

fn assert_codes<T: StoredState + Eq + std::fmt::Debug>(
    connection: &Connection,
    first_code: i64,
    states: impl IntoIterator<Item = T>,
) -> rusqlite::Result<()> {
    for (state, code) in states.into_iter().zip(first_code..) {
        let (encoded, decoded) =
            connection.query_row("SELECT ?1, ?2", params![StateCode(state), code], |row| {
                Ok((row.get::<_, i64>(0)?, row.get::<_, StateCode<T>>(1)?.0))
            })?;
        assert_eq!(encoded, code);
        assert_eq!(decoded, state);
    }
    Ok(())
}
