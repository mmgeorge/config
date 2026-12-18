use forge_harness_storage::{Context, Result};
use forge_harness_storage::{database::HistoryConnection, schema::REVISION};
use forge_harness_storage::{preferences, state};
use rusqlite::Connection;
use std::path::Path;

#[derive(Clone, Copy)]
enum PriorLayout {
    Original,
    FreshAgentSummary,
    MigratedAgentSummary,
    FreshEditSummary,
}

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

#[expect(
    clippy::disallowed_methods,
    reason = "create an exact prior-revision schema in disposable history"
)]
fn prior_revision(root: &Path, layout: PriorLayout) -> Result<Connection> {
    forge_harness_storage::layout::prepare(root)?;
    std::fs::create_dir_all(state::directory(root))?;
    let mut schema = String::new();
    let mut agent_columns = Vec::new();
    let mut removed_edits = 0;
    for line in include_str!("../../src/schema.sql").split_inclusive('\n') {
        let definition = line.trim();
        if matches!(definition, "workspace_path TEXT," | "repository_id TEXT,") {
            continue;
        }
        if definition.starts_with("edit_") {
            removed_edits += 1;
            if !matches!(layout, PriorLayout::FreshEditSummary) {
                continue;
            }
        }
        if definition.starts_with("agent_") && definition.ends_with(" INTEGER,") {
            agent_columns.push(definition.trim_end_matches(','));
            if !matches!(
                layout,
                PriorLayout::FreshAgentSummary | PriorLayout::FreshEditSummary
            ) {
                continue;
            }
        }
        schema.push_str(line);
    }
    assert_eq!(removed_edits, 5);
    assert_eq!(agent_columns.len(), 13);
    let connection = Connection::open(state::database(root))?;
    let transaction = connection.unchecked_transaction()?;
    transaction.execute_batch(&schema)?;
    if matches!(layout, PriorLayout::MigratedAgentSummary) {
        for column in agent_columns {
            transaction.execute_batch(&format!("ALTER TABLE exchange_summary ADD COLUMN {column}"))?;
        }
    }
    transaction.commit()?;
    connection.pragma_update(None, "application_id", 0x464f5247_i64)?;
    let revision = match layout {
        PriorLayout::Original => 118,
        PriorLayout::FreshAgentSummary | PriorLayout::MigratedAgentSummary => 119,
        PriorLayout::FreshEditSummary => 120,
    };
    connection.pragma_update(None, "user_version", revision)?;
    Ok(connection)
}

fn insert_migration_facts(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('migration-session', '.', 'migration', 0, 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (420, 'migration-session', 0, 10, 0);
         INSERT INTO exchange_summary (
             exchange_id, thinking_has_detail, tool_count, tool_success_count,
             tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
             check_definition_count, check_definition_passed_count, check_case_count,
             check_case_passed_count, timeline_has_notices, exchange_elapsed_ms
         ) VALUES (420, 1, 3, 2, 1, 0, 0, 0, 0, 0, 0, 0, 1, 9876);",
    )?;
    Ok(())
}

#[test]
fn writable_open_migrates_agent_summary_columns_in_place() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let current = prior_revision(root, PriorLayout::Original)?;
    insert_migration_facts(&current)?;
    drop(current);

    let migrated = open(root)?;
    assert_eq!(
        migrated.pragma_query_value(None, "user_version", |row| row.get::<_, u32>(0))?,
        REVISION
    );
    assert_eq!(
        migrated.query_row(
            "SELECT id FROM exchange WHERE session_id = 'migration-session'",
            [],
            |row| row.get::<_, i64>(0),
        )?,
        420
    );
    assert_eq!(
        migrated.query_row(
            "SELECT exchange_elapsed_ms FROM exchange_summary WHERE exchange_id = 420",
            [],
            |row| row.get::<_, i64>(0),
        )?,
        9876
    );
    let table_count: u32 = migrated.query_row(
        "SELECT count(*) FROM sqlite_schema
         WHERE type = 'table' AND name NOT GLOB 'sqlite_*'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(table_count, 28);
    let agent_columns: Vec<(String, String, u32, Option<String>)> = {
        let mut statement = migrated.prepare("PRAGMA table_info(exchange_summary)")?;
        statement
            .query_map([], |row| {
                Ok((row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?))
            })?
            .collect::<rusqlite::Result<_>>()?
    };
    let agent_columns = agent_columns
        .into_iter()
        .filter(|(name, _, _, _)| name.starts_with("agent_"))
        .collect::<Vec<_>>();
    assert_eq!(agent_columns.len(), 13);
    assert!(
        agent_columns
            .iter()
            .all(|(_, kind, not_null, default)| kind == "INTEGER"
                && *not_null == 0
                && default.is_none())
    );
    assert_eq!(
        migrated.query_row(
            "SELECT count(*) FROM exchange_summary
             WHERE exchange_id = 420 AND agent_completed_count IS NULL
               AND agent_file_changed_count IS NULL AND edit_file_count IS NULL
               AND edit_comparison IS NULL",
            [],
            |row| row.get::<_, u32>(0),
        )?,
        1
    );
    Ok(())
}

#[test]
fn edit_summary_migration_preserves_both_agent_layouts() -> Result<()> {
    for layout in [PriorLayout::FreshAgentSummary, PriorLayout::MigratedAgentSummary] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let prior = prior_revision(root, layout)?;
        insert_migration_facts(&prior)?;
        prior.execute_batch(
            "UPDATE exchange SET state = 3, closed_at_ms = 20 WHERE id = 420;
             UPDATE exchange_summary SET file_changed_count = 2, file_added_line_count = 6,
             file_deleted_line_count = 4, file_provider_changed_count = 1,
             agent_completed_count = 3 WHERE exchange_id = 420",
        )?;
        drop(prior);
        let migrated = open(root)?;
        assert_eq!(markers(&migrated)?.0, REVISION);
        let summary = forge_harness_storage::exchange_summary::saved(&migrated, "migration-session", 420)?
            .context("migration lost the exchange summary")?;
        assert_eq!(summary.file_changed_count, Some(2));
        assert_eq!(summary.file_added_line_count, Some(6));
        assert_eq!(summary.file_deleted_line_count, Some(4));
        assert_eq!(summary.file_provider_changed_count, Some(1));
        assert_eq!(summary.agent_totals.agent_completed_count, Some(3));
        assert_eq!(summary.edit_file_count, None);
        assert_eq!(summary.edit_added_line_count, None);
        assert_eq!(summary.edit_deleted_line_count, None);
        assert_eq!(summary.edit_object_id, None);
        assert_eq!(summary.edit_comparison, None);
        let columns: u32 = migrated.query_row(
            "SELECT count(*) FROM pragma_table_info('exchange_summary')
             WHERE name GLOB 'edit_*' AND \"notnull\" = 0 AND dflt_value IS NULL",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(columns, 5);
        let before = markers(&migrated)?;
        drop(migrated);
        assert_eq!(markers(&open(root)?)?, before);
    }
    Ok(())
}

#[test]
fn workspace_provenance_migration_keeps_legacy_origins_unknown() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let prior = prior_revision(root, PriorLayout::FreshEditSummary)?;
    insert_migration_facts(&prior)?;
    drop(prior);

    let migrated = open(root)?;
    assert_eq!(
        migrated.query_row(
            "SELECT session.workspace_path, session.repository_id, exchange.workspace_path,
                    exchange.repository_id
             FROM exchange JOIN session ON session.id = exchange.session_id
             WHERE exchange.id = 420 AND session.id = 'migration-session'",
            [],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                    row.get::<_, Option<String>>(3)?,
                ))
            },
        )?,
        (".".to_owned(), None, None, None)
    );
    Ok(())
}

#[test]
fn failed_migration_rolls_back_schema_and_revision() -> Result<()> {
    for (layout, revision) in [
        (PriorLayout::Original, 118),
        (PriorLayout::FreshAgentSummary, 119),
        (PriorLayout::MigratedAgentSummary, 119),
        (PriorLayout::FreshEditSummary, 120),
    ] {
        assert_failed_upgrade_preserves_layout(layout, revision)?;
    }
    Ok(())
}

fn assert_failed_upgrade_preserves_layout(layout: PriorLayout, revision: u32) -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let current = prior_revision(root, layout)?;
    current.pragma_update(None, "foreign_keys", false)?;
    current.execute_batch(
        "INSERT INTO exchange_summary (
             exchange_id, thinking_has_detail, tool_count, tool_success_count,
             tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
             check_definition_count, check_definition_passed_count, check_case_count,
             check_case_passed_count, timeline_has_notices
         ) VALUES (420, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);",
    )?;
    drop(current);
    let database_path = state::database(root);

    let error = open(root)
        .err()
        .context("migration admitted invalid foreign key data")?;
    assert!(
        error.to_string().contains("foreign key violations"),
        "{error}"
    );
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect the rolled-back schema without triggering another migration"
    )]
    let after = Connection::open(database_path)?;
    assert_eq!(
        after.pragma_query_value(None, "user_version", |row| row.get::<_, u32>(0))?,
        revision
    );
    assert_eq!(
        after.query_row(
            "SELECT count(*) FROM pragma_table_info('exchange_summary')
             WHERE name GLOB 'agent_*' OR name GLOB 'edit_*'",
            [],
            |row| row.get::<_, u32>(0),
        )?,
        match revision {
            118 => 0,
            119 => 13,
            _ => 18,
        }
    );
    assert_eq!(
        after.query_row(
            "SELECT count(*) FROM pragma_table_info('exchange') WHERE name = 'repository_id'",
            [],
            |row| row.get::<_, u32>(0),
        )?,
        0
    );
    assert_eq!(
        after.query_row(
            "SELECT count(*) FROM exchange_summary WHERE exchange_id = 420",
            [],
            |row| row.get::<_, u32>(0),
        )?,
        1
    );
    Ok(())
}

#[test]
fn migration_refuses_invalid_history_and_live_owners_without_writes() -> Result<()> {
    for invalid_schema in [false, true] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let current = prior_revision(root, PriorLayout::FreshEditSummary)?;
        insert_migration_facts(&current)?;
        if invalid_schema {
            current.execute_batch("DROP TABLE thread")?;
        }
        drop(current);

        let database_path = state::database(root);
        let before = std::fs::read(&database_path)?;
        if invalid_schema {
            let error = open(root)
                .err()
                .context("invalid revision 120 history was admitted")?;
            assert!(
                error.to_string().contains("Required table thread"),
                "{error}"
            );
        } else {
            let owner = state::StateLease::open(root)?;
            let error = open(root)
                .err()
                .context("migration proceeded while another state owner held its lease")?;
            assert!(
                error
                    .to_string()
                    .contains("another host uses this state version"),
                "{error}"
            );
            drop(owner);
        }
        assert_eq!(std::fs::read(&database_path)?, before);
    }
    Ok(())
}

#[test]
fn partial_or_unsupported_edit_migration_is_rejected_without_writes() -> Result<()> {
    for (statement, diagnostic) in [
        (
            "ALTER TABLE exchange_summary ADD COLUMN edit_file_count INTEGER",
            "Required table exchange_summary",
        ),
        ("PRAGMA user_version = 117", "schema version"),
        ("PRAGMA application_id = 42", "application ID"),
    ] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let prior = prior_revision(root, PriorLayout::FreshAgentSummary)?;
        prior.execute_batch(statement)?;
        drop(prior);
        let path = state::database(root);
        let before = std::fs::read(&path)?;
        let error = open(root).err().context("invalid migration input was admitted")?;
        assert!(error.to_string().contains(diagnostic), "{error}");
        assert_eq!(std::fs::read(path)?, before);
    }
    Ok(())
}

#[test]
fn read_only_open_rejects_supported_migration_input_without_writes() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let current = prior_revision(root, PriorLayout::FreshEditSummary)?;
    insert_migration_facts(&current)?;
    drop(current);

    let database_path = state::database(root);
    let before = std::fs::read(&database_path)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise read-only admission against disposable prior-revision history"
    )]
    let error = HistoryConnection::read_only(root)
        .err()
        .context("read-only open accepted an older schema")?;
    assert!(error.to_string().contains("schema version"), "{error}");
    assert_eq!(std::fs::read(&database_path)?, before);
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
        (
            "DROP INDEX pending_messages_recipient",
            "Required index pending_messages_recipient",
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
    let mut marker = Connection::open(&older_database)?;
    forge_harness_storage::schema::initialize_current(&mut marker)?;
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
    assert!(root.join("settings.db").is_file());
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
fn history_queries_seek_by_owner_and_display_order() -> Result<()> {
    let connection = super::database(&[])?;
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
