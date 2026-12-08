use super::*;
use crate::storage::{database::HistoryConnection, preferences, state};

const VERSION: u32 = 109;

#[test]
fn planned_visibility_and_recovery_reads_use_indexed_seeks() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection, VERSION)?;
    for (query, index) in [
        ("SELECT opened.event_id, opened.exchange_id FROM session_event AS opened
          WHERE opened.session_id = 'source' AND opened.kind = 'exchange_opened' AND opened.event_id <= 100
            AND NOT EXISTS (
                SELECT 1 FROM session_event AS retired
                WHERE retired.exchange_id = opened.exchange_id AND retired.kind = 'exchange_rolled_back'
                  AND retired.event_id <= 100
            )
          ORDER BY opened.event_id DESC LIMIT 1", "event_exchange_opened"),
        ("SELECT event_id, kind FROM session_event
          WHERE session_id = 'source' AND event_id <= 100
            AND kind IN ('exchange_opened', 'compaction_started', 'compaction_finished', 'task_timeline')
            AND (kind = 'exchange_opened' OR exchange_id IS NULL)
          ORDER BY event_id DESC LIMIT 21", "event_transcript_root"),
        ("SELECT kind, occurred_at_ms, details FROM session_event
          WHERE session_id = 'source' AND exchange_id = 1 AND event_id <= 100
            AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
          ORDER BY event_id DESC LIMIT 1", "event_exchange_phase"),
        ("SELECT id FROM exchange WHERE session_id = 'source' AND opening_prompt_id = 2
          ORDER BY opened_at_ms, id", "exchange_opening_prompt"),
        ("SELECT details FROM session_event
          WHERE session_id = 'source' AND kind = 'session_context_usage'
            AND kind IN ('session_context_usage', 'session_auto_compaction')
          ORDER BY event_id DESC LIMIT 1", "event_session_observation"),
        ("SELECT item_id FROM session_event WHERE session_id = 'source' AND exchange_id IS NULL
           AND json_extract(details, '$.thread_id') = 'thread'
           AND kind IN ('compaction_started', 'compaction_finished')
           ORDER BY event_id DESC LIMIT 1", "event_root_compaction"),
        ("SELECT event_id, turn_id FROM session_event
          WHERE exchange_id = 1 AND session_id = 'source'
              AND kind = 'turn_requested' AND event_id <= 100
          ORDER BY event_id DESC LIMIT 1", "event_turn_requested|event_exchange_kind"),
        ("SELECT json_extract(details, '$.access_label') FROM session_event
          WHERE session_id = 'source' AND exchange_id = 1 AND event_id <= 100
            AND kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL
          ORDER BY event_id LIMIT 1", "event_exchange_native_start|event_exchange_kind"),
        ("SELECT details FROM session_event WHERE exchange_id = 1 AND session_id = 'session'
            AND kind = 'turn_restart_access' AND CAST(json_extract(details, '$.start_event_id') AS INTEGER) <= 100
          ORDER BY CAST(json_extract(details, '$.start_event_id') AS INTEGER) DESC LIMIT 21", "event_exchange_restart_access"),
        ("SELECT event_id, details, stream_id FROM session_event
          WHERE exchange_id = 1 AND session_id = 'source' AND event_id <= 100
              AND COALESCE(source_event_id, event_id) BETWEEN 11 AND 100
              AND (COALESCE(source_event_id, event_id),
                  source_relative_position,
                  event_id) < (100, 1, 100)
              AND (kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                  'question_opened', 'question_positioned', 'check_started', 'check_finished', 'compaction_started', 'compaction_finished', 'task_timeline',
                  'instruction_read', 'skill_read', 'implementation_report_recorded', 'delegation')
                  OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY COALESCE(source_event_id, event_id) DESC,
              source_relative_position DESC,
              event_id DESC LIMIT 21", "event_display"),
        ("SELECT event_id, kind FROM session_event
          WHERE exchange_id = 1 AND event_id <= 100
            AND COALESCE(source_event_id, event_id) BETWEEN 11 AND 99
            AND (COALESCE(source_event_id, event_id),
                source_relative_position,
                event_id) < (99, 1, 99)
            AND (kind IN ('commentary_opened', 'steering_confirmed', 'question_opened', 'question_positioned', 'turn_requested', 'implementation_report_recorded', 'delegation')
                OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY COALESCE(source_event_id, event_id) DESC,
              source_relative_position DESC,
              event_id DESC LIMIT 1", "event_group_boundary"),
        ("SELECT event_id, kind FROM session_event WHERE exchange_id = 1 AND session_id = 'source'
          AND (kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'delegation',
                'steering_confirmed', 'steering_unconfirmed', 'steering_adopted', 'compaction_started',
                'compaction_finished', 'instruction_read', 'skill_read', 'implementation_report_recorded')
               OR (kind IN ('prompt_accepted', 'plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY COALESCE(source_event_id, event_id) DESC,
              source_relative_position DESC,
              event_id DESC LIMIT 1", "event_exchange_source_tail"),
        ("SELECT stream_id FROM session_event
          WHERE session_id = 'source' AND item_id = 'tool' AND kind = 'tool_output'
          ORDER BY event_id DESC LIMIT 1", "event_tool_output"),
        ("SELECT EXISTS(SELECT 1 FROM session_event AS result
          WHERE exchange_id = (SELECT exchange_id FROM session_event WHERE event_id = 1)
            AND session_id = (SELECT session_id FROM session_event WHERE event_id = 1)
            AND item_id = 'run' AND kind = 'check_result_delivered'
            AND source_event_id > 6
            AND source_event_id < 9
            AND CAST(json_extract(details, '$.acknowledgement_event_id') AS INTEGER) <= 10)", "event_check_result_delivery"),
        ("SELECT event_id FROM session_event
          WHERE session_id = 'source' AND item_id = 'notice'
            AND kind = 'task_timeline_retired' AND event_id <= 100 LIMIT 1", "event_task_notice_retired"),
        ("SELECT event_id FROM session_event WHERE session_id = 'source'
           AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')
          ORDER BY event_id DESC LIMIT 1", "event_task_notice_change"),
        ("SELECT item_id, kind FROM session_event WHERE session_id = 'source' AND event_id > 100
           AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')", "event_task_notice_change"),
        ("SELECT item_id FROM session_event WHERE session_id = 'source' AND exchange_id = 1
           AND exchange_id IS NOT NULL AND kind = 'task_timeline'", "event_task_notice_owner|event_exchange_kind"),
        ("SELECT details FROM session_event WHERE session_id = 'source' AND item_id = 'notice'
           AND kind = 'task_timeline' ORDER BY event_id DESC LIMIT 1", "event_task_notice_item"),
        ("SELECT details FROM session_event
          WHERE session_id = 'source' AND item_id = 'decision'
            AND kind = 'task_terminal_disposition' AND event_id <= 100
          ORDER BY event_id DESC LIMIT 1", "event_task_terminal_disposition"),
        ("SELECT EXISTS (SELECT 1 FROM session_event AS observed
          WHERE observed.session_id = 'source' AND observed.exchange_id = 1 AND observed.exchange_id IS NOT NULL
            AND observed.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
            AND json_extract(observed.details, '$.state') IN ('running', 'completed')
            AND observed.event_id = (SELECT latest.event_id FROM session_event AS latest
                WHERE latest.session_id = 'source' AND latest.item_id = observed.item_id
                  AND latest.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                ORDER BY latest.event_id DESC LIMIT 1))", "event_exchange_compaction"),
        ("SELECT character_offset FROM content_chunk WHERE stream_id = 'stream' AND character_offset <= 100
          ORDER BY character_offset DESC LIMIT 1", "content_chunk_character"),
        ("SELECT id FROM exchange WHERE session_id = 'source' AND state IN (0, 1, 2)",
            "exchange_session_state"),
    ] {
        let mut statement = connection.prepare(&format!("EXPLAIN QUERY PLAN {query}"))?;
        let steps: Vec<String> = statement.query_map([], |row| row.get(3))?
            .collect::<rusqlite::Result<_>>()?;
        assert!(
            index.split('|').any(|name| steps.iter().any(|step| step.contains(name))),
            "expected {index}, got {steps:?}",
        );
        assert!(steps.iter().all(|step| !step.contains("USE TEMP B-TREE")), "unexpected sort for {index}: {steps:?}");
    }
    Ok(())
}

#[test]
fn older_and_newer_databases_keep_their_version() -> Result<()> {
    for existing_version in [108, 110] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
        connection.pragma_update(None, "user_version", existing_version)?;
        let message = format!("schema version {existing_version} is incompatible");
        for open in [
            HistoryConnection::open_attaching(root, preferences::attach),
            HistoryConnection::read_only(root),
        ] {
            let error = open.err().context("incompatible history was admitted")?;
            assert!(error.to_string().contains(&message), "{error}");
        }
        let version: u32 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
        assert_eq!(version, existing_version);
    }
    Ok(())
}

#[test]
fn event_ids_remain_increasing_after_cleanup() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection, VERSION)?;
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 0, 0);
         INSERT INTO session_event (session_id, kind, occurred_at_ms)
         VALUES ('source', 'session_created', 0);",
    )?;
    let initial = connection.last_insert_rowid();
    connection.execute_batch(
        "DELETE FROM session_event;
         INSERT INTO session_event (session_id, kind, occurred_at_ms)
         VALUES ('source', 'session_updated', 0);",
    )?;
    assert!(connection.last_insert_rowid() > initial);
    Ok(())
}

#[test]
fn matching_version_rejects_missing_or_incompatible_tables_on_both_open_modes() -> Result<()> {
    for table in ["content_chunk", "exchange_summary", "session_recovery"] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
        connection.execute_batch(&format!("DROP TABLE {table}"))?;
        for replacement in [
            String::new(),
            format!("CREATE TABLE {table} (incomplete TEXT)"),
        ] {
            connection.execute_batch(&replacement)?;
            for open in [
                HistoryConnection::open_attaching(root, preferences::attach),
                HistoryConnection::read_only(root),
            ] {
                let error = open.err().context("incompatible history was admitted")?;
                assert!(
                    error
                        .to_string()
                        .contains(&format!("Required table {table}"))
                );
            }
        }
    }
    Ok(())
}

#[test]
fn matching_version_rejects_a_missing_index_on_both_open_modes() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let connection = HistoryConnection::open_attaching(root, preferences::attach)?;
    connection.execute_batch("DROP INDEX prompt_recall")?;
    for open in [
        HistoryConnection::open_attaching(root, preferences::attach),
        HistoryConnection::read_only(root),
    ] {
        let error = open.err().context("incompatible history was admitted")?;
        assert!(
            error.to_string().contains("Required index prompt_recall"),
            "{error}",
        );
    }
    Ok(())
}

#[test]
fn fresh_history_coexists_with_an_older_owner_and_preserves_settings() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let older = state::StateLease::open_version(root, 108)?;
    let older_directory = state::version_directory(root, 108);
    let older_database = older_directory.join("state.sqlite3");
    #[expect(
        clippy::disallowed_methods,
        reason = "create a retired version marker without the retired store implementation"
    )]
    let marker = Connection::open(&older_database)?;
    marker.pragma_update(None, "user_version", 108)?;
    drop(marker);
    let older_contents = std::fs::read(&older_database)?;
    preferences::host_set(root, "shared-setting", &"retained")?;
    let current = HistoryConnection::open_attaching(root, preferences::attach)?;
    assert_eq!(state::database(root), root.join("state/v109/state.sqlite3"));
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

    drop(older);
    let report = state::clear(root)?;
    assert!(report.removed.contains(&older_directory));
    assert!(state::database(root).is_file());
    let shared: String = current.query_row(
        "SELECT payload FROM preferences.host_preference WHERE name = 'shared-setting'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(shared, "\"retained\"");
    Ok(())
}

#[test]
fn v109_declares_the_required_history_store() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let writer = HistoryConnection::open_attaching(root, preferences::attach)?;
    drop(writer);
    let connection = HistoryConnection::read_only(root)?;
    let tables = connection
        .prepare(
            "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT GLOB 'sqlite_*'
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
            "checklist_item",
            "checkpoint",
            "compaction",
            "content_chunk",
            "exchange",
            "exchange_summary",
            "exchange_text",
            "fork",
            "instruction_read",
            "notice",
            "plan",
            "prompt",
            "question",
            "question_message",
            "question_option",
            "session",
            "session_event",
            "session_recovery",
            "skill_read",
            "steer",
            "subagent",
            "tool_call",
            "turn",
        ],
    );
    Ok(())
}

#[test]
fn v108_accepts_a_future_enum_code_and_checks_ownership() -> Result<()> {
    let connection = v108_connection()?;
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', 256, 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_source_event_id, opening_kind)
         VALUES (1, 'source', 0, 0, 1, 0), (2, 'source', 0, 1, 2, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 0);",
    )?;
    let stored_code: i64 =
        connection.query_row("SELECT session_type FROM session", [], |row| row.get(0))?;
    assert_eq!(stored_code, 256);
    for statement in [
        "UPDATE session SET session_type = -1",
        "UPDATE session SET session_type = 1.5",
        "UPDATE session SET session_type = 4",
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
         VALUES ('source', 0, 0, 3)",
        "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
         VALUES ('source', 2, 1, 'turn_requested', 0)",
        "INSERT INTO session_event (session_id, turn_id, kind, occurred_at_ms)
         VALUES ('source', 1, 'turn_requested', 0)",
    ] {
        let error = connection.execute_batch(statement).unwrap_err();
        assert_eq!(
            error.sqlite_error_code(),
            Some(rusqlite::ErrorCode::ConstraintViolation),
            "{statement}",
        );
    }
    Ok(())
}

#[test]
fn v108_cascades_prompt_paths_without_reusing_prompt_identity() -> Result<()> {
    let connection = v108_connection()?;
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
fn v108_reads_display_rows_and_recall_in_index_order() -> Result<()> {
    let connection = v108_connection()?;
    for (query, index) in [
        (
            "SELECT id FROM exchange WHERE session_id = 'source' AND opening_source_event_id < 50
             ORDER BY opening_source_event_id DESC LIMIT 20",
            "exchange_session_opening",
        ),
        (
            "SELECT item_id, title FROM tool_call WHERE exchange_id = 1
             ORDER BY source_event_id, source_relative_position, introduction_event_id",
            "tool_call_exchange_position",
        ),
        (
            "SELECT heading FROM notice WHERE session_id = 'source'
             AND exchange_id IS NULL AND retired_at_ms IS NULL
             ORDER BY source_event_id, source_relative_position, introduction_event_id",
            "notice_session_position",
        ),
        (
            "SELECT id FROM prompt WHERE recall_eligible = 1 AND id < 50 ORDER BY id DESC LIMIT 20",
            "prompt_recall",
        ),
    ] {
        let mut statement = connection.prepare(&format!("EXPLAIN QUERY PLAN {query}"))?;
        let steps = statement
            .query_map([], |row| row.get::<_, String>(3))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert!(
            steps.iter().any(|step| step.contains(index)),
            "expected {index}, got {steps:?}",
        );
        assert!(
            steps.iter().all(|step| !step.contains("USE TEMP B-TREE")),
            "unexpected sort for {index}: {steps:?}",
        );
    }
    Ok(())
}

fn v108_connection() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    initialize(&mut connection, VERSION)?;
    Ok(connection)
}
