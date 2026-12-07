use super::*;
use crate::storage::{database::HistoryConnection, preferences, state};

const VERSION: u32 = 107;

// Transcribed from the Target SQLite schema in state-overhaul-plan.md.
const EXPECTED: &[(&str, &str)] = &[
    (
        "session",
        "id:TEXT:1 workspace_path:TEXT name:TEXT purpose:TEXT parent_id:TEXT? fork_event_id:INTEGER? fork_state:TEXT? task:TEXT? provider:TEXT provider_thread_id:TEXT? settings:TEXT deleted:INTEGER created_at_ms:INTEGER updated_at_ms:INTEGER",
    ),
    ("exchange", "id:TEXT:1 session_id:TEXT state:TEXT"),
    (
        "exchange_summary",
        "exchange_id:TEXT:1 opening_event_id:INTEGER closing_event_id:INTEGER summary:TEXT",
    ),
    (
        "session_event",
        "event_id:INTEGER:1 session_id:TEXT exchange_id:TEXT? turn_id:TEXT? item_id:TEXT? kind:TEXT occurred_at_ms:INTEGER details:TEXT? stream_id:TEXT?",
    ),
    (
        "content_chunk",
        "stream_id:TEXT:1 byte_offset:INTEGER:2 character_offset:INTEGER bytes:BLOB",
    ),
    ("check", "id:TEXT:1 exchange_id:TEXT name:TEXT state:TEXT"),
    (
        "delegation",
        "child_exchange_id:TEXT:1 parent_exchange_id:TEXT report_state:TEXT",
    ),
    (
        "plan",
        "id:TEXT:1 session_id:TEXT title:TEXT state:TEXT draft_revision:INTEGER submitted_revision:INTEGER? accepted_revision:INTEGER?",
    ),
    (
        "prompt",
        "id:TEXT recall_order:INTEGER:1 session_id:TEXT body_stream_id:TEXT intent:TEXT? state:TEXT ordinal:INTEGER? exchange_id:TEXT? submission:TEXT?",
    ),
    (
        "artifact",
        "id:TEXT:1 storage_kind:TEXT object_key:TEXT byte_length:INTEGER",
    ),
    (
        "artifact_reference",
        "owner_kind:TEXT:1 owner_id:TEXT:2 role:TEXT:3 ordinal:INTEGER:4 artifact_id:TEXT details:TEXT?",
    ),
    ("checkpoint", "id:TEXT:1 manifest_artifact_id:TEXT"),
];

#[test]
fn initialized_schema_matches_the_approved_contract() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let connection =
        HistoryConnection::open_attaching(directory.path(), HISTORY_SCHEMA, preferences::attach)?;

    let mut statement = connection.prepare(
        "SELECT name FROM main.sqlite_schema WHERE type = 'table' AND name NOT GLOB 'sqlite_*' ORDER BY name",
    )?;
    let tables = statement
        .query_map([], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let mut differences = Vec::new();
    for table in &tables {
        if !EXPECTED.iter().any(|(name, _)| *name == table.as_str()) {
            differences.push(format!("unexpected table {table}"));
        }
    }

    let mut statement = connection.prepare(
        "SELECT name, type, [notnull], pk, hidden FROM pragma_table_xinfo(?1) ORDER BY cid",
    )?;
    for (table, description) in EXPECTED {
        if !tables.iter().any(|name| name.as_str() == *table) {
            differences.push(format!("missing table {table}"));
            continue;
        }
        let actual = statement
            .query_map([*table], |row| {
                let name: String = row.get(0)?;
                let storage: String = row.get(1)?;
                let required: bool = row.get(2)?;
                let primary_key: u32 = row.get(3)?;
                let hidden: u32 = row.get(4)?;
                let mut column = format!("{name}:{storage}");
                if !required {
                    column.push('?');
                }
                if primary_key > 0 {
                    column.push_str(&format!(":{primary_key}"));
                }
                if hidden != 0 {
                    column.push_str(&format!(":hidden={hidden}"));
                }
                Ok(column)
            })?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        let expected: Vec<_> = description.split_whitespace().collect();
        let difference_count = differences.len();
        for column in &expected {
            if !actual.iter().any(|actual| actual.as_str() == *column) {
                differences.push(format!("{table}: missing or mismatched column {column}"));
            }
        }
        for column in &actual {
            if !expected.contains(&column.as_str()) {
                differences.push(format!("{table}: extra or mismatched column {column}"));
            }
        }
        if differences.len() == difference_count
            && actual
                .iter()
                .map(String::as_str)
                .ne(expected.iter().copied())
        {
            differences.push(format!(
                "{table}: expected column order {expected:?}, got {actual:?}"
            ));
        }
    }
    let prompt_identity_unique: bool = connection.query_row(
        "SELECT EXISTS(
            SELECT 1 FROM pragma_index_list('prompt') AS indexes
            JOIN pragma_index_info(indexes.name) AS columns
            WHERE indexes.[unique] = 1 AND indexes.partial = 0
            GROUP BY indexes.name HAVING count(*) = 1 AND max(columns.name) = 'id'
        )",
        [],
        |row| row.get(0),
    )?;
    if !prompt_identity_unique {
        differences.push("prompt: id lacks a unique index".into());
    }
    assert!(differences.is_empty(), "{}", differences.join("\n"));
    Ok(())
}

#[test]
fn planned_visibility_and_recovery_reads_use_indexed_seeks() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection, 107)?;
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
          WHERE session_id = 'source' AND exchange_id = 'exchange' AND event_id <= 100
            AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
          ORDER BY event_id DESC LIMIT 1", "event_exchange_phase"),
        ("SELECT exchange_id FROM session_event WHERE session_id = 'source'
            AND kind = 'exchange_opened' AND json_extract(details, '$.ordinal') = 2",
            "event_exchange_ordinal"),
        ("SELECT details FROM session_event
          WHERE session_id = 'source' AND kind = 'session_context_usage'
            AND kind IN ('session_context_usage', 'session_auto_compaction')
          ORDER BY event_id DESC LIMIT 1", "event_session_observation"),
        ("SELECT item_id FROM session_event WHERE session_id = 'source' AND exchange_id IS NULL
           AND json_extract(details, '$.thread_id') = 'thread'
           AND kind IN ('compaction_started', 'compaction_finished')
           ORDER BY event_id DESC LIMIT 1", "event_root_compaction"),
        ("SELECT event_id, turn_id FROM session_event
          WHERE exchange_id = 'exchange' AND session_id = 'source'
              AND kind = 'turn_requested' AND event_id <= 100
          ORDER BY event_id DESC LIMIT 1", "event_turn_requested"),
        ("SELECT json_extract(details, '$.access_label') FROM session_event
          WHERE session_id = 'source' AND exchange_id = 'exchange' AND event_id <= 100
            AND kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL
          ORDER BY event_id LIMIT 1", "event_exchange_native_start"),
        ("SELECT details FROM session_event WHERE exchange_id = 'work' AND session_id = 'session'
            AND kind = 'turn_restart_access' AND CAST(json_extract(details, '$.start_event_id') AS INTEGER) <= 100
          ORDER BY CAST(json_extract(details, '$.start_event_id') AS INTEGER) DESC LIMIT 21", "event_exchange_restart_access"),
        ("SELECT event_id, details, stream_id FROM session_event
          WHERE exchange_id = 'exchange' AND session_id = 'source' AND event_id <= 100
              AND coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
                  THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) BETWEEN 11 AND 100
              AND (coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
                  THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
                  CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END,
                  event_id) < (100, 1, 100)
              AND (kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                  'question_opened', 'question_positioned', 'check_started', 'check_finished', 'compaction_started', 'compaction_finished', 'task_timeline',
                  'instruction_read', 'skill_read', 'implementation_report_recorded', 'delegation')
                  OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) DESC,
              CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END DESC,
              event_id DESC LIMIT 21", "event_display"),
        ("SELECT event_id, kind FROM session_event
          WHERE exchange_id = 'exchange' AND event_id <= 100
            AND coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
                THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) BETWEEN 11 AND 99
            AND (coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
                THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
                CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END,
                event_id) < (99, 1, 99)
            AND (kind IN ('commentary_opened', 'steering_confirmed', 'question_opened', 'question_positioned', 'turn_requested', 'implementation_report_recorded', 'delegation')
                OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) DESC,
              CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END DESC,
              event_id DESC LIMIT 1", "event_group_boundary"),
        ("SELECT event_id, kind FROM session_event WHERE exchange_id = 'exchange' AND event_id <= 100
          AND kind = 'steering_confirmed' AND json_extract(details, '$.follow_up_at_ms') IS NOT NULL
          AND coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) <= 90
          AND (coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
              CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END,
              event_id) < (90, 1, 90)
          ORDER BY coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) DESC,
              CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END DESC,
              event_id DESC LIMIT 1", "event_follow_up"),
        ("SELECT event_id, kind FROM session_event WHERE exchange_id = 'exchange' AND session_id = 'source'
          AND (kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'delegation',
                'steering_confirmed', 'steering_unconfirmed', 'steering_adopted', 'compaction_started',
                'compaction_finished', 'instruction_read', 'skill_read', 'implementation_report_recorded')
               OR (kind IN ('prompt_accepted', 'plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
          ORDER BY coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
              THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id) DESC,
              CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END DESC,
              event_id DESC LIMIT 1", "event_exchange_source_tail"),
        ("SELECT stream_id FROM session_event
          WHERE session_id = 'source' AND item_id = 'tool' AND kind = 'tool_output'
          ORDER BY event_id DESC LIMIT 1", "event_tool_output"),
        ("SELECT EXISTS(SELECT 1 FROM session_event AS result
          WHERE exchange_id = (SELECT exchange_id FROM session_event WHERE event_id = 1)
            AND session_id = (SELECT session_id FROM session_event WHERE event_id = 1)
            AND item_id = 'run' AND kind = 'check_result_delivered'
            AND CAST(json_extract(details, '$.source_event_id') AS INTEGER) > 6
            AND CAST(json_extract(details, '$.source_event_id') AS INTEGER) < 9
            AND CAST(json_extract(details, '$.acknowledgement_event_id') AS INTEGER) <= 10)", "event_check_result_delivery"),
        ("SELECT event_id FROM session_event
          WHERE session_id = 'source' AND item_id = 'notice'
            AND kind = 'task_timeline_retired' AND event_id <= 100 LIMIT 1", "event_task_notice_retired"),
        ("SELECT event_id FROM session_event WHERE session_id = 'source'
           AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')
          ORDER BY event_id DESC LIMIT 1", "event_task_notice_change"),
        ("SELECT item_id, kind FROM session_event WHERE session_id = 'source' AND event_id > 100
           AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')", "event_task_notice_change"),
        ("SELECT item_id FROM session_event WHERE session_id = 'source' AND exchange_id = 'exchange'
           AND exchange_id IS NOT NULL AND kind = 'task_timeline'", "event_task_notice_owner"),
        ("SELECT details FROM session_event WHERE session_id = 'source' AND item_id = 'notice'
           AND kind = 'task_timeline' ORDER BY event_id DESC LIMIT 1", "event_task_notice_item"),
        ("SELECT details FROM session_event
          WHERE session_id = 'source' AND item_id = 'decision'
            AND kind = 'task_terminal_disposition' AND event_id <= 100
          ORDER BY event_id DESC LIMIT 1", "event_task_terminal_disposition"),
        ("SELECT EXISTS (SELECT 1 FROM session_event AS observed
          WHERE observed.session_id = 'source' AND observed.exchange_id = 'exchange' AND observed.exchange_id IS NOT NULL
            AND observed.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
            AND json_extract(observed.details, '$.state') IN ('running', 'completed')
            AND observed.event_id = (SELECT latest.event_id FROM session_event AS latest
                WHERE latest.session_id = 'source' AND latest.item_id = observed.item_id
                  AND latest.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                ORDER BY latest.event_id DESC LIMIT 1))", "event_exchange_compaction"),
        ("SELECT character_offset FROM content_chunk WHERE stream_id = 'stream' AND character_offset <= 100
          ORDER BY character_offset DESC LIMIT 1", "content_chunk_character"),
        ("SELECT id FROM exchange WHERE session_id = 'source' AND state IN ('queued', 'running', 'finalizing')",
            "exchange_session_state"),
        ("SELECT id FROM prompt WHERE session_id = 'source' AND state IN ('queued', 'sending', 'failed')
          ORDER BY ordinal", "prompt_active"),
    ] {
        let mut statement = connection.prepare(&format!("EXPLAIN QUERY PLAN {query}"))?;
        let steps: Vec<String> = statement.query_map([], |row| row.get(3))?
            .collect::<rusqlite::Result<_>>()?;
        assert!(steps.iter().any(|step| step.contains(index)), "expected {index}, got {steps:?}");
        assert!(steps.iter().all(|step| !step.contains("USE TEMP B-TREE")), "unexpected sort for {index}: {steps:?}");
    }
    Ok(())
}

#[test]
fn older_and_newer_databases_keep_their_version() -> Result<()> {
    for existing_version in [106_u32, 108] {
        let mut connection = Connection::open_in_memory()?;
        initialize(&mut connection, existing_version)?;
        let message = format!("schema version {existing_version} is incompatible");
        assert!(
            validate(&connection, VERSION)
                .unwrap_err()
                .to_string()
                .contains(&message)
        );
        assert!(
            initialize(&mut connection, VERSION)
                .unwrap_err()
                .to_string()
                .contains(&message)
        );
        validate(&connection, existing_version)?;
    }
    Ok(())
}

#[test]
fn event_ids_remain_increasing_after_cleanup() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    initialize(&mut connection, VERSION)?;
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms
         ) VALUES ('source', '/workspace', 'Source', '{}', 'mock', '{}', 0, 0, 0);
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
    for table in ["content_chunk", "exchange_summary"] {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let connection =
            HistoryConnection::open_attaching(root, HISTORY_SCHEMA, preferences::attach)?;
        connection.execute_batch(&format!("DROP TABLE {table}"))?;
        for replacement in [
            String::new(),
            format!("CREATE TABLE {table} (incomplete TEXT)"),
        ] {
            connection.execute_batch(&replacement)?;
            for open in [
                HistoryConnection::open_attaching(root, HISTORY_SCHEMA, preferences::attach),
                HistoryConnection::read_only_schema(root, HISTORY_SCHEMA),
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
fn fresh_history_coexists_with_an_older_owner_and_preserves_settings() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let _older = state::StateLease::open_version(root, 106)?;
    let older_database = state::version_directory(root, 106).join("harness.sqlite3");
    std::fs::write(&older_database, b"older state")?;
    preferences::host_set(root, "shared-setting", &"retained")?;
    let current = HistoryConnection::open_attaching(root, HISTORY_SCHEMA, preferences::attach)?;
    let v107: i64 = current.pragma_query_value(None, "user_version", |row| row.get(0))?;
    assert_eq!(v107, i64::from(VERSION));
    let shared: String = current.query_row(
        "SELECT payload FROM preferences.host_preference WHERE name = 'shared-setting'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(shared, "\"retained\"");
    assert_eq!(std::fs::read(&older_database)?, b"older state");
    Ok(())
}
