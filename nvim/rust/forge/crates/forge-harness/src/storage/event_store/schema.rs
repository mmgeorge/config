use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;

/// Initialize the current history schema and enable WAL for writers.
pub(in crate::storage) fn initialize_current(connection: &mut Connection) -> Result<()> {
    initialize(connection, crate::storage::state::VERSION)?;
    connection.pragma_update(None, "journal_mode", "WAL")?;
    Ok(())
}

/// Verify that a reader opened the current history schema.
pub(in crate::storage) fn validate_current(connection: &Connection) -> Result<()> {
    validate(connection, crate::storage::state::VERSION)
}

const SCHEMA: &str = r#"
    CREATE TABLE session (
        id TEXT NOT NULL PRIMARY KEY,
        workspace_path TEXT NOT NULL,
        name TEXT NOT NULL,
        purpose TEXT NOT NULL,
        parent_id TEXT REFERENCES session(id),
        fork_event_id INTEGER REFERENCES session_event(event_id),
        fork_state TEXT,
        task TEXT,
        provider TEXT NOT NULL,
        provider_thread_id TEXT,
        settings TEXT NOT NULL,
        deleted INTEGER NOT NULL CHECK(deleted IN (0, 1)),
        created_at_ms INTEGER NOT NULL,
        updated_at_ms INTEGER NOT NULL
    );
    CREATE TABLE exchange (
        id TEXT NOT NULL PRIMARY KEY,
        session_id TEXT NOT NULL REFERENCES session(id),
        state TEXT NOT NULL,
        UNIQUE(session_id, id)
    );
    CREATE TABLE session_event (
        event_id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
        session_id TEXT NOT NULL REFERENCES session(id),
        exchange_id TEXT,
        turn_id TEXT,
        item_id TEXT,
        kind TEXT NOT NULL,
        occurred_at_ms INTEGER NOT NULL,
        details TEXT,
        stream_id TEXT,
        FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id)
    );
    CREATE TABLE exchange_summary (
        exchange_id TEXT NOT NULL PRIMARY KEY REFERENCES exchange(id) ON DELETE CASCADE,
        opening_event_id INTEGER NOT NULL REFERENCES session_event(event_id) ON DELETE CASCADE,
        closing_event_id INTEGER NOT NULL REFERENCES session_event(event_id) ON DELETE CASCADE,
        summary TEXT NOT NULL,
        CHECK(opening_event_id < closing_event_id)
    );
    CREATE TABLE content_chunk (
        stream_id TEXT NOT NULL,
        byte_offset INTEGER NOT NULL CHECK(byte_offset >= 0),
        character_offset INTEGER NOT NULL CHECK(character_offset >= 0),
        bytes BLOB NOT NULL CHECK(typeof(bytes) = 'blob' AND length(bytes) > 0),
        PRIMARY KEY(stream_id, byte_offset)
    );
    CREATE TABLE "check" (
        id TEXT NOT NULL PRIMARY KEY,
        exchange_id TEXT NOT NULL REFERENCES exchange(id),
        name TEXT NOT NULL,
        state TEXT NOT NULL CHECK(state IN (
            'pending', 'running', 'collecting', 'passed', 'failed', 'blocked',
            'interrupted', 'skipped', 'configuration_error', 'execution_error', 'stale', 'stopped'
        ))
    );
    CREATE TABLE delegation (
        child_exchange_id TEXT NOT NULL PRIMARY KEY REFERENCES exchange(id),
        parent_exchange_id TEXT NOT NULL REFERENCES exchange(id),
        report_state TEXT NOT NULL CHECK(report_state IN ('not_required', 'pending', 'delivered', 'retired'))
    );
    CREATE TABLE plan (
        id TEXT NOT NULL PRIMARY KEY,
        session_id TEXT NOT NULL REFERENCES session(id),
        title TEXT NOT NULL,
        state TEXT NOT NULL,
        draft_revision INTEGER NOT NULL,
        submitted_revision INTEGER,
        accepted_revision INTEGER
    );
    CREATE TABLE prompt (
        id TEXT NOT NULL UNIQUE,
        recall_order INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
        session_id TEXT NOT NULL REFERENCES session(id),
        body_stream_id TEXT NOT NULL,
        intent TEXT CHECK(intent IN ('auto', 'queue')),
        state TEXT NOT NULL CHECK(state IN ('recall_only', 'queued', 'sending', 'accepted', 'failed', 'removed')),
        ordinal INTEGER,
        exchange_id TEXT,
        submission TEXT,
        FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id)
    );
    CREATE TABLE artifact (
        id TEXT NOT NULL PRIMARY KEY,
        storage_kind TEXT NOT NULL,
        object_key TEXT NOT NULL,
        byte_length INTEGER NOT NULL CHECK(byte_length >= 0)
    );
    CREATE TABLE artifact_reference (
        owner_kind TEXT NOT NULL,
        owner_id TEXT NOT NULL,
        role TEXT NOT NULL,
        ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
        artifact_id TEXT NOT NULL REFERENCES artifact(id),
        details TEXT,
        PRIMARY KEY(owner_kind, owner_id, role, ordinal)
    );
    CREATE TABLE checkpoint (
        id TEXT NOT NULL PRIMARY KEY,
        manifest_artifact_id TEXT NOT NULL REFERENCES artifact(id)
    );

    CREATE INDEX session_workspace_activity ON session(workspace_path, updated_at_ms DESC)
        WHERE deleted = 0;
    CREATE INDEX session_parent ON session(parent_id) WHERE parent_id IS NOT NULL;
    CREATE INDEX session_managed_root ON session(json_extract(purpose, '$.root_session_id'))
        WHERE deleted = 0;
    CREATE INDEX session_deleted ON session(id) WHERE deleted = 1;
    CREATE INDEX exchange_session_state ON exchange(session_id, state);
    CREATE UNIQUE INDEX exchange_summary_opening ON exchange_summary(opening_event_id);
    CREATE UNIQUE INDEX exchange_summary_closing ON exchange_summary(closing_event_id);
    CREATE INDEX event_session_observation ON session_event(session_id, kind, event_id)
        WHERE kind IN ('session_context_usage', 'session_auto_compaction');
    CREATE INDEX event_session_resume_checkpoint ON session_event(session_id, event_id)
        WHERE kind IN ('turn_finished', 'session_resume_checkpoint');
    CREATE INDEX event_session_configuration_effect ON session_event(session_id, event_id)
        WHERE kind IN ('configuration_effect_pending', 'configuration_effect_completed');
    CREATE INDEX event_task_notice_retired ON session_event(session_id, item_id, event_id)
        WHERE kind = 'task_timeline_retired';
    CREATE INDEX event_task_notice_change ON session_event(session_id, event_id)
        WHERE kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition');
    CREATE INDEX event_task_notice_owner ON session_event(session_id, exchange_id, event_id)
        WHERE kind = 'task_timeline' AND exchange_id IS NOT NULL;
    CREATE INDEX event_task_notice_item ON session_event(session_id, item_id, event_id)
        WHERE kind = 'task_timeline';
    CREATE UNIQUE INDEX event_task_start_identity ON session_event(session_id, item_id)
        WHERE kind = 'task_start_accepted' OR (kind = 'task_timeline' AND turn_id IS NOT NULL);
    CREATE INDEX event_task_terminal_disposition ON session_event(session_id, item_id, event_id)
        WHERE kind = 'task_terminal_disposition';
    CREATE INDEX event_exchange_opened ON session_event(session_id, event_id)
        WHERE kind = 'exchange_opened';
    CREATE UNIQUE INDEX event_exchange_opening_id ON session_event(exchange_id)
        WHERE kind = 'exchange_opened';
    CREATE UNIQUE INDEX event_exchange_ordinal ON session_event(
        session_id, json_extract(details, '$.ordinal')
    ) WHERE kind = 'exchange_opened';
    CREATE INDEX event_exchange_opening_prompt ON session_event(
        session_id, json_extract(details, '$.prompt_id'), event_id
    ) WHERE kind = 'exchange_opened' AND json_extract(details, '$.prompt_id') IS NOT NULL;
    CREATE INDEX event_exchange_generated_input ON session_event(session_id, item_id, event_id)
        WHERE kind = 'exchange_generated_input';
    CREATE INDEX event_transcript_root ON session_event(session_id, event_id)
        WHERE kind IN ('exchange_opened', 'compaction_started', 'compaction_finished', 'task_timeline')
            AND (kind = 'exchange_opened' OR exchange_id IS NULL);
    CREATE INDEX event_exchange_closed ON session_event(session_id, event_id)
        WHERE kind = 'exchange_closed';
    CREATE INDEX event_exchange_phase ON session_event(exchange_id, event_id)
        WHERE kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed');
    CREATE UNIQUE INDEX event_exchange_rollback ON session_event(exchange_id)
        WHERE kind = 'exchange_rolled_back';
    CREATE UNIQUE INDEX event_exchange_retraction ON session_event(exchange_id)
        WHERE kind = 'exchange_retracted';
    CREATE INDEX event_exchange_clock ON session_event(exchange_id, event_id)
        WHERE kind = 'exchange_clock_changed';
    CREATE INDEX event_exchange_checklist ON session_event(session_id, exchange_id, event_id)
        WHERE kind IN ('checklist_revised', 'tool_checklist_attributed');
    CREATE INDEX event_exchange_host_effect ON session_event(exchange_id, event_id)
        WHERE kind IN ('host_file_recorded', 'host_file_correlated');
    CREATE INDEX event_exchange_retry ON session_event(exchange_id, event_id)
        WHERE kind = 'provider_retry_changed';
    CREATE INDEX event_exchange_resume ON session_event(exchange_id, event_id)
        WHERE kind = 'exchange_resumed';
    CREATE INDEX event_exchange_resume_submission ON session_event(session_id, item_id, event_id)
        WHERE kind = 'exchange_resumed';
    CREATE INDEX event_exchange_wait ON session_event(exchange_id, item_id, event_id)
        WHERE kind = 'exchange_wait_changed';
    CREATE INDEX event_turn_kind ON session_event(turn_id, kind);
    CREATE UNIQUE INDEX event_turn_lifecycle ON session_event(turn_id, kind)
        WHERE kind IN ('turn_requested', 'turn_resolved', 'turn_finished');
    CREATE INDEX event_turn_requested ON session_event(exchange_id, event_id)
        WHERE kind = 'turn_requested';
    CREATE INDEX event_turn_finished ON session_event(exchange_id, event_id)
        WHERE kind = 'turn_finished';
    CREATE INDEX event_turn_timing ON session_event(turn_id, event_id)
        WHERE kind = 'turn_timing';
    CREATE INDEX event_exchange_native_start ON session_event(exchange_id, event_id)
        WHERE kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL;
    CREATE INDEX event_exchange_restart_access ON session_event(exchange_id, CAST(json_extract(details, '$.start_event_id') AS INTEGER))
        WHERE kind = 'turn_restart_access';
    CREATE UNIQUE INDEX event_turn_restart_access ON session_event(turn_id)
        WHERE kind = 'turn_restart_access';
    CREATE UNIQUE INDEX event_native_turn ON session_event(session_id, json_extract(details, '$.native_turn_id'))
        WHERE kind = 'turn_resolved';
    CREATE INDEX event_turn_usage ON session_event(turn_id, item_id, event_id)
        WHERE kind = 'turn_usage';
    CREATE INDEX event_exchange_accounting ON session_event(exchange_id, event_id)
        WHERE kind IN ('exchange_accounting_baseline', 'turn_usage', 'turn_collected');
    CREATE INDEX event_exchange_source_tail ON session_event(exchange_id, coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
        THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
        CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END, event_id)
        WHERE kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'delegation',
                       'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                       'compaction_started', 'compaction_finished', 'instruction_read', 'skill_read',
                       'implementation_report_recorded')
           OR (kind IN ('prompt_accepted', 'plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
    CREATE INDEX event_exchange_read ON session_event(exchange_id, event_id)
        WHERE kind IN ('instruction_read', 'skill_read');
    CREATE INDEX event_exchange_tool_opening ON session_event(exchange_id, event_id)
        WHERE kind = 'tool_opened';
    CREATE UNIQUE INDEX event_exchange_read_identity ON session_event(exchange_id, item_id)
        WHERE kind IN ('instruction_read', 'skill_read');
    CREATE INDEX event_display ON session_event(exchange_id, coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
        THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
        CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END, event_id)
        WHERE kind IN (
            'message_opened', 'commentary_opened', 'tool_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
            'question_opened', 'question_positioned', 'check_started', 'check_finished', 'compaction_started', 'compaction_finished', 'task_timeline',
            'instruction_read', 'skill_read', 'implementation_report_recorded', 'delegation'
        ) OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
    CREATE INDEX event_group_boundary ON session_event(exchange_id, coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
        THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
        CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END, event_id)
        WHERE kind IN ('commentary_opened', 'steering_confirmed', 'question_opened', 'question_positioned', 'turn_requested',
                       'implementation_report_recorded', 'delegation')
        OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
    CREATE INDEX event_implementation_report ON session_event(exchange_id, session_id, event_id)
        WHERE kind = 'implementation_report_recorded';
    CREATE UNIQUE INDEX event_implementation_report_turn ON session_event(turn_id)
        WHERE kind = 'implementation_report_recorded';
    CREATE UNIQUE INDEX event_steering_receipt ON session_event(item_id)
        WHERE kind = 'steering_confirmed';
    CREATE UNIQUE INDEX event_steering_source_slot ON session_event(item_id)
        WHERE kind = 'steering_source_slot';
    CREATE INDEX event_follow_up ON session_event(exchange_id, coalesce(CASE WHEN kind IN ('steering_confirmed', 'question_positioned')
        THEN CAST(json_extract(details, '$.source_event_id') AS INTEGER) END, event_id),
        CASE WHEN kind = 'steering_confirmed' AND json_extract(details, '$.before_source_event') = 1 THEN 0 ELSE 1 END, event_id)
        WHERE kind = 'steering_confirmed' AND json_extract(details, '$.follow_up_at_ms') IS NOT NULL;
    CREATE UNIQUE INDEX event_steering_adoption ON session_event(item_id)
        WHERE kind = 'steering_adopted';
    CREATE INDEX event_steering_source ON session_event(item_id, event_id)
        WHERE kind IN ('steering_adopted', 'steering_confirmed', 'steering_unconfirmed');
    CREATE INDEX event_steering_restart_binding ON session_event(item_id, event_id)
        WHERE kind = 'steering_restart_bound';
    CREATE UNIQUE INDEX event_steering_restart_receipt ON session_event(item_id)
        WHERE kind = 'steering_restart_consumed';
    CREATE UNIQUE INDEX event_native_item ON session_event(turn_id, json_extract(details, '$.native_item_id'))
        WHERE kind IN ('message_opened', 'commentary_opened', 'tool_opened');
    CREATE INDEX event_question_tool ON session_event(session_id, exchange_id, turn_id,
        json_extract(details, '$.tool_item_id'), event_id) WHERE kind = 'question_opened';
    CREATE UNIQUE INDEX event_question_position ON session_event(session_id, item_id)
        WHERE kind = 'question_positioned';
    CREATE INDEX event_tool_metadata ON session_event(session_id, item_id, event_id)
        WHERE kind IN ('tool_opened', 'tool_metadata_changed');
    CREATE INDEX event_tool_changes ON session_event(session_id, item_id, event_id)
        WHERE kind = 'tool_changes';
    CREATE INDEX event_file_change_paths ON session_event(session_id, exchange_id, item_id)
        WHERE kind = 'file_change_paths';
    CREATE INDEX event_tool_lifecycle ON session_event(session_id, item_id, event_id)
        WHERE kind IN ('tool_opened', 'tool_state_changed', 'tool_finished');
    CREATE INDEX event_tool_output ON session_event(session_id, item_id, event_id)
        WHERE kind = 'tool_output';
    CREATE UNIQUE INDEX event_tool_timeout ON session_event(exchange_id, item_id)
        WHERE kind = 'tool_timed_out';
    CREATE UNIQUE INDEX event_message_opening ON session_event(session_id, item_id)
        WHERE kind IN ('message_opened', 'commentary_opened');
    CREATE INDEX event_message_text ON session_event(session_id, item_id, event_id)
        WHERE kind = 'message_text';
    CREATE INDEX event_message_lifecycle ON session_event(session_id, item_id, event_id)
        WHERE kind IN ('message_finished', 'message_classified');
    CREATE INDEX event_stream ON session_event(stream_id) WHERE stream_id IS NOT NULL;
    CREATE INDEX event_exchange_recovery ON session_event(exchange_id, event_id)
        WHERE kind IN (
            'exchange_opened', 'exchange_finalizing', 'exchange_closed',
            'turn_requested', 'turn_resolved', 'turn_finished',
            'tool_opened', 'tool_state_changed', 'tool_finished'
        );
    CREATE INDEX event_question_session ON session_event(session_id, event_id)
        WHERE kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn');
    CREATE INDEX event_question_item ON session_event(session_id, item_id, event_id)
        WHERE kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn');
    CREATE INDEX event_question_batch ON session_event(session_id, json_extract(details, '$.batch_id'), event_id)
        WHERE kind = 'question_answered';
    CREATE INDEX event_delivery_session ON session_event(session_id, event_id)
        WHERE kind GLOB 'delivery_*';
    CREATE INDEX event_delivery_item ON session_event(session_id, item_id, event_id)
        WHERE kind GLOB 'delivery_*';
    CREATE INDEX event_delivery_acknowledged ON session_event(exchange_id, event_id)
        WHERE kind = 'delivery_acknowledged';
    CREATE INDEX event_check_result_delivery ON session_event(exchange_id, item_id, CAST(json_extract(details, '$.source_event_id') AS INTEGER))
        WHERE kind = 'check_result_delivered';
    CREATE INDEX event_queued_input_phase ON session_event(session_id, item_id, event_id)
        WHERE kind = 'queued_input_phase';
    CREATE INDEX event_queued_input_bound ON session_event(
        session_id, item_id, json_extract(details, '$.receipt'), event_id
    ) WHERE kind = 'queued_input_bound';
    CREATE INDEX event_checkpoint ON session_event(exchange_id, json_extract(details, '$.role'), event_id)
        WHERE kind = 'checkpoint_captured';
    CREATE INDEX event_compaction ON session_event(
        session_id, json_extract(details, '$.thread_id'), json_extract(details, '$.id'), event_id
    ) WHERE kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
    CREATE INDEX event_compaction_item ON session_event(session_id, item_id, event_id)
        WHERE kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
    CREATE INDEX event_exchange_compaction ON session_event(session_id, exchange_id, event_id)
        WHERE exchange_id IS NOT NULL AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
    CREATE INDEX event_root_compaction ON session_event(
        session_id, json_extract(details, '$.thread_id'), event_id
    ) WHERE exchange_id IS NULL AND kind IN ('compaction_started', 'compaction_finished');
    CREATE UNIQUE INDEX event_delegation_operation ON session_event(
        session_id, json_extract(details, '$.operation_id')
    ) WHERE kind = 'delegation';
    CREATE UNIQUE INDEX event_frozen_plan_revision ON session_event(
        session_id, item_id, json_extract(details, '$.revision')
    ) WHERE kind = 'plan_revision_frozen';
    CREATE INDEX event_status_question ON session_event(
        session_id, json_extract(details, '$.scope.workspace'), json_extract(details, '$.scope.base'), event_id
    ) WHERE kind = 'status_question_linked';
    CREATE UNIQUE INDEX event_status_question_input ON session_event(
        session_id, json_extract(details, '$.scope.workspace'), json_extract(details, '$.scope.base'), item_id
    ) WHERE kind = 'status_question_linked';
    CREATE INDEX content_chunk_character ON content_chunk(stream_id, character_offset);
    CREATE INDEX check_exchange_state ON "check"(exchange_id, state);
    CREATE UNIQUE INDEX event_check_lifecycle ON session_event(item_id, kind)
        WHERE kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished');
    CREATE INDEX event_check_admitted ON session_event(exchange_id, event_id)
        WHERE kind = 'check_admitted';
    CREATE INDEX delegation_parent_report ON delegation(parent_exchange_id, report_state);
    CREATE INDEX plan_session ON plan(session_id);
    CREATE INDEX event_plan_lifecycle ON session_event(session_id, event_id)
        WHERE kind = 'plan_lifecycle';
    CREATE UNIQUE INDEX event_plan_revision_anchor ON session_event(session_id, item_id)
        WHERE kind = 'plan_revision_anchored';
    CREATE INDEX prompt_active ON prompt(session_id, ordinal)
        WHERE state IN ('queued', 'sending', 'failed');
    CREATE INDEX artifact_reference_artifact ON artifact_reference(artifact_id);
    CREATE INDEX checkpoint_manifest ON checkpoint(manifest_artifact_id);
"#;

/// Create the schema and version marker together in a pristine database.
///
/// An already initialized database must pass the same validation as an existing
/// open. An incompatible database or failed initialization leaves schema and
/// version markers unchanged.
pub(super) fn initialize(connection: &mut Connection, version: u32) -> Result<()> {
    ensure!(
        (1..=i32::MAX.unsigned_abs()).contains(&version),
        "invalid Harness schema version {version}"
    );
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire Harness event schema initialization write lock")?;
    let (application, existing_version) = database_identity(&transaction)?;
    if application != 0 || existing_version != 0 || !schema_objects(&transaction)?.is_empty() {
        validate(&transaction, version)?;
    } else {
        transaction
            .execute_batch(SCHEMA)
            .context("create Harness event schema")?;
        transaction.pragma_update(None, "application_id", APPLICATION_ID)?;
        transaction.pragma_update(None, "user_version", version)?;
    }
    Ok(transaction.commit()?)
}

/// Check database identity, exact version, and required schema before admitting work.
///
/// This check also supports read-only connections and leaves the database unchanged
/// when the identity, version, or required structure is incompatible.
pub(super) fn validate(connection: &Connection, version: u32) -> Result<()> {
    let (application, existing_version) = database_identity(connection)?;
    ensure!(
        existing_version == i64::from(version),
        "Harness database schema version {existing_version} is incompatible with required version {version}"
    );
    ensure!(
        application == APPLICATION_ID,
        "Harness database has incompatible application ID {application:#x}"
    );

    static EXPECTED_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    let expected = EXPECTED_SCHEMA.get_or_init(|| {
        #[expect(
            clippy::disallowed_methods,
            reason = "compile the canonical DDL without opening user state"
        )]
        let reference = Connection::open_in_memory().expect("open in-memory schema reference");
        reference
            .execute_batch(SCHEMA)
            .expect("compile Harness schema");
        schema_objects(&reference).expect("read compiled Harness schema")
    });
    let actual = schema_objects(connection)?;
    for (object, definition) in expected.iter().rev() {
        ensure!(
            actual.get(object) == Some(definition),
            "Harness database schema {version} is incompatible. Required {} {} is missing or differs. Clear this state version with ForgeHistoryClear",
            object.0,
            object.1
        );
    }
    for object in actual.keys() {
        ensure!(
            object.0 == "index" || expected.contains_key(object),
            "Harness database schema {version} is incompatible. Unexpected {} {}. Clear this state version with ForgeHistoryClear",
            object.0,
            object.1
        );
    }
    Ok(())
}

type SchemaObjects = BTreeMap<(String, String), String>;

fn database_identity(connection: &Connection) -> Result<(i64, i64)> {
    let application = connection.pragma_query_value(None, "application_id", |row| row.get(0))?;
    let version = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
    Ok((application, version))
}

fn schema_objects(connection: &Connection) -> Result<SchemaObjects> {
    let mut statement = connection
        .prepare("SELECT type, name, sql FROM main.sqlite_schema WHERE name NOT GLOB 'sqlite_*'")?;
    Ok(statement
        .query_map([], |row| Ok(((row.get(0)?, row.get(1)?), row.get(2)?)))?
        .collect::<rusqlite::Result<_>>()?)
}

#[cfg(test)]
mod tests;
