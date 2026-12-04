use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior};

pub(super) const VERSION: i64 = super::state::VERSION as i64;
const APPLICATION: i64 = 0x464f5247;

/// Tables created atomically before a history database can be opened.
const REQUIRED_TABLES: &[&str] = &[
    "session_record",
    "setting_application",
    "session_setting_layer",
    "session_question_state",
    "session_question_record",
    "session_question_revision",
    "session_question_operation",
    "task_record",
    "exchange_record",
    "exchange_turn_address",
    "exchange_turn_header",
    "exchange_turn_item",
    "exchange_source_order",
    "exchange_source_node",
    "exchange_tool_location",
    "exchange_message",
    "exchange_message_chunk",
    "exchange_usage_report",
    "exchange_usage_completion",
    "exchange_usage_fingerprint",
    "exchange_tool_timing",
    "exchange_comment",
    "plan_record",
    "plan_lifecycle_record",
    "plan_execution_record",
    "plan_deviation_record",
    "plan_audit_record",
    "plan_resolution_record",
    "goal_record",
    "checkpoint_record",
    "prompt_history_record",
    "prompt_attachment_record",
    "agent_run_record",
    "observed_binding_unavailable",
    "observed_agent_record",
    "observed_pending_file",
    "observed_host_event",
    "observed_thread_event",
    "observed_exchange_record",
    "observed_item_record",
    "observed_item_chunk",
    "observed_source_node",
    "observed_tool_location",
    "observed_usage_report",
    "observed_usage_completion",
    "agent_task_record",
    "agent_message_record",
    "session_event_record",
    "status_question",
    "fork_history_record",
    "session_deletion",
    "tool_output_owner",
    "tool_output_chunk",
    "tool_output_summary",
    "tool_output_position",
    "command_receipt",
    "owner_command",
    "terminal_request",
    "owner_core_log",
    "owner_publication",
    "owner_publication_origin",
    "input_session",
    "input_operation",
    "input_submitted",
    "check_inbox_session",
    "check_inbox_operation",
    "check_inbox_submitted",
];

/// Serializes bootstrap pragmas across processes before SQLite can acquire its own write lock.
pub(crate) fn bootstrap_lock(root: &std::path::Path, name: &str) -> Result<std::fs::File> {
    exclusive_file_lock(
        &root.join(format!("{name}-schema.lock")),
        "database schema initialization",
    )
}

/// Hold an exclusive advisory lock on `path` across processes, waiting at most five seconds.
///
/// The returned file releases the lock when dropped. `purpose` names the protected operation in
/// errors so a busy lock reports what another process was doing.
pub(crate) fn exclusive_file_lock(path: &std::path::Path, purpose: &str) -> Result<std::fs::File> {
    let lock = std::fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(path)
        .with_context(|| format!("open {purpose} lock {}", path.display()))?;
    let started = std::time::Instant::now();
    loop {
        match lock.try_lock() {
            Ok(()) => return Ok(lock),
            Err(std::fs::TryLockError::WouldBlock)
                if started.elapsed() < std::time::Duration::from_secs(5) =>
            {
                #[expect(
                    clippy::disallowed_methods,
                    reason = "schema bootstrap polls a lock file held by another process, which offers no wake signal"
                )]
                std::thread::sleep(std::time::Duration::from_millis(10));
            }
            Err(std::fs::TryLockError::WouldBlock) => anyhow::bail!(
                "{purpose} lock {} remained busy after 5 seconds",
                path.display()
            ),
            Err(error) => {
                return Err(error).with_context(|| format!("acquire {purpose} lock"));
            }
        }
    }
}

/// Reject foreign, newer, and incomplete current schemas before any data or schema is changed.
pub(super) fn validate(connection: &Connection) -> Result<i64> {
    let application: i64 =
        connection.pragma_query_value(None, "application_id", |row| row.get(0))?;
    let version: i64 = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
    ensure!(
        application == 0 || application == APPLICATION,
        "database belongs to another application"
    );
    ensure!(
        version <= VERSION,
        "Harness database schema {version} is newer than supported schema {VERSION}; update Harness"
    );
    if application == 0 {
        let foreign: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%') AND NOT EXISTS(SELECT 1 FROM sqlite_master WHERE type='table' AND name='session_record')",
            [],
            |row| row.get(0),
        )?;
        ensure!(!foreign, "database belongs to another application");
    }
    if version == VERSION {
        let mut statement =
            connection.prepare("SELECT name FROM sqlite_master WHERE type='table'")?;
        let tables = statement
            .query_map([], |row| row.get::<_, String>(0))?
            .collect::<rusqlite::Result<std::collections::HashSet<_>>>()?;
        let missing: Vec<_> = REQUIRED_TABLES
            .iter()
            .copied()
            .filter(|table| !tables.contains(*table))
            .collect();
        ensure!(
            missing.is_empty(),
            "Harness database schema {VERSION} is incomplete: missing required tables: {}; clear this state version with ForgeHistoryClear",
            missing.join(", ")
        );
        validate_structure(connection)?;
        connection
            .prepare("SELECT session_id,format_version,revision,payload FROM session_question_state LIMIT 0")
            .context("Harness question schema is incompatible. Clear this state version with ForgeHistoryClear")?;
        let incompatible_questions: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_question_state WHERE format_version <> ?1)",
            [crate::question::FORMAT_VERSION],
            |row| row.get(0),
        )?;
        ensure!(
            !incompatible_questions,
            "Harness question state format is incompatible; clear this state version with ForgeHistoryClear"
        );
    }
    Ok(version)
}

/// Compare required SQL structures against the schema this executable creates.
fn validate_structure(connection: &Connection) -> Result<()> {
    static EXPECTED: std::sync::OnceLock<Vec<(String, String)>> = std::sync::OnceLock::new();
    let expected = EXPECTED.get_or_init(|| {
        #[expect(clippy::disallowed_methods, reason = "derive schema validation from the production initializer without opening user state")]
        let mut reference = Connection::open_in_memory().expect("in-memory schema connection must open");
        initialize(&mut reference).expect("compiled history schema must initialize");
        schema_objects(&reference).expect("compiled schema must be readable")
    });
    let actual = schema_objects(connection)?;
    for (name, definition) in expected {
        ensure!(
            actual
                .iter()
                .any(|(actual_name, actual_definition)| actual_name == name
                    && actual_definition == definition),
            "Harness required schema is incompatible: {name}; clear this state version with ForgeHistoryClear"
        );
    }
    Ok(())
}

/// Read table constraints and required indices without reading session payloads.
fn schema_objects(connection: &Connection) -> Result<Vec<(String, String)>> {
    Ok(connection.prepare("SELECT name,sql FROM sqlite_master WHERE type IN ('table','index') AND sql IS NOT NULL AND name NOT LIKE 'sqlite_%' ORDER BY name")?
        .query_map([], |row| Ok((row.get(0)?, row.get::<_, String>(1)?.split_whitespace().collect::<String>())))?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

/// Create the exact schema for this executable's disposable-state version.
pub(super) fn initialize(connection: &mut Connection) -> Result<()> {
    connection.pragma_update(None, "journal_mode", "WAL")?;
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire Harness schema initialization write lock")?;
    transaction.execute_batch(
        r#"
            CREATE TABLE setting_application (session_id TEXT PRIMARY KEY, payload TEXT NOT NULL);
            CREATE TABLE session_setting_layer (scope TEXT NOT NULL CHECK(scope='session'), identity TEXT NOT NULL, payload TEXT NOT NULL, PRIMARY KEY(scope,identity));
            CREATE TABLE IF NOT EXISTS session_record (
                id TEXT PRIMARY KEY,
                workspace TEXT NOT NULL,
                updated_at_ms INTEGER NOT NULL,
                payload TEXT NOT NULL
            );
            CREATE TABLE IF NOT EXISTS session_question_state (
                session_id TEXT PRIMARY KEY REFERENCES session_record(id) ON DELETE CASCADE,
                format_version INTEGER NOT NULL,
                revision INTEGER NOT NULL CHECK(revision > 0),
                payload TEXT NOT NULL
            );
            CREATE TABLE session_question_record (
                session_id TEXT NOT NULL REFERENCES session_question_state(session_id) ON DELETE CASCADE,
                question_id TEXT NOT NULL,
                exchange_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
                created_revision INTEGER NOT NULL CHECK(created_revision > 0),
                current_revision INTEGER NOT NULL CHECK(current_revision >= created_revision),
                PRIMARY KEY(session_id, question_id),
                UNIQUE(session_id, ordinal)
            );
            CREATE INDEX session_question_exchange ON session_question_record(session_id, exchange_id, ordinal);
            CREATE INDEX session_question_creation ON session_question_record(session_id, created_revision, ordinal);
            CREATE TABLE session_question_revision (
                session_id TEXT NOT NULL,
                question_id TEXT NOT NULL,
                revision INTEGER NOT NULL CHECK(revision > 0),
                payload TEXT NOT NULL,
                PRIMARY KEY(session_id, question_id, revision),
                FOREIGN KEY(session_id, question_id)
                    REFERENCES session_question_record(session_id, question_id) ON DELETE CASCADE
            );
            CREATE TABLE session_question_operation (
                session_id TEXT NOT NULL REFERENCES session_question_state(session_id) ON DELETE CASCADE,
                operation_id TEXT NOT NULL,
                request TEXT NOT NULL,
                revision INTEGER NOT NULL CHECK(revision > 0),
                PRIMARY KEY(session_id, operation_id)
            );
            CREATE TABLE IF NOT EXISTS task_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE INDEX IF NOT EXISTS session_workspace_activity
                ON session_record(workspace, updated_at_ms DESC);
            CREATE TABLE IF NOT EXISTS exchange_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                agent_id TEXT,
                ordinal INTEGER NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE,
                FOREIGN KEY(agent_id) REFERENCES agent_run_record(id) ON DELETE CASCADE
            );
            CREATE UNIQUE INDEX IF NOT EXISTS exchange_session_ordinal
                ON exchange_record(session_id, COALESCE(agent_id, ''), ordinal);
            CREATE TABLE IF NOT EXISTS exchange_comment (
                id TEXT PRIMARY KEY,
                interaction_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(interaction_id) REFERENCES exchange_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_lifecycle_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_execution_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_deviation_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_audit_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS plan_resolution_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS goal_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS checkpoint_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS prompt_history_record (
                id INTEGER PRIMARY KEY AUTOINCREMENT,
                text TEXT NOT NULL,
                created_at_ms INTEGER NOT NULL
            );
            CREATE TABLE IF NOT EXISTS prompt_attachment_record (
                history_id INTEGER PRIMARY KEY,
                payload TEXT NOT NULL,
                FOREIGN KEY(history_id) REFERENCES prompt_history_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS agent_run_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE agent_message_record (
                agent_id TEXT NOT NULL REFERENCES agent_run_record(id) ON DELETE CASCADE,
                id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal > 0),
                message TEXT NOT NULL,
                delivery TEXT NOT NULL CHECK(delivery IN ('queued', 'steered', 'attached')),
                task_id TEXT CHECK((delivery = 'attached') = (task_id IS NOT NULL)),
                created_at_ms INTEGER NOT NULL,
                PRIMARY KEY(agent_id, id),
                UNIQUE(agent_id, ordinal)
            );
            CREATE INDEX agent_message_attachment ON agent_message_record(agent_id, task_id)
                WHERE delivery = 'attached';
            CREATE TABLE IF NOT EXISTS observed_binding_unavailable (
                binding_id TEXT PRIMARY KEY
            );
            CREATE TABLE IF NOT EXISTS observed_agent_record (
                binding_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                pending_file_revision INTEGER NOT NULL DEFAULT 0 CHECK(pending_file_revision >= 0),
                PRIMARY KEY(binding_id,agent_id),
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE INDEX observed_session_agent ON observed_agent_record(session_id);
            CREATE TABLE observed_pending_file (
                ordinal INTEGER PRIMARY KEY,
                binding_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                invocation TEXT NOT NULL,
                call_id TEXT NOT NULL,
                native_item TEXT,
                payload TEXT NOT NULL,
                UNIQUE(binding_id, agent_id, invocation, call_id),
                FOREIGN KEY(binding_id, agent_id) REFERENCES observed_agent_record(binding_id, agent_id) ON DELETE CASCADE
            );
            CREATE INDEX observed_pending_file_source ON observed_pending_file(binding_id, agent_id, invocation, native_item);
            CREATE TABLE observed_thread_event (
                binding_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                sequence BLOB NOT NULL CHECK(typeof(sequence) = 'blob' AND length(sequence) = 8),
                payload TEXT NOT NULL,
                PRIMARY KEY(binding_id, agent_id, sequence),
                FOREIGN KEY(binding_id, agent_id) REFERENCES observed_agent_record(binding_id, agent_id) ON DELETE CASCADE
            );
            CREATE TABLE observed_host_event (
                binding_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
                invocation TEXT,
                payload TEXT NOT NULL,
                PRIMARY KEY(binding_id, agent_id, ordinal),
                FOREIGN KEY(binding_id, agent_id) REFERENCES observed_agent_record(binding_id, agent_id) ON DELETE CASCADE
            );
            CREATE INDEX observed_host_invocation ON observed_host_event(binding_id, agent_id, invocation, ordinal)
                WHERE invocation IS NOT NULL;
            CREATE TABLE observed_exchange_record (
                id TEXT PRIMARY KEY,
                binding_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal > 0),
                turn_id TEXT NOT NULL,
                invocation_thread TEXT NOT NULL,
                invocation_exchange TEXT NOT NULL,
                invocation_turn TEXT NOT NULL,
                native_thread TEXT NOT NULL,
                native_turn TEXT NOT NULL,
                turn_running INTEGER NOT NULL CHECK(turn_running IN (0, 1)),
                clock TEXT NOT NULL,
                elapsed_ms INTEGER NOT NULL CHECK(elapsed_ms >= 0),
                activity TEXT NOT NULL,
                accounting_fingerprint BLOB NOT NULL CHECK(typeof(accounting_fingerprint)='blob' AND length(accounting_fingerprint)=32),
                item_count INTEGER NOT NULL DEFAULT 0 CHECK(item_count >= 0),
                message_count INTEGER NOT NULL DEFAULT 0 CHECK(message_count >= 0 AND message_count <= item_count),
                source_count INTEGER NOT NULL DEFAULT 0 CHECK(source_count >= 0),
                payload TEXT NOT NULL,
                UNIQUE(binding_id, agent_id, ordinal),
                UNIQUE(binding_id, agent_id, native_thread, native_turn),
                FOREIGN KEY(binding_id, agent_id) REFERENCES observed_agent_record(binding_id, agent_id) ON DELETE CASCADE
            );
            CREATE TABLE observed_item_record (
                exchange_id TEXT NOT NULL,
                item_id TEXT NOT NULL,
                local_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
                kind TEXT NOT NULL CHECK(kind IN ('message', 'tool')),
                projection TEXT NOT NULL,
                execution TEXT,
                bytes INTEGER NOT NULL CHECK(bytes >= 0),
                characters INTEGER NOT NULL CHECK(characters >= 0),
                sequence INTEGER NOT NULL CHECK(sequence >= 0),
                digest TEXT,
                hash_state BLOB,
                timing_active INTEGER NOT NULL DEFAULT 0 CHECK(timing_active IN (0, 1) AND (kind = 'tool' OR timing_active = 0)),
                PRIMARY KEY(exchange_id, item_id),
                UNIQUE(exchange_id, ordinal),
                UNIQUE(exchange_id, kind, local_id),
                CHECK((kind = 'tool' AND execution IS NOT NULL AND digest IS NOT NULL AND hash_state IS NOT NULL)
                    OR (kind = 'message' AND execution IS NULL AND digest IS NULL AND hash_state IS NULL)),
                FOREIGN KEY(exchange_id) REFERENCES observed_exchange_record(id) ON DELETE CASCADE
            );
            CREATE INDEX observed_streaming_message ON observed_item_record(exchange_id, ordinal DESC)
                WHERE kind = 'message' AND json_extract(projection, '$.state') = 'streaming';
            CREATE INDEX observed_message_submission ON observed_item_record(exchange_id, json_extract(projection, '$.content.submission_id'))
                WHERE kind = 'message' AND json_type(projection, '$.content.submission_id') = 'text';
            CREATE INDEX observed_completed_response ON observed_item_record(exchange_id, ordinal DESC)
                WHERE kind = 'message' AND json_extract(projection, '$.content.classification.role') = 'response'
                    AND json_extract(projection, '$.has_visible_text') = 1 AND json_extract(projection, '$.state') = 'completed';
            CREATE INDEX observed_unsettled_tool ON observed_item_record(exchange_id, ordinal)
                WHERE kind = 'tool' AND (timing_active = 1 OR json_extract(projection, '$.state') = 'running');
            CREATE TABLE observed_item_chunk (
                exchange_id TEXT NOT NULL,
                item_id TEXT NOT NULL,
                byte_offset INTEGER NOT NULL CHECK(byte_offset >= 0),
                text TEXT NOT NULL CHECK(length(CAST(text AS BLOB)) > 0),
                PRIMARY KEY(exchange_id, item_id, byte_offset),
                FOREIGN KEY(exchange_id, item_id) REFERENCES observed_item_record(exchange_id, item_id) ON DELETE CASCADE
            );
            CREATE TABLE observed_source_node (
                exchange_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
                node_id TEXT NOT NULL,
                native_item_id TEXT,
                payload TEXT,
                boundary TEXT CHECK(boundary IN ('commentary', 'initial', 'barrier')),
                PRIMARY KEY(exchange_id, ordinal),
                UNIQUE(exchange_id, node_id),
                UNIQUE(exchange_id, native_item_id),
                CHECK((native_item_id IS NULL) <> (payload IS NULL)),
                FOREIGN KEY(exchange_id, native_item_id) REFERENCES observed_item_record(exchange_id, item_id) ON DELETE CASCADE,
                FOREIGN KEY(exchange_id) REFERENCES observed_exchange_record(id) ON DELETE CASCADE
            );
            CREATE INDEX observed_source_tool_boundary ON observed_source_node(exchange_id, ordinal DESC)
                WHERE boundary IS NOT NULL;
            CREATE TABLE observed_tool_location (
                exchange_id TEXT NOT NULL,
                item_id TEXT NOT NULL,
                anchor_node_id TEXT NOT NULL,
                kind TEXT NOT NULL CHECK(kind IN ('provider', 'initial')),
                group_ordinal INTEGER NOT NULL CHECK(group_ordinal >= 0),
                item_ordinal INTEGER NOT NULL CHECK(item_ordinal >= 0),
                PRIMARY KEY(exchange_id, item_id),
                UNIQUE(exchange_id, anchor_node_id, group_ordinal, item_ordinal),
                FOREIGN KEY(exchange_id, item_id) REFERENCES observed_item_record(exchange_id, item_id) ON DELETE CASCADE,
                FOREIGN KEY(exchange_id, anchor_node_id) REFERENCES observed_source_node(exchange_id, node_id) ON DELETE CASCADE
            );
            CREATE TABLE observed_usage_report (
                exchange_id TEXT NOT NULL REFERENCES observed_exchange_record(id) ON DELETE CASCADE,
                position INTEGER NOT NULL CHECK(position >= 0),
                report_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                PRIMARY KEY(exchange_id, position),
                UNIQUE(exchange_id, report_id)
            );
            CREATE TABLE observed_usage_completion (
                exchange_id TEXT PRIMARY KEY NOT NULL REFERENCES observed_exchange_record(id) ON DELETE CASCADE,
                reported_duration_ms TEXT
            );
            CREATE TABLE IF NOT EXISTS agent_task_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                operation_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE,
                FOREIGN KEY(agent_id) REFERENCES agent_run_record(id) ON DELETE CASCADE,
                FOREIGN KEY(id) REFERENCES exchange_record(id) ON DELETE CASCADE,
                UNIQUE(session_id, operation_id),
                UNIQUE(agent_id, ordinal)
            );

            CREATE TABLE IF NOT EXISTS session_event_record (
                id TEXT PRIMARY KEY,
                session_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS fork_history_record (
                session_id TEXT NOT NULL,
                ordinal INTEGER NOT NULL,
                payload TEXT NOT NULL,
                PRIMARY KEY(session_id, ordinal),
                FOREIGN KEY(session_id) REFERENCES session_record(id) ON DELETE CASCADE
            );
            CREATE TABLE IF NOT EXISTS status_question (
                session_id TEXT NOT NULL REFERENCES session_record(id) ON DELETE CASCADE,
                workspace TEXT NOT NULL,
                base TEXT NOT NULL,
                input_id TEXT NOT NULL,
                payload TEXT NOT NULL,
                PRIMARY KEY(session_id, workspace, base, input_id)
            );
            "#,
    )?;

    transaction.execute_batch(
        "CREATE TABLE IF NOT EXISTS session_deletion (session_id TEXT PRIMARY KEY REFERENCES session_record(id) ON DELETE CASCADE);
         CREATE INDEX IF NOT EXISTS task_session ON task_record(session_id);
         CREATE INDEX IF NOT EXISTS comment_exchange ON exchange_comment(interaction_id);
         CREATE INDEX IF NOT EXISTS plan_session ON plan_record(session_id);
         CREATE INDEX IF NOT EXISTS lifecycle_session ON plan_lifecycle_record(session_id);
         CREATE INDEX IF NOT EXISTS execution_session ON plan_execution_record(session_id);
         CREATE INDEX IF NOT EXISTS deviation_session ON plan_deviation_record(session_id);
         CREATE INDEX IF NOT EXISTS audit_session ON plan_audit_record(session_id);
         CREATE INDEX IF NOT EXISTS resolution_session ON plan_resolution_record(session_id);
         CREATE INDEX IF NOT EXISTS goal_session ON goal_record(session_id);
         CREATE INDEX IF NOT EXISTS checkpoint_session ON checkpoint_record(session_id);
         CREATE INDEX IF NOT EXISTS agent_session ON agent_run_record(session_id);
         CREATE INDEX IF NOT EXISTS agent_task_session ON agent_task_record(session_id);
         CREATE INDEX IF NOT EXISTS event_session ON session_event_record(session_id);"
    )?;
    super::tool_output::initialize(&transaction)?;
    super::history_message::initialize(&transaction)?;
    super::history_order::initialize(&transaction)?;
    super::history_compaction::initialize(&transaction)?;
    super::history_usage::initialize(&transaction)?;
    initialize_query_indexes(&transaction)?;
    initialize_commands(&transaction)?;
    initialize_owner_commands(&transaction)?;
    transaction.pragma_update(None, "application_id", APPLICATION)?;
    transaction.pragma_update(None, "user_version", VERSION)?;
    transaction.commit()?;
    Ok(())
}

fn initialize_query_indexes(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE INDEX IF NOT EXISTS exchange_session_agent_order ON exchange_record(session_id,agent_id,ordinal);
         CREATE INDEX IF NOT EXISTS exchange_agent_order ON exchange_record(agent_id,ordinal);
         CREATE INDEX IF NOT EXISTS exchange_state_order ON exchange_record(session_id,agent_id,json_extract(payload,'$.state'),ordinal);
         CREATE INDEX IF NOT EXISTS execution_plan_order ON plan_execution_record(session_id,json_extract(payload,'$.plan_id'));
         DROP INDEX IF EXISTS exchange_execution_order;
         DROP INDEX IF EXISTS task_session_updated;")?;
    Ok(())
}

fn initialize_commands(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE IF NOT EXISTS command_receipt (
        session_id TEXT NOT NULL REFERENCES session_record(id) ON DELETE CASCADE,
        id TEXT NOT NULL,
        request TEXT NOT NULL,
        result TEXT NOT NULL,
        PRIMARY KEY(session_id,id)
    );",
    )?;
    Ok(())
}

/// Keep command outcomes and accepted input in one SQLite commit boundary.
fn initialize_owner_commands(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE IF NOT EXISTS owner_command (
            session_id TEXT NOT NULL,
            id TEXT NOT NULL,
            sequence INTEGER NOT NULL CHECK(sequence > 0),
            request TEXT NOT NULL,
            state TEXT NOT NULL,
            PRIMARY KEY(session_id,id),
            UNIQUE(session_id,sequence)
        );
        CREATE TABLE IF NOT EXISTS terminal_request(
            task_id TEXT,
            session_id TEXT NOT NULL REFERENCES session_record(id) ON DELETE CASCADE,
            id TEXT NOT NULL,
            intent TEXT NOT NULL,
            disposition TEXT NOT NULL,
            PRIMARY KEY(session_id,id)
        );
        CREATE TABLE IF NOT EXISTS owner_core_log(
            session_id TEXT NOT NULL REFERENCES session_record(id) ON DELETE CASCADE,
            sequence INTEGER NOT NULL CHECK(sequence > 0),
            record TEXT NOT NULL,
            PRIMARY KEY(session_id,sequence)
        );
        CREATE TABLE IF NOT EXISTS owner_publication(
            session_id TEXT NOT NULL REFERENCES session_record(id) ON DELETE CASCADE,
            sequence INTEGER NOT NULL CHECK(sequence > 0),
            event TEXT NOT NULL,state TEXT NOT NULL,
            PRIMARY KEY(session_id,sequence)
        );
        CREATE TABLE IF NOT EXISTS owner_publication_origin(
            session_id TEXT NOT NULL,origin TEXT NOT NULL,sequence INTEGER NOT NULL,
            PRIMARY KEY(session_id,origin),
            FOREIGN KEY(session_id,sequence) REFERENCES owner_publication(session_id,sequence) ON DELETE CASCADE
        );
        CREATE TABLE IF NOT EXISTS input_session(session_id TEXT PRIMARY KEY,payload TEXT NOT NULL);
        CREATE TABLE IF NOT EXISTS check_inbox_session(session_id TEXT PRIMARY KEY,payload TEXT NOT NULL);
        CREATE TABLE IF NOT EXISTS check_inbox_operation(session_id TEXT NOT NULL,id TEXT NOT NULL,request TEXT NOT NULL,payload TEXT NOT NULL,PRIMARY KEY(session_id,id));
        CREATE TABLE IF NOT EXISTS check_inbox_submitted(session_id TEXT NOT NULL,id TEXT NOT NULL,PRIMARY KEY(session_id,id));
        CREATE TABLE IF NOT EXISTS input_operation(
            session_id TEXT NOT NULL,id TEXT NOT NULL,request TEXT NOT NULL,payload TEXT NOT NULL,
            PRIMARY KEY(session_id,id)
        );
        CREATE TABLE IF NOT EXISTS input_submitted(
            session_id TEXT NOT NULL,id TEXT NOT NULL,PRIMARY KEY(session_id,id)
        );",
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every bootstrap table must participate in the early compatibility check.
    #[test]
    fn required_tables_match_initialized_schema() -> Result<()> {
        #[expect(
            clippy::disallowed_methods,
            reason = "isolated schema fixture has no history files"
        )]
        let mut connection = Connection::open_in_memory()?;
        initialize(&mut connection)?;
        let mut query = connection.prepare(
            "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' ORDER BY name",
        )?;
        let actual = query
            .query_map([], |row| row.get::<_, String>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        let mut required = REQUIRED_TABLES.to_vec();
        required.sort_unstable();
        assert_eq!(actual, required);
        assert_eq!(validate(&connection)?, VERSION);
        Ok(())
    }
}
