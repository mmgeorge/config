use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;
/// SQLite revision within the current state directory.
pub const REVISION: u32 = 119;
const AGENT_SUMMARY_REVISION: u32 = 118;
const SCHEMA: &str = include_str!("schema.sql");
const AGENT_SUMMARY_COLUMNS: [&str; 13] = [
    "agent_completed_count",
    "agent_failed_count",
    "agent_cancelled_count",
    "agent_interrupted_count",
    "agent_elapsed_ms",
    "agent_tool_count",
    "agent_tool_success_count",
    "agent_tool_denial_count",
    "agent_tool_duration_ms",
    "agent_token_input_count",
    "agent_token_cached_input_count",
    "agent_token_output_count",
    "agent_file_changed_count",
];

/// Initialize the current history schema and enable WAL for writers.
pub fn initialize_current(connection: &mut Connection) -> Result<()> {
    initialize(connection)?;
    connection.pragma_update(None, "journal_mode", "WAL")?;
    Ok(())
}

/// Create the schema and version marker together in a pristine database.
///
/// An already initialized database must pass the same validation as an existing
/// open. An incompatible database or failed initialization leaves schema and
/// version markers unchanged.
pub(super) fn initialize(connection: &mut Connection) -> Result<()> {
    if database_identity(connection)? != (0, 0) {
        return validate_current(connection);
    }
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire Harness history schema initialization write lock")?;
    let (application, existing_version) = database_identity(&transaction)?;
    if application != 0 || existing_version != 0 || !schema_objects(&transaction)?.is_empty() {
        validate_current(&transaction)?;
    } else {
        transaction
            .execute_batch(SCHEMA)
            .context("create Harness history schema")?;
        transaction.pragma_update(None, "application_id", APPLICATION_ID)?;
        transaction.pragma_update(None, "user_version", REVISION)?;
    }
    Ok(transaction.commit()?)
}

/// Check database identity, exact version, and required schema before admitting work.
///
/// This check also supports read-only connections and leaves the database unchanged
/// when the identity, version, or required structure is incompatible.
pub fn validate_current(connection: &Connection) -> Result<()> {
    let version = REVISION;
    let (application, existing_version) = database_identity(connection)?;
    if existing_version > i64::from(version) {
        crate::bail!(
            "Harness database schema version {existing_version} is incompatible with required version {version}. Open history with a newer Forge build"
        );
    }
    ensure!(
        existing_version == i64::from(version),
        "Harness database schema version {existing_version} is incompatible with required version {version}"
    );
    ensure!(
        application == APPLICATION_ID,
        "Harness database has incompatible application ID {application:#x}"
    );

    validate_objects(connection, REVISION)
}

/// Report whether a writable open must acquire an exclusive lease before migration.
pub(super) fn migration_required(connection: &Connection) -> Result<bool> {
    let (application, version) = database_identity(connection)?;
    if version == i64::from(AGENT_SUMMARY_REVISION) {
        ensure!(
            application == APPLICATION_ID,
            "Harness database has incompatible application ID {application:#x}"
        );
        return Ok(true);
    }
    Ok(false)
}

/// Upgrade the one explicitly supported prior revision inside its state lease.
pub(super) fn migrate_current(connection: &mut Connection) -> Result<()> {
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire exclusive Harness history migration transaction")?;
    let (application, version) = database_identity(&transaction)?;
    ensure!(
        application == APPLICATION_ID,
        "Harness database has incompatible application ID {application:#x}"
    );
    ensure!(
        version == i64::from(AGENT_SUMMARY_REVISION),
        "Harness database schema revision changed before migration"
    );
    validate_objects(&transaction, AGENT_SUMMARY_REVISION)?;

    add_agent_summary_columns(&transaction)?;
    transaction.pragma_update(None, "user_version", REVISION)?;
    validate_current(&transaction)?;
    let mut violations = transaction.prepare("PRAGMA foreign_key_check")?;
    ensure!(
        violations.query([])?.next()?.is_none(),
        "Harness history migration produced foreign key violations"
    );
    drop(violations);
    transaction
        .commit()
        .context("commit Harness history schema migration")
}

/// Compile the canonical schema objects for one supported revision once per process.
fn canonical_objects(revision: u32) -> &'static SchemaObjects {
    if revision == AGENT_SUMMARY_REVISION {
        return canonical_agent_summary_input_objects();
    }
    canonical_current_objects()
}

fn canonical_current_objects() -> &'static SchemaObjects {
    static CURRENT_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    CURRENT_SCHEMA.get_or_init(|| compile_schema_objects(SCHEMA))
}

fn canonical_agent_summary_input_objects() -> &'static SchemaObjects {
    static PREVIOUS_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    PREVIOUS_SCHEMA.get_or_init(|| compile_schema_objects(legacy_schema()))
}

fn canonical_agent_summary_migrated_objects() -> &'static SchemaObjects {
    static MIGRATED_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    MIGRATED_SCHEMA.get_or_init(|| {
        #[expect(
            clippy::disallowed_methods,
            reason = "compile the migrated canonical schema without opening user state"
        )]
        let reference = Connection::open_in_memory().expect("open in-memory schema reference");
        reference
            .execute_batch(legacy_schema())
            .expect("compile prior Harness schema");
        add_agent_summary_columns(&reference).expect("append canonical agent summary columns");
        schema_objects(&reference).expect("read migrated canonical Harness schema")
    })
}

fn legacy_schema() -> &'static str {
    static LEGACY_SCHEMA: OnceLock<String> = OnceLock::new();
    LEGACY_SCHEMA
        .get_or_init(|| {
            let mut schema = String::with_capacity(SCHEMA.len());
            let mut removed = [false; AGENT_SUMMARY_COLUMNS.len()];
            for line in SCHEMA.split_inclusive('\n') {
                let definition = line.trim();
                let column = AGENT_SUMMARY_COLUMNS
                    .iter()
                    .position(|column| definition.strip_prefix(*column) == Some(" INTEGER,"));
                if let Some(index) = column {
                    assert!(!removed[index], "duplicate agent summary column");
                    removed[index] = true;
                } else {
                    schema.push_str(line);
                }
            }
            assert!(
                removed.into_iter().all(|removed| removed),
                "current schema is missing an agent summary column"
            );
            schema
        })
        .as_str()
}

fn add_agent_summary_columns(connection: &Connection) -> rusqlite::Result<()> {
    for column in AGENT_SUMMARY_COLUMNS {
        connection.execute_batch(&format!(
            "ALTER TABLE exchange_summary ADD COLUMN {column} INTEGER;"
        ))?;
    }
    Ok(())
}

fn compile_schema_objects(schema: &str) -> SchemaObjects {
    #[expect(
        clippy::disallowed_methods,
        reason = "compile canonical DDL without opening user state"
    )]
    let reference = Connection::open_in_memory().expect("open in-memory schema reference");
    reference
        .execute_batch(schema)
        .expect("compile canonical Harness schema");
    schema_objects(&reference).expect("read compiled Harness schema")
}

/// Compare SQL definitions rather than accepting a matching marker alone.
fn validate_objects(connection: &Connection, version: u32) -> Result<()> {
    let expected = canonical_objects(version);
    let actual = schema_objects(connection)?;
    let migrated = (version == REVISION).then(canonical_agent_summary_migrated_objects);
    let remediation = " Clear this state version with ForgeHistoryClear";
    for (object, definition) in expected.iter().rev() {
        ensure!(
            actual.get(object) == Some(definition)
                || migrated.is_some_and(|migrated| migrated.get(object) == actual.get(object)),
            "Harness database schema {version} is incompatible. Required {} {} is missing or differs.{remediation}",
            object.0,
            object.1
        );
    }
    for object in actual.keys() {
        ensure!(
            object.0 == "index" || expected.contains_key(object),
            "Harness database schema {version} is incompatible. Unexpected {} {}.{remediation}",
            object.0,
            object.1
        );
    }
    Ok(())
}

type SchemaObjects = BTreeMap<(String, String), String>;

/// Read history's application and revision markers without writing them.
fn database_identity(connection: &Connection) -> Result<(i64, i64)> {
    let application = connection.pragma_query_value(None, "application_id", |row| row.get(0))?;
    let version = connection.pragma_query_value(None, "user_version", |row| row.get(0))?;
    Ok((application, version))
}

/// Read application-owned schema definitions, excluding SQLite's bookkeeping.
fn schema_objects(connection: &Connection) -> Result<SchemaObjects> {
    let mut statement = connection
        .prepare("SELECT type, name, sql FROM main.sqlite_schema WHERE name NOT GLOB 'sqlite_*'")?;
    Ok(statement
        .query_map([], |row| Ok(((row.get(0)?, row.get(1)?), row.get(2)?)))?
        .collect::<rusqlite::Result<_>>()?)
}
