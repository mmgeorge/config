use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;
/// SQLite revision within the current state directory.
pub const REVISION: u32 = 121;
const BEFORE_AGENT_SUMMARY: u32 = 118;
const BEFORE_EDIT_SUMMARY: u32 = 119;
const BEFORE_WORKSPACE_PROVENANCE: u32 = 120;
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
const EDIT_SUMMARY_COLUMNS: [&str; 5] = [
    "edit_file_count INTEGER",
    "edit_added_line_count INTEGER",
    "edit_deleted_line_count INTEGER",
    "edit_object_id TEXT",
    "edit_comparison TEXT",
];

type SchemaObjects = BTreeMap<(String, String), String>;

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
    if migration_input(version).is_some() {
        ensure!(
            application == APPLICATION_ID,
            "Harness database has incompatible application ID {application:#x}"
        );
        return Ok(true);
    }
    Ok(false)
}

/// Upgrade a validated prior revision inside its exclusive state lease.
pub(super) fn migrate_current(connection: &mut Connection) -> Result<()> {
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire exclusive Harness history migration transaction")?;
    let (application, version) = database_identity(&transaction)?;
    ensure!(
        application == APPLICATION_ID,
        "Harness database has incompatible application ID {application:#x}"
    );
    let revision = migration_input(version)
        .context("Harness database schema revision changed before migration")?;
    validate_objects(&transaction, revision)?;
    upgrade(&transaction, revision, REVISION)?;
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

fn migration_input(version: i64) -> Option<u32> {
    u32::try_from(version)
        .ok()
        .filter(|revision| {
            matches!(
                *revision,
                BEFORE_AGENT_SUMMARY | BEFORE_EDIT_SUMMARY | BEFORE_WORKSPACE_PROVENANCE
            )
        })
}

fn upgrade(connection: &Connection, from: u32, to: u32) -> rusqlite::Result<()> {
    if from == BEFORE_AGENT_SUMMARY && to > BEFORE_AGENT_SUMMARY {
        for column in AGENT_SUMMARY_COLUMNS {
            connection.execute_batch(&format!(
                "ALTER TABLE exchange_summary ADD COLUMN {column} INTEGER"
            ))?;
        }
    }
    if from <= BEFORE_EDIT_SUMMARY && to > BEFORE_EDIT_SUMMARY {
        for column in EDIT_SUMMARY_COLUMNS {
            connection.execute_batch(&format!(
                "ALTER TABLE exchange_summary ADD COLUMN {column}"
            ))?;
        }
    }
    if from <= BEFORE_WORKSPACE_PROVENANCE && to > BEFORE_WORKSPACE_PROVENANCE {
        connection.execute_batch(
            "ALTER TABLE session ADD COLUMN repository_id TEXT;
             ALTER TABLE exchange ADD COLUMN workspace_path TEXT;
             ALTER TABLE exchange ADD COLUMN repository_id TEXT;",
        )?;
    }
    Ok(())
}

/// SQLite appends columns before table constraints with different whitespace than
/// the fresh schema. Accept only layouts produced by an actual supported upgrade.
fn canonical_objects(revision: u32) -> &'static [SchemaObjects] {
    static ORIGINAL: OnceLock<Vec<SchemaObjects>> = OnceLock::new();
    static AGENT: OnceLock<Vec<SchemaObjects>> = OnceLock::new();
    static EDIT: OnceLock<Vec<SchemaObjects>> = OnceLock::new();
    static CURRENT: OnceLock<Vec<SchemaObjects>> = OnceLock::new();
    let layouts = match revision {
        BEFORE_AGENT_SUMMARY => &ORIGINAL,
        BEFORE_EDIT_SUMMARY => &AGENT,
        BEFORE_WORKSPACE_PROVENANCE => &EDIT,
        REVISION => &CURRENT,
        _ => unreachable!("only validated revisions have a canonical schema"),
    };
    layouts.get_or_init(|| {
        [
            REVISION,
            BEFORE_WORKSPACE_PROVENANCE,
            BEFORE_EDIT_SUMMARY,
            BEFORE_AGENT_SUMMARY,
        ]
            .into_iter()
            .filter(|original| *original <= revision)
            .map(|original| compile_schema_objects(original, revision))
            .collect()
    })
}

fn compile_schema_objects(original: u32, revision: u32) -> SchemaObjects {
    #[expect(
        clippy::disallowed_methods,
        reason = "compile canonical DDL without opening user state"
    )]
    let reference = Connection::open_in_memory().expect("open in-memory schema reference");
    let mut schema = String::with_capacity(SCHEMA.len());
    for line in SCHEMA.split_inclusive('\n') {
        let definition = line.trim();
        if original <= BEFORE_WORKSPACE_PROVENANCE
            && matches!(definition, "workspace_path TEXT," | "repository_id TEXT,")
        {
            continue;
        }
        if original == BEFORE_AGENT_SUMMARY
            && definition.strip_suffix(" INTEGER,").is_some_and(|name| AGENT_SUMMARY_COLUMNS.contains(&name))
        {
            continue;
        }
        if original <= BEFORE_EDIT_SUMMARY
            && definition.strip_suffix(',').is_some_and(|column| EDIT_SUMMARY_COLUMNS.contains(&column))
        {
            continue;
        }
        schema.push_str(line);
    }
    reference.execute_batch(&schema).expect("compile canonical Harness schema");
    upgrade(&reference, original, revision).expect("compile migrated history layout");
    schema_objects(&reference).expect("read compiled Harness schema")
}

/// Compare SQL definitions rather than accepting a matching marker alone.
fn validate_objects(connection: &Connection, version: u32) -> Result<()> {
    let layouts = canonical_objects(version);
    let expected = &layouts[0];
    let actual = schema_objects(connection)?;
    let remediation = " Clear this state version with ForgeHistoryClear";
    for object in expected.keys().rev() {
        ensure!(
            actual.get(object).is_some_and(|definition| {
                layouts.iter().any(|layout| layout.get(object) == Some(definition))
            }),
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
