use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;
/// SQLite revision within the current state directory.
pub const REVISION: u32 = 123;
const SCHEMA: &str = include_str!("schema.sql");
const AGENT_LINE_COUNTS_FROM_REVISION: i64 = 122;
const ADD_AGENT_LINE_COUNTS: &str = "
    ALTER TABLE agent ADD COLUMN file_added_line_count INTEGER;
    ALTER TABLE agent ADD COLUMN file_deleted_line_count INTEGER;";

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

/// Identify the one older revision supported for startup migration.
pub(super) fn needs_migration(connection: &Connection) -> Result<bool> {
    Ok(database_identity(connection)? == (APPLICATION_ID, AGENT_LINE_COUNTS_FROM_REVISION))
}

/// Append nullable child line counts while the writable opener holds the exclusive state lease.
pub(super) fn migrate(connection: &mut Connection) -> Result<()> {
    let transaction = connection
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .context("acquire Harness history migration write lock")?;
    if !needs_migration(&transaction)? {
        validate_current(&transaction)?;
        return Ok(transaction.commit()?);
    }

    transaction
        .execute_batch(ADD_AGENT_LINE_COUNTS)
        .context("add agent line counts to Harness history")?;
    validate_objects(&transaction, REVISION)?;
    validate_foreign_keys(&transaction)?;
    transaction.pragma_update(None, "user_version", REVISION)?;
    Ok(transaction.commit()?)
}

fn validate_foreign_keys(connection: &Connection) -> Result<()> {
    let mut statement = connection.prepare("PRAGMA main.foreign_key_check")?;
    let mut rows = statement.query([])?;
    if let Some(row) = rows.next()? {
        let table: String = row.get(0)?;
        let parent: String = row.get(2)?;
        crate::bail!(
            "Harness history migration found a foreign key violation from {table} to {parent}"
        );
    }
    Ok(())
}

/// Compile the single supported layout once, independently of the database being opened.
#[expect(
    clippy::disallowed_methods,
    reason = "This isolated schema reference must never open a user's history database"
)]
fn canonical_objects() -> &'static SchemaObjects {
    static CURRENT: OnceLock<SchemaObjects> = OnceLock::new();
    CURRENT.get_or_init(|| {
        let reference = Connection::open_in_memory().expect("open history schema reference");
        reference
            .execute_batch(SCHEMA)
            .expect("compile current history layout");
        schema_objects(&reference).expect("read current history layout")
    })
}

fn validate_objects(connection: &Connection, version: u32) -> Result<()> {
    let expected = canonical_objects();
    let actual = schema_objects(connection)?;
    let remediation = " Clear this state version with ForgeHistoryClear";
    for object in expected.keys().rev() {
        ensure!(
            actual.get(object) == expected.get(object),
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
