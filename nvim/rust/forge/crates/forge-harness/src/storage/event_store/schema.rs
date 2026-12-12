use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;
/// SQLite revision within the current state directory.
pub(crate) const REVISION: u32 = 118;
const SCHEMA: &str = include_str!("schema.sql");

/// Initialize the current history schema and enable WAL for writers.
pub(in crate::storage) fn initialize_current(connection: &mut Connection) -> Result<()> {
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
pub(in crate::storage) fn validate_current(connection: &Connection) -> Result<()> {
    let version = REVISION;
    let (application, existing_version) = database_identity(connection)?;
    if existing_version > i64::from(version) {
        anyhow::bail!(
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

    validate_objects(connection)
}

/// Compile the canonical schema objects of a supported revision once per process.
fn canonical_objects() -> &'static SchemaObjects {
    static CURRENT_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    CURRENT_SCHEMA.get_or_init(|| {
        #[expect(
            clippy::disallowed_methods,
            reason = "compile the canonical DDL without opening user state"
        )]
        let reference = Connection::open_in_memory().expect("open in-memory schema reference");
        reference
            .execute_batch(SCHEMA)
            .expect("compile canonical Harness schema");
        schema_objects(&reference).expect("read compiled Harness schema")
    })
}

/// Compare SQL definitions rather than accepting a matching marker alone.
fn validate_objects(connection: &Connection) -> Result<()> {
    let version = REVISION;
    let expected = canonical_objects();
    let actual = schema_objects(connection)?;
    let remediation = " Clear this state version with ForgeHistoryClear";
    for (object, definition) in expected.iter().rev() {
        ensure!(
            actual.get(object) == Some(definition),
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

#[cfg(test)]
mod tests;
