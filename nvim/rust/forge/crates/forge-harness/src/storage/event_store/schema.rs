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

const SCHEMA: &str = include_str!("schema_v110.sql");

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
        .context("acquire Harness history schema initialization write lock")?;
    let (application, existing_version) = database_identity(&transaction)?;
    if application != 0 || existing_version != 0 || !schema_objects(&transaction)?.is_empty() {
        validate(&transaction, version)?;
    } else {
        transaction
            .execute_batch(SCHEMA)
            .context("create Harness history schema")?;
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
