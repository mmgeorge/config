use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior};
use std::{collections::BTreeMap, sync::OnceLock};

const APPLICATION_ID: i64 = 0x464f5247;
/// SQLite revision within the current state directory.
pub(crate) const REVISION: u32 = 117;
const PREVIOUS_REVISION: u32 = 116;
const SCHEMA: &str = include_str!("schema.sql");
const PREVIOUS_SCHEMA: &str = include_str!("schema_v116.sql");

/// Identify the supported migration without touching the database.
pub(in crate::storage) fn migration_needed(connection: &Connection) -> Result<bool> {
    let (application, revision) = database_identity(connection)?;
    Ok(application == APPLICATION_ID && revision == i64::from(PREVIOUS_REVISION))
}

/// Rebuild every table whose definition changed since the previous revision, under the
/// exclusive state lease.
///
/// A rebuilt table keeps every retained row: the copy names the previous revision's columns,
/// and a column the current revision adds takes its declared default. Revision 117 adds the
/// nullable `rolled_back_at_ms` timestamp to `exchange`.
pub(in crate::storage) fn migrate(connection: &mut Connection) -> Result<()> {
    if !migration_needed(connection)? {
        return validate_current(connection);
    }

    // Dropping an old table must not cascade through referencing tables.
    // This connection is dedicated to migration and closes before runtime admission.
    connection.pragma_update(None, "foreign_keys", "OFF")?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    validate(&transaction, PREVIOUS_REVISION)?;
    let previous = canonical_objects(PREVIOUS_REVISION)?;
    let current = canonical_objects(REVISION)?;
    // SQLite validates views during `ALTER TABLE ... RENAME TO`, so drop views referencing rebuilt
    // tables before rebuilding and recreate them from the current schema afterward.
    for (kind, view) in previous.keys() {
        if kind == "view" {
            transaction.execute_batch(&format!("DROP VIEW IF EXISTS \"{view}\";"))?;
        }
    }
    for ((kind, table), definition) in current {
        if kind != "table" || previous.get(&(kind.clone(), table.clone())) == Some(definition) {
            continue;
        }
        rebuild_table(&transaction, table, definition)?;
    }
    for ((kind, _), definition) in current {
        if kind == "view" {
            transaction.execute_batch(definition)?;
        }
    }
    validate_objects(&transaction, REVISION)?;
    let mut statement = transaction.prepare("PRAGMA foreign_key_check")?;
    if let Some(row) = statement.query([])?.next()? {
        anyhow::bail!(
            "foreign key violation in {} row {:?} referencing {}",
            row.get::<_, String>(0)?,
            row.get::<_, Option<i64>>(1)?,
            row.get::<_, String>(2)?
        );
    }
    drop(statement);
    transaction.pragma_update(None, "user_version", REVISION)?;
    transaction.commit()?;
    Ok(())
}

/// Initialize the current history schema and enable WAL for writers.
pub(in crate::storage) fn initialize_current(connection: &mut Connection) -> Result<()> {
    initialize(connection)?;
    connection.pragma_update(None, "journal_mode", "WAL")?;
    Ok(())
}

/// Verify that a reader opened the current history schema.
pub(in crate::storage) fn validate_current(connection: &Connection) -> Result<()> {
    validate(connection, REVISION)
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
pub(super) fn validate(connection: &Connection, version: u32) -> Result<()> {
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

    validate_objects(connection, version)
}

/// Compile the canonical schema objects of a supported revision once per process.
fn canonical_objects(version: u32) -> Result<&'static SchemaObjects> {
    static CURRENT_SCHEMA: OnceLock<SchemaObjects> = OnceLock::new();
    static PREVIOUS_OBJECTS: OnceLock<SchemaObjects> = OnceLock::new();
    let (objects, schema) = match version {
        REVISION => (&CURRENT_SCHEMA, SCHEMA),
        PREVIOUS_REVISION => (&PREVIOUS_OBJECTS, PREVIOUS_SCHEMA),
        _ => anyhow::bail!("no canonical history schema for revision {version}"),
    };
    Ok(objects.get_or_init(|| {
        #[expect(
            clippy::disallowed_methods,
            reason = "compile the canonical DDL without opening user state"
        )]
        let reference = Connection::open_in_memory().expect("open in-memory schema reference");
        reference
            .execute_batch(schema)
            .expect("compile canonical Harness schema");
        schema_objects(&reference).expect("read compiled Harness schema")
    }))
}

/// Replace one table with its current definition, copying the columns both revisions share.
///
/// SQLite records the renamed table as `CREATE TABLE "name"`, so the current schema spells
/// every rebuilt table that way and a fresh database compiles to the same definition.
fn rebuild_table(transaction: &Connection, table: &str, definition: &str) -> Result<()> {
    let prefix = format!("CREATE TABLE \"{table}\"");
    let body = definition
        .strip_prefix(&prefix)
        .with_context(|| format!("current {table} definition must start with {prefix}"))?;
    let indexes = {
        let mut statement = transaction.prepare(
            "SELECT sql FROM sqlite_schema WHERE type = 'index' AND tbl_name = ?1 AND sql IS NOT NULL",
        )?;
        statement
            .query_map([table], |row| row.get::<_, String>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?
    };
    let columns = {
        let mut statement = transaction.prepare("SELECT name FROM pragma_table_info(?1)")?;
        statement
            .query_map([table], |row| row.get::<_, String>(0))?
            .map(|name| name.map(|name| format!("\"{name}\"")))
            .collect::<rusqlite::Result<Vec<_>>>()?
            .join(", ")
    };
    let staging = format!("{table}_migration");
    transaction.execute_batch(&format!(
        "CREATE TABLE \"{staging}\"{body};
         INSERT INTO \"{staging}\" ({columns}) SELECT {columns} FROM \"{table}\";
         DROP TABLE \"{table}\";
         ALTER TABLE \"{staging}\" RENAME TO \"{table}\";"
    ))?;
    for index in indexes {
        transaction.execute_batch(&index)?;
    }
    Ok(())
}

/// Compare SQL definitions rather than accepting a matching marker alone.
fn validate_objects(connection: &Connection, version: u32) -> Result<()> {
    let expected = canonical_objects(version)?;
    let actual = schema_objects(connection)?;
    let remediation = if version == REVISION {
        " Clear this state version with ForgeHistoryClear"
    } else {
        ""
    };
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
