use std::{
    ops::{Deref, DerefMut},
    path::Path,
    time::Duration,
};

use rusqlite::{Connection, OpenFlags};

/// Distinguish state ownership, SQLite, and schema failures.
#[derive(Debug, thiserror::Error)]
pub enum DatabaseError {
    #[error("Forge history SQLite operation failed")]
    Sqlite(#[from] rusqlite::Error),
    #[error("Forge history initialization failed: {0:#}")]
    Initialization(#[source] anyhow::Error),
}

/// Keep the state version alive until SQLite closes.
pub(crate) struct HistoryConnection {
    connection: Connection,
    version: u32,
    _lease: super::state::StateLease,
}

/// Select one schema contract for both writable and read-only history opens.
#[derive(Clone, Copy)]
pub(super) struct HistorySchema {
    pub(super) version: u32,
    pub(super) initialize: fn(&mut Connection) -> anyhow::Result<()>,
    pub(super) validate: fn(&Connection) -> anyhow::Result<()>,
}

const LEGACY_SCHEMA: HistorySchema = HistorySchema {
    version: 106,
    initialize: initialize_legacy,
    validate: validate_legacy,
};

const CURRENT_SCHEMA: HistorySchema = match super::state::VERSION {
    106 => LEGACY_SCHEMA,
    107 => super::event_store::HISTORY_SCHEMA,
    _ => panic!("history version has no schema contract"),
};

pub(crate) const EVENT_HISTORY_ACTIVE: bool =
    CURRENT_SCHEMA.version == super::event_store::HISTORY_SCHEMA.version;

#[cfg(test)]
pub(super) mod legacy_fixture {
    use super::super::{SqliteStore, preferences};
    use super::{HistoryConnection, LEGACY_SCHEMA, Path};

    /// Open the original history schema for a test of its record and timing writes.
    pub(in crate::storage) fn open(root: &Path) -> anyhow::Result<SqliteStore> {
        let connection =
            HistoryConnection::open_attaching(root, LEGACY_SCHEMA, preferences::attach)?;
        SqliteStore::from_history(root, connection)
    }

    pub(in crate::storage) fn read_only(root: &Path) -> anyhow::Result<SqliteStore> {
        let connection = HistoryConnection::read_only_schema(root, LEGACY_SCHEMA)?;
        SqliteStore::from_history(root, connection)
    }
}

impl HistoryConnection {
    /// Open only this executable's history version, leaving older hosts undisturbed.
    pub(crate) fn open(root: &Path) -> Result<Self, DatabaseError> {
        Self::open_attaching(root, CURRENT_SCHEMA, super::preferences::attach)
    }

    /// Open history as the main database with settings attached writable after it.
    ///
    /// Only the settings store writes both databases in one transaction; attachment order makes
    /// its transactions lock history before settings, as every history transaction does.
    pub(crate) fn open_settings_writer(root: &Path) -> Result<Self, DatabaseError> {
        Self::open_attaching(root, CURRENT_SCHEMA, super::preferences::attach_writable)
    }

    /// Validate or initialize the selected history before attaching preferences.
    pub(super) fn open_attaching(
        root: &Path,
        schema: HistorySchema,
        attach: fn(&Connection, &Path) -> anyhow::Result<()>,
    ) -> Result<Self, DatabaseError> {
        let lease = super::state::StateLease::open_version(root, schema.version)
            .map_err(DatabaseError::Initialization)?;
        let directory = super::state::version_directory(root, schema.version);
        let _bootstrap =
            super::bootstrap_lock(&directory, "harness").map_err(DatabaseError::Initialization)?;
        let mut connection = connection_open(&directory, OpenFlags::default())?;
        (schema.initialize)(&mut connection).map_err(DatabaseError::Initialization)?;
        attach(&connection, root).map_err(DatabaseError::Initialization)?;
        Ok(Self {
            connection,
            version: schema.version,
            _lease: lease,
        })
    }

    /// Read current history without admitting schema writes.
    pub(crate) fn read_only(root: &Path) -> Result<Self, DatabaseError> {
        Self::read_only_schema(root, CURRENT_SCHEMA)
    }

    /// Open the selected schema without admitting database writes.
    pub(super) fn read_only_schema(
        root: &Path,
        schema: HistorySchema,
    ) -> Result<Self, DatabaseError> {
        let lease = super::state::StateLease::open_version(root, schema.version)
            .map_err(DatabaseError::Initialization)?;
        let directory = super::state::version_directory(root, schema.version);
        let connection = connection_open(
            &directory,
            OpenFlags::SQLITE_OPEN_READ_ONLY | OpenFlags::SQLITE_OPEN_URI,
        )?;
        (schema.validate)(&connection).map_err(DatabaseError::Initialization)?;
        super::preferences::attach(&connection, root).map_err(DatabaseError::Initialization)?;
        Ok(Self {
            connection,
            version: schema.version,
            _lease: lease,
        })
    }

    /// Get the schema version validated by this connection's opener.
    pub(super) fn version(&self) -> u32 {
        self.version
    }

    pub(crate) fn uses_event_history(&self) -> bool {
        self.version == super::event_store::HISTORY_SCHEMA.version
    }
}

fn initialize_legacy(connection: &mut Connection) -> anyhow::Result<()> {
    let version = super::schema::validate(connection)?;
    let path = connection.path().unwrap_or("history database");
    if version == 0 {
        let populated: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%')",
            [], |row| row.get(0),
        )?;
        anyhow::ensure!(
            !populated,
            "unversioned schema in {path}; clear this state version with ForgeHistoryClear"
        );
        super::schema::initialize(connection)?;
        return Ok(());
    }
    anyhow::ensure!(
        version == super::schema::VERSION,
        "unexpected schema {version} in {path}; clear this state version with ForgeHistoryClear"
    );
    Ok(())
}

fn validate_legacy(connection: &Connection) -> anyhow::Result<()> {
    anyhow::ensure!(
        super::schema::validate(connection)? == super::schema::VERSION,
        "history requires initialization"
    );
    Ok(())
}

impl Deref for HistoryConnection {
    type Target = Connection;
    /// Borrow SQLite while retaining its version lease.
    fn deref(&self) -> &Connection {
        &self.connection
    }
}

impl DerefMut for HistoryConnection {
    /// Borrow SQLite mutably while retaining its version lease.
    fn deref_mut(&mut self) -> &mut Connection {
        &mut self.connection
    }
}

/// Report whether `error` is SQLite contention whose transaction committed nothing.
///
/// SQLite reports `SQLITE_BUSY` or `SQLITE_LOCKED` before a write transaction holds its lock or
/// when its commit could not take it, and in both cases the transaction rolled back.
pub(crate) fn storage_busy(error: &anyhow::Error) -> bool {
    error.chain().any(|cause| {
        cause
            .downcast_ref::<rusqlite::Error>()
            .and_then(rusqlite::Error::sqlite_error_code)
            .is_some_and(|code| {
                matches!(
                    code,
                    rusqlite::ErrorCode::DatabaseBusy | rusqlite::ErrorCode::DatabaseLocked
                )
            })
    })
}

/// Classify the SQLite cause of a storage failure without its message text.
///
/// Trace records keep only allowlisted metadata, because error text can quote user content;
/// this stable code still tells a reader why a commit failed.
pub(crate) fn storage_cause(error: &anyhow::Error) -> Option<&'static str> {
    error.chain().find_map(|cause| {
        if let Some(error) = cause.downcast_ref::<rusqlite::Error>() {
            return Some(match error.sqlite_error_code() {
                Some(rusqlite::ErrorCode::DatabaseBusy) => "sqlite_busy",
                Some(rusqlite::ErrorCode::DatabaseLocked) => "sqlite_locked",
                Some(rusqlite::ErrorCode::ReadOnly) => "sqlite_read_only",
                Some(rusqlite::ErrorCode::DiskFull) => "sqlite_disk_full",
                Some(rusqlite::ErrorCode::SystemIoFailure) => "sqlite_io",
                Some(rusqlite::ErrorCode::DatabaseCorrupt) => "sqlite_corrupt",
                Some(rusqlite::ErrorCode::ConstraintViolation) => "sqlite_constraint",
                Some(_) => "sqlite_other",
                None => "sqlite_api",
            });
        }
        cause.downcast_ref::<std::io::Error>().map(|_| "io")
    })
}

/// Repeat a rolled-back write while another writer holds the lock, until `deadline` passes.
///
/// Each attempt already waits up to the busy timeout inside SQLite before it reports contention,
/// and the writes retried here begin immediate transactions, which never report a stale WAL
/// snapshot at once, so the loop needs no pause of its own.
pub(crate) fn retry_while_busy<Value>(
    deadline: Option<std::time::Instant>,
    mut attempt: impl FnMut() -> anyhow::Result<Value>,
) -> anyhow::Result<Value> {
    loop {
        match attempt() {
            Err(error)
                if storage_busy(&error)
                    && deadline.is_some_and(|deadline| std::time::Instant::now() < deadline) =>
            {
                continue;
            }
            result => return result,
        }
    }
}

/// Wait this long for a competing SQLite writer before reporting contention.
const BUSY_TIMEOUT: Duration = Duration::from_secs(5);

/// Apply one contention and durability policy to every history handle.
fn connection_open(directory: &Path, flags: OpenFlags) -> Result<Connection, rusqlite::Error> {
    #[expect(
        clippy::disallowed_methods,
        reason = "this is the one place a history connection is opened"
    )]
    let connection = Connection::open_with_flags(directory.join("harness.sqlite3"), flags)?;
    connection.busy_timeout(BUSY_TIMEOUT)?;
    connection.pragma_update(None, "synchronous", "FULL")?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    Ok(connection)
}
