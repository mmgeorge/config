use std::{
    ops::{Deref, DerefMut},
    path::Path,
    time::Duration,
};

use rusqlite::{Connection, OpenFlags};

use crate::{
    Context,
    state::{self, IdleVersion, StateLease},
};

/// Distinguish state ownership, SQLite, and schema failures.
#[derive(Debug, thiserror::Error)]
pub enum DatabaseError {
    #[error("Forge history SQLite operation failed")]
    Sqlite(#[from] rusqlite::Error),
    #[error("Forge history initialization failed: {}", .0.chain_display())]
    Initialization(#[source] crate::StorageError),
}

/// Create independent history for a single owner without a state directory.
///
/// The connection owns only the history schema. Settings, checkpoint files,
/// runtime leases and pooled readers all require a persistent root.
pub fn in_memory() -> Result<Connection, DatabaseError> {
    #[expect(
        clippy::disallowed_methods,
        reason = "isolated history has a single owner and no writer pool"
    )]
    let mut connection = Connection::open_in_memory()?;
    configure(&connection)?;
    super::schema::initialize(&mut connection).map_err(DatabaseError::Initialization)?;
    Ok(connection)
}


/// Keep the state version alive until SQLite closes.
pub struct HistoryConnection {
    connection: Connection,
    _lease: StateLease,
}

impl HistoryConnection {
    /// Open only this executable's history version, leaving older hosts undisturbed.
    pub fn open(root: &Path) -> Result<Self, DatabaseError> {
        Self::open_attaching(root, super::preferences::attach)
    }

    /// Open history as the main database with settings attached writable after it.
    ///
    /// Only the settings store writes both databases in one transaction; attachment order makes
    /// its transactions lock history before settings, as every history transaction does.
    pub fn open_settings_writer(root: &Path) -> Result<Self, DatabaseError> {
        Self::open_attaching(root, super::preferences::attach_writable)
    }

    /// Validate or initialize current history before attaching preferences.
    pub(crate) fn open_attaching(
        root: &Path,
        attach: fn(&Connection, &Path) -> crate::Result<()>,
    ) -> Result<Self, DatabaseError> {
        let (connection, lease) = open_writable(root)?;
        attach(&connection, root).map_err(DatabaseError::Initialization)?;
        Ok(Self {
            connection,
            _lease: lease,
        })
    }

    /// Read current history without admitting schema writes.
    pub fn read_only(root: &Path) -> Result<Self, DatabaseError> {
        let lease = StateLease::open(root).map_err(DatabaseError::Initialization)?;
        let connection = connection_open(
            &super::state::database(root),
            OpenFlags::SQLITE_OPEN_READ_ONLY | OpenFlags::SQLITE_OPEN_URI,
        )?;
        super::schema::validate_current(&connection).map_err(DatabaseError::Initialization)?;
        super::preferences::attach(&connection, root).map_err(DatabaseError::Initialization)?;
        Ok(Self {
            connection,
            _lease: lease,
        })
    }
}

fn open_writable(root: &Path) -> Result<(Connection, StateLease), DatabaseError> {
    {
        let lease = StateLease::open(root).map_err(DatabaseError::Initialization)?;
        let _bootstrap = state::bootstrap_lock(lease.directory(), "harness")
            .map_err(DatabaseError::Initialization)?;
        let mut connection = connection_open(&state::database(root), OpenFlags::default())?;
        let error = match super::schema::initialize_current(&mut connection) {
            Ok(()) => return Ok((connection, lease)),
            Err(error) => error,
        };
        if !super::schema::needs_migration(&connection).map_err(DatabaseError::Initialization)? {
            return Err(DatabaseError::Initialization(error));
        }
    }
    migrate_history(root).map_err(DatabaseError::Initialization)
}

fn migrate_history(root: &Path) -> crate::Result<(Connection, StateLease)> {
    let mut exclusive = IdleVersion::try_open(root, state::VERSION)?
        .context("cannot migrate Harness history while another Forge host holds the state lease")?;
    crate::ensure!(
        exclusive.hold_admission()?,
        "cannot migrate Harness history while another Forge host is opening state"
    );
    let flags = OpenFlags::SQLITE_OPEN_READ_WRITE | OpenFlags::SQLITE_OPEN_URI;
    let mut connection = connection_open(&state::database(root), flags)?;
    super::schema::migrate(&mut connection)?;
    connection.pragma_update(None, "journal_mode", "WAL")?;
    Ok((connection, exclusive.into_state_lease()?))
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
pub fn storage_busy(error: &(dyn std::error::Error + 'static)) -> bool {
    std::iter::successors(Some(error), |cause| cause.source()).any(|cause| {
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
pub fn storage_cause(error: &(dyn std::error::Error + 'static)) -> Option<&'static str> {
    std::iter::successors(Some(error), |cause| cause.source()).find_map(|cause| {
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
pub fn retry_while_busy<Value, E: std::error::Error + 'static>(
    deadline: Option<std::time::Instant>,
    mut attempt: impl FnMut() -> Result<Value, E>,
) -> Result<Value, E> {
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
pub(crate) fn connection_open(
    path: &Path,
    flags: OpenFlags,
) -> Result<Connection, rusqlite::Error> {
    #[expect(
        clippy::disallowed_methods,
        reason = "this is the one place a history connection is opened"
    )]
    let connection = Connection::open_with_flags(path, flags)?;
    configure(&connection)?;
    Ok(connection)
}

fn configure(connection: &Connection) -> Result<(), rusqlite::Error> {
    connection.busy_timeout(BUSY_TIMEOUT)?;
    connection.pragma_update(None, "synchronous", "NORMAL")?;
    connection.pragma_update(None, "foreign_keys", "ON")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn history_connections_use_wal_normal_synchronous_policy() {
        let connection = in_memory().expect("in-memory history database");
        let synchronous: i64 = connection
            .pragma_query_value(None, "synchronous", |row| row.get(0))
            .expect("query synchronous pragma");
        assert_eq!(synchronous, 1, "expected PRAGMA synchronous = NORMAL (1)");
    }
}
