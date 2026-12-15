//! Associate resident Harness session state with the shared history writer.

use super::SqliteStore;
use crate::error::Result;
use forge_harness_storage::{owner::HistoryOwner, writer::WriterRegistry};
use rusqlite::Connection;
use std::{path::Path, sync::LazyLock};

pub(crate) use forge_harness_storage::writer::{
    HistoryTransaction, HistoryWriteFailure, WriteScope,
};
pub(crate) type HistoryWriter = forge_harness_storage::writer::HistoryWriter<SessionHistory>;

/// Attach session caches only when a writer or pooled reader opens a new handle.
#[derive(Clone, Default)]
pub(crate) struct SessionHistory;

impl HistoryOwner for SessionHistory {
    type Store = SqliteStore;

    fn registry() -> &'static WriterRegistry<Self> {
        static WRITERS: LazyLock<WriterRegistry<SessionHistory>> = LazyLock::new(Default::default);
        &WRITERS
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the writer opens the store borrowed by its leases"
    )]
    fn open(root: &Path) -> forge_harness_storage::Result<Self::Store> {
        SqliteStore::open(root)
            .map_err(|error| forge_harness_storage::StorageError::Owner(Box::new(error)))
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the reader pool opens its read-only handles here"
    )]
    fn read_only(root: &Path) -> forge_harness_storage::Result<Self::Store> {
        SqliteStore::read_only(root)
            .map_err(|error| forge_harness_storage::StorageError::Owner(Box::new(error)))
    }

    fn connection(store: &Self::Store) -> &Connection {
        store.connection()
    }

    fn connection_mut(store: &mut Self::Store) -> &mut Connection {
        store.connection_mut()
    }
}

/// Keep a store's history connection and its lazily attached writer.
pub(super) struct OrderedConnection {
    connection: super::database::HistoryConnection,
    writer: std::cell::OnceCell<HistoryWriter>,
}

impl OrderedConnection {
    pub(super) fn new(connection: super::database::HistoryConnection) -> Self {
        Self {
            connection,
            writer: std::cell::OnceCell::new(),
        }
    }

    /// Get this root's writer, starting it on the first use.
    pub(super) fn writer(&self, root: &Path) -> Result<&HistoryWriter> {
        if let Some(writer) = self.writer.get() {
            return Ok(writer);
        }
        let writer = HistoryWriter::for_root(root)?;
        Ok(self.writer.get_or_init(|| writer))
    }

    /// Get the writer already attached to this handle.
    pub(super) fn started_writer(&self) -> Option<&HistoryWriter> {
        self.writer.get()
    }

    /// Borrow the writer thread's own SQLite connection.
    pub(super) fn unordered(&self) -> &Connection {
        &self.connection
    }

    /// Borrow the writer thread's own SQLite connection mutably.
    pub(super) fn unordered_mut(&mut self) -> &mut Connection {
        &mut self.connection
    }
}

impl std::ops::Deref for OrderedConnection {
    type Target = Connection;
    fn deref(&self) -> &Connection {
        &self.connection
    }
}

impl std::ops::DerefMut for OrderedConnection {
    fn deref_mut(&mut self) -> &mut Connection {
        &mut self.connection
    }
}
