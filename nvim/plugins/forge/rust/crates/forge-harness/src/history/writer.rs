//! Associate cached Harness session state with the shared history writer.

use super::HistoryStore;
use forge_history::{backend::HistoryBackend, writer::WriterRegistry};
use rusqlite::Connection;
use std::{path::Path, sync::LazyLock};

pub(crate) use forge_history::writer::{HistoryTransaction, HistoryWriteError, WriteScope};
pub(crate) type HistoryWriter = forge_history::writer::HistoryWriter<HarnessHistoryBackend>;

/// Attach session caches only when a writer or pooled reader opens a new handle.
#[derive(Clone, Default)]
pub(crate) struct HarnessHistoryBackend;

impl HistoryBackend for HarnessHistoryBackend {
    type Store = HistoryStore;

    fn registry() -> &'static WriterRegistry<Self> {
        static WRITERS: LazyLock<WriterRegistry<HarnessHistoryBackend>> =
            LazyLock::new(Default::default);
        &WRITERS
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the writer opens the store borrowed by its leases"
    )]
    fn open(root: &Path) -> forge_history::Result<Self::Store> {
        HistoryStore::open(root).map_err(|error| forge_history::StorageError::Backend(Box::new(error)))
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the reader pool opens its read-only handles here"
    )]
    fn read_only(root: &Path) -> forge_history::Result<Self::Store> {
        HistoryStore::read_only(root)
            .map_err(|error| forge_history::StorageError::Backend(Box::new(error)))
    }

    fn connection(store: &Self::Store) -> &Connection {
        store.connection()
    }

    fn connection_mut(store: &mut Self::Store) -> &mut Connection {
        store.connection_mut()
    }
}
