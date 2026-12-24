//! Open application stores for the history writer and committed-history reads.

use std::{
    path::Path,
    sync::{Arc, Mutex, Weak},
};

use crate::Result;
use rusqlite::Connection;

use crate::writer::{HistoryWriter, WriterRegistry};

/// Supply the application store used by a history root's writer and read handles.
pub trait HistoryBackend: Sized + Send + Sync + 'static {
    /// Store borrowed by the history writer or a read handle.
    type Store: Send + 'static;

    /// Get the writer registry shared by this backend.
    fn registry() -> &'static WriterRegistry<Self>;

    /// Open the writable store before accepting commands.
    fn open(root: &Path) -> Result<Self::Store>;

    /// Open a read-only store for committed history.
    fn read_only(root: &Path) -> Result<Self::Store>;

    /// Borrow the handle used by this store for its own transactions.
    fn connection(store: &Self::Store) -> &Connection;

    /// Borrow the writer handle for an exclusive operation.
    fn connection_mut(store: &mut Self::Store) -> &mut Connection;
}

/// A read-only store that returns its handle to the live writer's pool on drop.
///
/// A read can open independently when no writer is running. It never starts the writer.
/// The writer closes its idle handles when it exits, even while a read is in progress.
pub struct ReadStore<Backend: HistoryBackend> {
    store: Option<Backend::Store>,
    pool: Weak<Mutex<Vec<Backend::Store>>>,
}

impl<Backend: HistoryBackend> ReadStore<Backend> {
    /// Borrow a read-only handle, opening one if no idle handle is available.
    pub fn current(root: &Path) -> Result<Self> {
        let writer = HistoryWriter::<Backend>::started(root);
        let pool = writer.as_ref().map(HistoryWriter::reader_pool);
        let idle = pool.and_then(|pool| {
            pool.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .pop()
        });
        let store = match idle {
            Some(store) => store,
            None => Backend::read_only(root)?,
        };
        Ok(Self {
            store: Some(store),
            pool: pool.map_or_else(Weak::new, Arc::downgrade),
        })
    }
}

impl<Backend: HistoryBackend> std::ops::Deref for ReadStore<Backend> {
    type Target = Backend::Store;

    fn deref(&self) -> &Self::Target {
        self.store.as_ref().expect("a read store holds its handle")
    }
}

impl<Backend: HistoryBackend> Drop for ReadStore<Backend> {
    fn drop(&mut self) {
        // A failed read can leave a transaction open. Close that store to discard its snapshot.
        if let Some(pool) = self.pool.upgrade()
            && let Some(store) = self.store.take()
            && Backend::connection(&store).is_autocommit()
        {
            pool.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .push(store);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::{FixtureBackend, seed_session};
    type ReadStore = super::ReadStore<FixtureBackend>;
    type HistoryWriter = crate::writer::HistoryWriter<FixtureBackend>;

    /// A pooled handle is reused, sees committed writes, and closes with the writer.
    #[test]
    fn pooled_reads_see_committed_writes_and_release_the_root() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = FixtureBackend::open(root.path())?;
        seed_session(&store, "session")?;
        let (rename, lookup) = {
            (
                "UPDATE session SET workspace_path='D:/renamed' WHERE id='session'",
                "SELECT workspace_path FROM session WHERE id='session'",
            )
        };
        drop(store);
        assert!(ReadStore::current(root.path())?.pool.upgrade().is_none());

        let writer = HistoryWriter::for_root(root.path())?;
        let original: String =
            ReadStore::current(root.path())?.query_row(lookup, [], |row| row.get(0))?;
        assert_eq!(original, "D:/work");
        assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
        writer.commit_scoped(
            crate::writer::WriteScope::Session("session".into()),
            move |transaction| {
                transaction.execute(rename, [])?;
                Ok(())
            },
        )?;
        let workspace: Option<String> =
            ReadStore::current(root.path())?.query_row(lookup, [], |row| row.get(0))?;
        assert_eq!(workspace.as_deref(), Some("D:/renamed"));
        assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
        drop(ReadStore::current(root.path())?);
        assert_eq!(
            writer.reader_pool().lock().unwrap().len(),
            1,
            "the handle was not reused"
        );

        let first = ReadStore::current(root.path())?;
        let second = ReadStore::current(root.path())?;
        drop(first);
        assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
        drop(writer);
        assert!(second.pool.upgrade().is_none());
        assert!(ReadStore::current(root.path())?.pool.upgrade().is_none());
        Ok(())
    }
}
