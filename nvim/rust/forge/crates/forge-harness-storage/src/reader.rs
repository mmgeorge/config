//! Read history through standing read-only handles.
//!
//! Opening a history handle takes the state lease, opens the database file, validates the
//! schema, and attaches the preference store. A reader that opened one handle per operation
//! paid that cost on every snapshot. This module keeps the handles of a root idle between
//! reads. The pool belongs to the root's history writer, so the handles close, and release
//! their state lease, when the last writer handle drops.

use std::{
    path::Path,
    sync::{Arc, Mutex},
};

use anyhow::Result;

use crate::{owner::HistoryOwner, writer::HistoryWriter};

/// Lend standing read-only handles for one state root.
pub struct HistoryReader<Owner: HistoryOwner> {
    writer: Option<HistoryWriter<Owner>>,
}

impl<Owner: HistoryOwner> HistoryReader<Owner> {
    /// Get the reader for a root. A root whose writer has not started has no pool, and each
    /// read then opens its own handle.
    pub fn for_root(root: &Path) -> Self {
        Self {
            writer: HistoryWriter::started(root),
        }
    }

    /// Borrow a read-only handle to committed history.
    pub fn current(root: &Path) -> Result<PooledStore<Owner>> {
        let reader = Self::for_root(root);
        reader.checkout(root)
    }

    fn checkout(&self, root: &Path) -> Result<PooledStore<Owner>> {
        let Some(writer) = &self.writer else {
            return Ok(PooledStore {
                store: Some(Owner::read_only(root)?),
                pool: None,
            });
        };
        let pool = writer.readers();
        let idle = pool
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .pop();
        let store = match idle {
            Some(store) => store,
            None => Owner::read_only(root)?,
        };
        Ok(PooledStore {
            store: Some(store),
            pool: Some(pool),
        })
    }
}

/// A read-only handle that returns to its root's pool when dropped.
pub struct PooledStore<Owner: HistoryOwner> {
    store: Option<Owner::Store>,
    pool: Option<Arc<Mutex<Vec<Owner::Store>>>>,
}

impl<Owner: HistoryOwner> std::ops::Deref for PooledStore<Owner> {
    type Target = Owner::Store;
    fn deref(&self) -> &Owner::Store {
        self.store
            .as_ref()
            .expect("a live checkout holds its handle")
    }
}

impl<Owner: HistoryOwner> Drop for PooledStore<Owner> {
    fn drop(&mut self) {
        // A handle left inside a transaction by a failed read is closed, not reused. So is a
        // handle whose writer has already dropped the pool.
        if let (Some(store), Some(pool)) = (self.store.take(), self.pool.take())
            && Owner::connection(&store).is_autocommit()
            && Arc::strong_count(&pool) > 1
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
    use crate::tests::{FixtureOwner, seed_session};
    type HistoryReader = super::HistoryReader<FixtureOwner>;
    type HistoryWriter = crate::writer::HistoryWriter<FixtureOwner>;

    /// A pooled handle is reused, sees committed writes, and closes with the writer.
    #[test]
    fn pooled_reads_see_committed_writes_and_release_the_root() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = FixtureOwner::open(root.path())?;
        seed_session(&store, "session")?;
        let (rename, lookup) = {
            (
                "UPDATE session SET workspace_path='D:/renamed' WHERE id='session'",
                "SELECT workspace_path FROM session WHERE id='session'",
            )
        };
        drop(store);
        assert!(HistoryReader::for_root(root.path()).writer.is_none());

        let writer = HistoryWriter::for_root(root.path())?;
        let original: String =
            HistoryReader::current(root.path())?.query_row(lookup, [], |row| row.get(0))?;
        assert_eq!(original, "D:/work");
        assert_eq!(writer.readers().lock().unwrap().len(), 1);
        writer.commit_scoped(
            crate::writer::WriteScope::Session("session".into()),
            move |transaction| {
                transaction.execute(rename, [])?;
                Ok(())
            },
        )?;
        let workspace: Option<String> =
            HistoryReader::current(root.path())?.query_row(lookup, [], |row| row.get(0))?;
        assert_eq!(workspace.as_deref(), Some("D:/renamed"));
        assert_eq!(writer.readers().lock().unwrap().len(), 1);
        drop(HistoryReader::current(root.path())?);
        assert_eq!(
            writer.readers().lock().unwrap().len(),
            1,
            "the handle was not reused"
        );

        drop(writer);
        assert!(HistoryReader::for_root(root.path()).writer.is_none());
        Ok(())
    }
}
