//! Borrow read-only history stores without starting a writer.

use {
  super::{HistoryStore, writer::HistoryWriter},
  crate::error::Result,
  std::{
    path::Path,
    sync::{Arc, Mutex, Weak},
  },
};

/// A read-only store that returns its handle to the live writer's pool on drop.
///
/// A read can open independently when no writer is running. It never starts the
/// writer. The writer closes its idle handles when its last handle drops, even
/// while a read is in progress.
pub(crate) struct ReadStore {
  store: Option<HistoryStore>,
  pool: Weak<Mutex<Vec<HistoryStore>>>,
}

impl ReadStore {
  /// Borrow a read-only handle, opening one if no idle handle is available.
  #[expect(clippy::disallowed_methods, reason = "the reader pool opens its read-only handles here")]
  pub(crate) fn current(root: &Path) -> Result<Self> {
    let writer = HistoryWriter::started(root);
    let pool = writer.as_ref().map(HistoryWriter::reader_pool);
    let idle = pool.and_then(|pool| {
      pool
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .pop()
    });
    let store = match idle {
      Some(store) => store,
      None => HistoryStore::read_only(root)?,
    };
    Ok(Self {
      store: Some(store),
      pool: pool.map_or_else(Weak::new, Arc::downgrade),
    })
  }
}

impl std::ops::Deref for ReadStore {
  type Target = HistoryStore;

  fn deref(&self) -> &Self::Target {
    self.store.as_ref().expect("a read store holds its handle")
  }
}

impl Drop for ReadStore {
  fn drop(&mut self) {
    // A failed read can leave a transaction open. Close that store to discard
    // its snapshot.
    if let Some(pool) = self.pool.upgrade()
      && let Some(store) = self.store.take()
      && store.connection().is_autocommit()
    {
      pool
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .push(store);
    }
  }
}

#[cfg(test)]
mod tests;
