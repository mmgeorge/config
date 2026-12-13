//! Attach the session owner's resident records to a leased history handle.

use std::path::Path;

use anyhow::Result;
use rusqlite::Connection;

use crate::writer::WriterRegistry;

/// Supply one application store type for every writer and reader of a state root.
pub trait HistoryOwner: Sized + Clone + Default + Send + Sync + 'static {
    /// Store handed to the owning thread or the caller of a lease.
    type Store: Send + 'static;

    /// Get the process-wide registry shared by every caller of this owner.
    fn registry() -> &'static WriterRegistry<Self>;

    /// Open the sole writer's handle before accepting commands.
    fn open(root: &Path) -> Result<Self::Store>;

    /// Open a reader that can return to this root's pool once outside a transaction.
    fn read_only(root: &Path) -> Result<Self::Store>;

    /// Borrow the handle used by this store for its own transactions.
    fn connection(store: &Self::Store) -> &Connection;

    /// Borrow the writer handle for an exclusive operation.
    fn connection_mut(store: &mut Self::Store) -> &mut Connection;
}
