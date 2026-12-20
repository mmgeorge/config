//! Pin a state version before opening its immutable checkpoint objects.

use std::path::Path;

use crate::Result;
pub use forge_checkpoint::ObjectStore;
pub use forge_checkpoint::{FileStamp, handle_stamp, source_stamp};
pub use forge_checkpoint::{read_immutable_file, verify_immutable_file};

use super::state::{StateLease, VERSION};

impl forge_checkpoint::ObjectLease for StateLease {
    fn directory(&self) -> &Path {
        self.directory()
    }
}

/// Open the current version's objects under the same admission policy as history.
pub fn open(data_root: &Path) -> Result<ObjectStore> {
    open_version(data_root, VERSION)
}

/// Acquire the selected version before sharing its directory with checkpoint readers.
pub fn open_version(data_root: &Path, version: u32) -> Result<ObjectStore> {
    ObjectStore::with_lease(StateLease::open_version(data_root, version)?).map_err(Into::into)
}
