use crate::error::Result;
pub(crate) use forge_history::state::ClearReport;
pub(crate) use forge_history::state::StateLease;
pub use forge_history::state::VERSION;
pub use forge_history::state::database;
pub use forge_history::state::directory;
pub(crate) use forge_history::state::exclusive_file_lock;
pub(super) use forge_history::state::version_directory;
use std::path::Path;

/// Hold the repository owner's guards through each version's deletion.
pub fn clear(root: &Path) -> Result<ClearReport> {
    forge_history::state::clear(root, |version| {
        crate::workspace_lock::clear_version(version).map_err(forge_history::StorageError::from)
    })
    .map_err(crate::HarnessError::from)
}
