use crate::error::Result;
pub(super) use forge_history::state::version_directory;
pub use forge_history::state::{ClearFailure, ClearReport, VERSION, database, directory};
pub(crate) use forge_history::state::{StateLease, exclusive_file_lock};
use std::path::Path;

/// Hold the repository owner's guards through each version's deletion.
pub fn clear(root: &Path) -> Result<ClearReport> {
    use crate::workspace_lock;
    forge_history::state::clear(
        root,
        forge_history::state::RetiredJournals {
            preflight: || workspace_lock::reset_preflight().map_err(Into::into),
            remove: |path| workspace_lock::clear_retired(path).map_err(Into::into),
        },
        |version| workspace_lock::clear_version(version).map_err(forge_history::StorageError::from),
    )
    .map_err(crate::HarnessError::from)
}
