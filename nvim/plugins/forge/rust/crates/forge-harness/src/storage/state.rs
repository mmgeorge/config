use crate::error::Result;
pub(super) use forge_harness_storage::state::version_directory;
pub use forge_harness_storage::state::{ClearFailure, ClearReport, VERSION, database, directory};
pub(crate) use forge_harness_storage::state::{StateLease, exclusive_file_lock};
use std::path::Path;

/// Hold the repository owner's guards through each version's deletion.
pub fn clear(root: &Path) -> Result<ClearReport> {
    use crate::workspace_lock;
    forge_harness_storage::state::clear(
        root,
        forge_harness_storage::state::RetiredJournals {
            preflight: || workspace_lock::reset_preflight().map_err(Into::into),
            remove: |path| workspace_lock::clear_retired(path).map_err(Into::into),
        },
        |version| {
            workspace_lock::clear_version(version)
                .map_err(forge_harness_storage::StorageError::from)
        },
    )
    .map_err(crate::HarnessError::from)
}
