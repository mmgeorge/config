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
            preflight: workspace_lock::reset_preflight,
            remove: workspace_lock::clear_retired,
        },
        workspace_lock::clear_version,
    )
}
