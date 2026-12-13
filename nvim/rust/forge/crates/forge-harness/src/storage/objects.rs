pub use forge_harness_storage::objects::*;

#[cfg(test)]
use anyhow::Result;
#[cfg(test)]
use std::path::Path;
#[cfg(test)]
pub(super) fn path(data_root: &Path, object_id: &str) -> Result<std::path::PathBuf> {
    let root = super::state::directory(data_root).join("objects/sha256");
    forge_checkpoint::object_path(&root, object_id)
}
