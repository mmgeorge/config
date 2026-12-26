//! Capture and restore worktree content in a leased, immutable object store.

mod capture;
mod directory;
mod failure;
mod file_kind;
mod manifest;
mod objects;
mod restore;

pub use capture::GitCheckpoint;
pub use capture::checkpoint_diff;
pub use capture::text_patch;
pub use capture::visit_cached_objects;
pub use directory::capture_directory;
pub use failure::CheckpointCaptureError;
pub use manifest::CheckpointFile;
pub use manifest::CheckpointRecord;
pub use objects::FileStamp;
pub use objects::ObjectLease;
pub use objects::ObjectStore;
pub use objects::handle_stamp;
pub use objects::object_path;
pub use objects::read_immutable_file;
pub use objects::source_stamp;
pub use objects::verify_immutable_file;
pub use restore::RestoreJournal;
pub use restore::RestorePreview;
pub use restore::RestoreProgress;
pub use restore::RestoreState;
pub use restore::RestoreStatus;
pub use restore::RunningRestoreClaim;

/// Keep manifest, cache and restoration keys in the same format as object identities.
pub fn digest(content: &[u8]) -> String {
    use sha2::{Digest, Sha256};
    hex::encode(Sha256::digest(content))
}

/// Hash the compact JSON representation directly to preserve existing identities.
fn digest_serialized(value: &impl serde::Serialize) -> serde_json::Result<String> {
    use sha2::{Digest, Sha256};
    let mut digest = Sha256::new();
    serde_json::to_writer(&mut digest, value)?;
    Ok(hex::encode(digest.finalize()))
}

/// Compare existing workspace directories by their filesystem identity path.
pub fn same_workspace(left: &str, right: &str) -> bool {
    if left == right {
        return true;
    }
    match (std::fs::canonicalize(left), std::fs::canonicalize(right)) {
        (Ok(left), Ok(right)) => left == right,
        _ => false,
    }
}

pub mod error;
pub use error::CheckpointError;
