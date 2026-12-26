//! Conversation undo and workspace restore operations.
use serde::{Deserialize, Serialize};

/// Select a saved exchange for a workspace rollback preview.
#[derive(Deserialize)]
pub struct PrepareRollback {
    pub(crate) exchange_id: String,
    pub(crate) latest_exchange_id: Option<String>,
}

/// Summary of the files and warning page retained under this preview.
#[derive(Serialize)]
pub struct RestorePreview {
    pub(crate) preview_id: String,
    pub files: usize,
    pub(crate) warning_count: usize,
    pub warnings: Vec<String>,
    pub(crate) next_offset: Option<usize>,
}

impl RestorePreview {
    /// Select the warning page shared by preparation and later preview reads.
    pub(crate) fn page(preview_id: &str, files: usize, warnings: &[String], offset: usize) -> Self {
        let next = offset.saturating_add(50);
        Self {
            preview_id: preview_id.to_owned(),
            files,
            warning_count: warnings.len(),
            warnings: warnings.iter().skip(offset).take(50).cloned().collect(),
            next_offset: (next < warnings.len()).then_some(next),
        }
    }
}

/// Apply a prepared workspace rollback.
#[derive(Deserialize)]
pub struct ApplyRollback {
    pub(crate) preview_id: String,
}

/// Report a committed restore.
#[derive(Serialize, Deserialize)]
pub struct RestoreResult {
    pub restored: bool,
}
