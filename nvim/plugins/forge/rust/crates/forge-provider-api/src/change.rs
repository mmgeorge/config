use std::sync::{Arc, LazyLock};

use serde::{Deserialize, Serialize};

/// Describes a native file operation without consulting workspace state.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderChangeKind {
    Add,
    Delete,
    #[default]
    Update,
    Move,
}

/// Carries a provider-reported path and textual patch.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProviderFileChange {
    pub path: String,
    #[serde(default)]
    pub move_path: Option<String>,
    pub kind: ProviderChangeKind,
    pub diff: String,
}

/// Collects native file edits for one tool lifecycle item.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProviderChangeSet {
    #[serde(default = "empty_files")]
    file: Arc<Vec<ProviderFileChange>>,
}

impl ProviderChangeSet {
    /// Borrow file operations in native report order.
    pub fn files(&self) -> &[ProviderFileChange] {
        self.file.as_slice()
    }

    /// Report whether the native item includes file edits.
    pub fn is_empty(&self) -> bool {
        self.file.is_empty()
    }
}

impl Default for ProviderChangeSet {
    /// Create a change set with no native file observations.
    fn default() -> Self {
        Self {
            file: empty_files(),
        }
    }
}

impl From<Vec<ProviderFileChange>> for ProviderChangeSet {
    /// Share the owned file vector without copying its operations.
    fn from(files: Vec<ProviderFileChange>) -> Self {
        if files.is_empty() {
            return Self::default();
        }
        Self {
            file: Arc::new(files),
        }
    }
}

fn empty_files() -> Arc<Vec<ProviderFileChange>> {
    static FILES: LazyLock<Arc<Vec<ProviderFileChange>>> = LazyLock::new(Arc::default);
    Arc::clone(&FILES)
}
