use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};

/// The ordered file path selected in the editor.
pub type AttachmentSelection = PathBuf;

/// The authored composer text and independently selected file paths.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PromptDraft {
    /// Literal text typed in the composer.
    pub text: String,
    /// File paths in the order they were selected.
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
}

/// An absolute file selection that may be recalled even after the file disappears.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "PathBuf", into = "PathBuf")]
pub struct InputAttachment(PathBuf);

impl InputAttachment {
    /// Resolve an editor-supplied path relative to the owning workspace.
    pub fn select(workspace: &Path, path: &Path) -> Result<Self> {
        ensure!(
            !path.as_os_str().is_empty(),
            "attachment path must be nonempty"
        );
        let path = if path.is_absolute() {
            path.to_owned()
        } else {
            workspace.join(path)
        };
        Self::try_from(path)
    }

    /// Borrow the path for storage and provider dispatch.
    pub fn path(&self) -> &Path {
        &self.0
    }
}

impl TryFrom<PathBuf> for InputAttachment {
    type Error = crate::ExchangeError;

    fn try_from(path: PathBuf) -> Result<Self> {
        ensure!(
            path.is_absolute() && path.file_name().is_some(),
            "attachment path must be an absolute file path: {}",
            path.display()
        );
        Ok(Self(path))
    }
}

impl From<InputAttachment> for PathBuf {
    fn from(path: InputAttachment) -> Self {
        path.0
    }
}
