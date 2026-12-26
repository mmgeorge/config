use crate::error::Result;
use std::path::{Path, PathBuf};

/// Represents whether a workspace can provide tracked interaction checkpoints.
#[derive(Clone, Debug)]
pub(crate) enum WorkspaceKind {
    Git(PathBuf),
    Untracked(PathBuf),
}

impl WorkspaceKind {
    /// Get the root that sessions in this workspace share.
    pub(crate) fn path(&self) -> &Path {
        match self {
            Self::Git(path) | Self::Untracked(path) => path,
        }
    }
}

/// Resolve the exact Git worktree root without silently substituting the process directory.
pub(crate) fn resolve(path: &Path) -> Result<WorkspaceKind> {
    if let Some(identity) = forge_git::discover_identity(path)?
        && let Some(root) = identity.worktree_root
    {
        return Ok(WorkspaceKind::Git(root));
    }
    Ok(WorkspaceKind::Untracked(path.to_path_buf()))
}

pub(crate) use forge_checkpoint::same_workspace as same;
