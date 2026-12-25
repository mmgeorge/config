use forge_history::state::VERSION;
use std::path::PathBuf;

/// Preserve admission failures independently of their presentation in a tool response.
#[derive(Debug, thiserror::Error)]
pub enum RepositoryAccessError {
    #[error("{0}")]
    Journal(#[from] JournalError),
    #[error("repository_busy: workspace check reservation is unavailable for {}; another operation owns access", .0.display())]
    Busy(PathBuf),
    #[error("repository_scope_expired: repository ownership was revoked for {}", .0.display())]
    Expired(PathBuf),
    #[error("repository_read_only: read-only access cannot authorize a writer for {}", .0.display())]
    ReadOnly(PathBuf),
    #[error("repository_scope_mismatch: access to {} cannot authorize {}", owned.display(), requested.display())]
    DifferentRepository { owned: PathBuf, requested: PathBuf },
    #[error("repository_ownership_unavailable: {0}")]
    Unavailable(&'static str),
    #[error("repository state ownership failed: {0}")]
    State(#[source] forge_history::StorageError),
    #[error("repository access I/O failed for {}: {source}", path.display())]
    Io {
        path: PathBuf,
        #[source]
        source: std::io::Error,
    },
}

impl RepositoryAccessError {
    /// Report contention with a live owner, which ends when that owner releases its access.
    pub(crate) fn is_busy(&self) -> bool {
        matches!(self, Self::Busy(_) | Self::Journal(JournalError::Busy(_)))
    }
}

/// Preserve the cause that prevents safe repository admission or journal publication.
#[derive(Debug, thiserror::Error)]
pub enum JournalError {
    #[error("repository_recovery_required: journal I/O failed for {}: {source}", path.display())]
    Io {
        path: PathBuf,
        #[source]
        source: std::io::Error,
    },
    #[error("repository_recovery_required: invalid journal {}: {source}", path.display())]
    Json {
        path: PathBuf,
        #[source]
        source: serde_json::Error,
    },
    #[error("repository_recovery_required: invalid journal {}: {reason}", path.display())]
    Invalid { path: PathBuf, reason: &'static str },
    #[error("repository_recovery_required: unsupported journal version {version} at {} (expected {VERSION})", path.display())]
    Version { path: PathBuf, version: u32 },
    #[error("repository_busy: active repository access prevents recovery for {}", .0.display())]
    Busy(PathBuf),
    #[error("repository_ownership_unavailable: {0}")]
    Unavailable(&'static str),
}
