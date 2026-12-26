//! GitHub issue and pull request documents.

pub mod comments;
pub mod draft;
pub mod error;
pub(crate) mod header;
pub mod issues;
pub(crate) mod jobs;
pub mod review;
pub mod service;

/// Document work still running or failed when the editor closes.
pub struct ViewShutdown {
    /// Number of jobs still running at the deadline.
    pub unfinished_jobs: usize,
    /// Failures retained while collecting tasks.
    pub failures: Vec<std::sync::Arc<tokio::task::JoinError>>,
}
