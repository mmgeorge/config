//! Conversation undo and workspace restore operations.
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Check whether the latest restore needs intervention.
#[derive(Serialize)]
pub struct RecoveryStatus {}

impl RpcRequest for RecoveryStatus {
    const METHOD: &'static str = "session.active.exchange.recovery";
    type Response = Option<RestoreProgress>;
}

pub use forge_checkpoint::RestoreStatus as RestoreProgress;

/// Continue the interrupted restore after the native rewind failed.
#[derive(Serialize)]
#[serde(tag = "action", rename = "continue")]
pub struct ContinueRestore {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub preview_id: Option<String>,
}

impl RpcRequest for ContinueRestore {
    const METHOD: &'static str = RecoveryStatus::METHOD;
    type Response = RestoreResult;
}

/// Preview the inverse of the latest workspace restore.
#[derive(Serialize)]
#[serde(tag = "action", rename = "undo")]
pub struct ReverseRestore {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub preview_id: Option<String>,
}

impl RpcRequest for ReverseRestore {
    const METHOD: &'static str = RecoveryStatus::METHOD;
    type Response = RestorePreview;
}

/// Select a saved exchange for a workspace rollback preview.
#[derive(Deserialize, Serialize)]
pub struct PrepareRollback {
    pub exchange_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub latest_exchange_id: Option<String>,
}

impl PrepareRollback {
    /// Ask the owner to capture its current latest exchange at admission.
    pub fn new(exchange_id: impl Into<String>) -> Self {
        Self {
            exchange_id: exchange_id.into(),
            latest_exchange_id: None,
        }
    }
}

impl RpcRequest for PrepareRollback {
    const METHOD: &'static str = "session.active.exchange.rollback.prepare";
    type Response = RestorePreview;
}

/// Summary of the files and warning page retained under this preview.
#[derive(Serialize, Deserialize)]
pub struct RestorePreview {
    pub preview_id: String,
    pub files: usize,
    pub warning_count: usize,
    pub warnings: Vec<String>,
    pub next_offset: Option<usize>,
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

    /// Apply exactly the preview the caller inspected.
    pub fn apply(self) -> ApplyRollback {
        ApplyRollback {
            preview_id: self.preview_id,
        }
    }
}

/// Apply a prepared workspace rollback.
#[derive(Serialize, Deserialize)]
pub struct ApplyRollback {
    pub preview_id: String,
}

impl RpcRequest for ApplyRollback {
    const METHOD: &'static str = "session.active.exchange.rollback.apply";
    type Response = RestoreResult;
}

/// Report a committed restore.
#[derive(Serialize, Deserialize)]
pub struct RestoreResult {
    pub restored: bool,
}

/// Rewind only the conversation using the two observed history boundaries.
#[derive(Serialize)]
#[serde(tag = "action", rename = "undo")]
pub struct Undo {
    operation_id: String,
    rollback: ThreadRollback,
}

impl Undo {
    /// Identify this retryable undo and the exchange interval it removes.
    pub fn new(operation_id: impl Into<String>, selected: &str, latest: &str) -> Self {
        Self {
            operation_id: operation_id.into(),
            rollback: ThreadRollback {
                exchange_id: selected.to_owned(),
                latest_exchange_id: latest.to_owned(),
            },
        }
    }
}

impl RpcRequest for Undo {
    const METHOD: &'static str = super::SessionCommand::METHOD;
    type Response = RestoreResult;
}

#[derive(Serialize)]
#[serde(tag = "scope", rename = "conversation")]
struct ThreadRollback {
    exchange_id: String,
    latest_exchange_id: String,
}
