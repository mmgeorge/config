//! Conversation undo and workspace restore operations.
use {
  forge_harness::protocol::rollback::RestoreResult,
  forge_protocol::RpcRequest,
  serde::{Deserialize, Serialize},
};

/// Check whether the latest restore needs intervention.
#[derive(Serialize)]
pub struct RecoveryStatus {}

impl RpcRequest for RecoveryStatus {
  type Response = Option<RestoreStatus>;

  const METHOD: &'static str = "session.active.exchange.recovery";
}

/// Progress of the latest workspace restore.
#[derive(Debug, Deserialize)]
pub struct RestoreStatus {
  /// Whether a stopped restore needs recovery.
  pub pending: bool,
  /// Whether a live restore still holds its claim.
  pub applying: bool,
}

/// Continue the interrupted restore after the native rewind failed.
#[derive(Serialize)]
#[serde(tag = "action", rename = "continue")]
pub struct ContinueRestore {}

impl RpcRequest for ContinueRestore {
  type Response = RestoreResult;

  const METHOD: &'static str = RecoveryStatus::METHOD;
}

/// Preview the inverse of the latest workspace restore.
#[derive(Serialize)]
#[serde(tag = "action", rename = "undo")]
pub struct ReverseRestore {}

impl RpcRequest for ReverseRestore {
  type Response = RestorePreview;

  const METHOD: &'static str = RecoveryStatus::METHOD;
}

/// Preview a workspace rollback to a saved exchange.
#[derive(Serialize)]
pub struct PrepareRollback {
  exchange_id: String,
}

impl PrepareRollback {
  /// Select the exchange, leaving the owner to capture its current latest
  /// exchange.
  pub fn new(exchange_id: impl Into<String>) -> Self {
    Self {
      exchange_id: exchange_id.into(),
    }
  }
}

impl RpcRequest for PrepareRollback {
  type Response = RestorePreview;

  const METHOD: &'static str = "session.active.exchange.rollback.prepare";
}

/// Files and warnings retained under a restore preview.
#[derive(Deserialize)]
pub struct RestorePreview {
  preview_id: String,
  pub files: usize,
  pub warnings: Vec<String>,
}

impl RestorePreview {
  /// Apply exactly the preview the caller inspected.
  pub fn apply(self) -> ApplyRollback {
    ApplyRollback {
      preview_id: self.preview_id,
    }
  }
}

/// Apply a prepared workspace rollback.
#[derive(Serialize)]
pub struct ApplyRollback {
  preview_id: String,
}

impl RpcRequest for ApplyRollback {
  type Response = RestoreResult;

  const METHOD: &'static str = "session.active.exchange.rollback.apply";
}

/// Rewind only the conversation between the two observed exchanges.
#[derive(Serialize)]
#[serde(tag = "scope", rename = "conversation")]
pub struct Undo {
  pub operation_id: String,
  pub exchange_id: String,
  pub latest_exchange_id: String,
}

impl RpcRequest for Undo {
  type Response = RestoreResult;

  const METHOD: &'static str = ApplyRollback::METHOD;
}
