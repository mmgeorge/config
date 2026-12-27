//! Typed requests and responses owned by the executable's host connection.

/// Translate Git requests, progress and receipts.
pub mod git;

/// Preview document requests and progress events.
pub(crate) mod markdown_preview;
/// Request parsing and generation checks for source styling.
pub(crate) mod markdown_source_style;

pub use {
  self::{markdown_preview::PreviewRequest, markdown_source_style::SourceStyleRequest},
  crate::plan_flow_image::{GridRequest, RenderRequest, RenderResult},
};
use {
  forge_protocol::RpcRequest,
  serde::{Deserialize, Serialize},
  std::path::PathBuf,
};

/// Prune only the history root configured by the editor handshake.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PruneHistory {}

impl RpcRequest for PruneHistory {
  type Response = forge_harness::history::PruneReport;

  const METHOD: &'static str = "history.prune";
}

/// Configure host services before admitting any application requests.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct HostInitialize {
  #[serde(skip_serializing_if = "Option::is_none")]
  pub log_level: Option<forge_trace::LogLevel>,
  pub protocol_version: u32,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub history_data_root: Option<PathBuf>,
  #[serde(default, skip_serializing_if = "std::ops::Not::not")]
  pub diagnostic_skip_line_stats: bool,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub math_converter: Option<Vec<String>>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub recovery_directory: Option<PathBuf>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub status_ignored_directory: Option<PathBuf>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub status_exit_log: Option<PathBuf>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub git_config_cache_path: Option<PathBuf>,
  #[serde(default, skip_serializing_if = "std::ops::Not::not")]
  #[serde(rename = "status_delivery_timing")]
  pub status_send_timing: bool,
}

impl RpcRequest for HostInitialize {
  type Response = Initialized;

  const METHOD: &'static str = "host.initialize";
}

#[derive(Debug, Serialize, Deserialize)]
pub struct Initialized {
  pub(crate) provider_registry: serde_json::Value,
  pub protocol_version: u32,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) git_config_cache: Option<CacheStatus>,
}

#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct CacheStatus {
  pub(crate) state: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) warning: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct VersionMismatch {
  pub expected_version: u32,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct ShutdownResult {
  pub shutdown: bool,
}

/// Request the first page or continue the same repository revision snapshot.
#[derive(Default, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RevisionRequest {
  pub workspace: PathBuf,
  pub revision: Option<u64>,
  pub repository: Option<String>,
  pub reference_digest: Option<String>,
  #[serde(default)]
  pub offset: usize,
}

impl RpcRequest for RevisionRequest {
  type Response = RevisionPage;

  const METHOD: &'static str = "repository.revision.list";
}

#[derive(Debug, Serialize, Deserialize)]
pub struct RevisionPage {
  pub(crate) revision: u64,
  pub(crate) repository: String,
  pub(crate) reference_digest: String,
  pub(crate) offset: usize,
  pub(crate) next_offset: usize,
  pub(crate) total_bytes: usize,
  pub(crate) count: usize,
  pub(crate) data: String,
}
