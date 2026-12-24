//! Typed requests and responses owned by the executable's host connection.

/// Translate Git requests, progress and receipts.
pub(crate) mod git;

/// Preview document requests and progress events.
pub(crate) mod markdown_preview;
/// Request parsing and generation checks for source styling.
pub(crate) mod markdown_source_style;

pub use self::{
    markdown_preview::{PreviewRequest, SuggestionContext},
    markdown_source_style::{SourceStyleRequest, SourceStyleResult},
};
pub use forge_harness::harness::sessions::commit_message::{
    Comparison, GeneratedMessage, GenerationInput, GenerationRequest,
};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

/// Configure host services before admitting any application requests.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct HostInitialize {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub log_level: Option<forge_trace::LogLevel>,
    pub protocol_version: u32,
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

impl HostInitialize {
    /// Negotiate the protocol version embedded in this host.
    pub fn current() -> Self {
        Self {
            protocol_version: crate::WIRE_VERSION,
            ..Self::default()
        }
    }
}

impl RpcRequest for HostInitialize {
    const METHOD: &'static str = "host.initialize";
    type Response = Initialized;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct Initialized {
    pub provider_registry: serde_json::Value,
    pub protocol_version: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub git_config_cache: Option<CacheStatus>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct CacheStatus {
    pub state: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub warning: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct VersionMismatch {
    pub expected_version: u32,
}

#[derive(Serialize)]
pub struct Shutdown {}

impl RpcRequest for Shutdown {
    const METHOD: &'static str = "host.shutdown";
    type Response = ShutdownResult;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct ShutdownResult {
    pub shutdown: bool,
}

/// Select service-only initialization or open a conversation with the supplied configuration.
#[derive(Serialize, Deserialize)]
pub struct InitializeSession {
    #[serde(default, deserialize_with = "services_only")]
    pub services_only: bool,
    #[serde(flatten)]
    pub initialize: forge_harness::session::InitializeRequest,
}

impl RpcRequest for InitializeSession {
    const METHOD: &'static str = "session.initialize";
    type Response = SessionOpening;
}

/// Service-only initialization may succeed without opening a session.
#[derive(Deserialize)]
pub struct SessionOpening {
    pub session: Option<forge_harness::session::SessionInfo>,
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
    const METHOD: &'static str = "repository.revision.list";
    type Response = RevisionPage;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct RevisionPage {
    pub revision: u64,
    pub repository: String,
    pub reference_digest: String,
    pub offset: usize,
    pub next_offset: usize,
    pub total_bytes: usize,
    pub count: usize,
    pub data: String,
}

/// Extract the displayed Markdown and link destinations from the rendered preview.
#[derive(Deserialize)]
pub struct PreviewContent {
    pub generation: u64,
    pub block: forge_buffer::block::BufferBlock,
    pub link: Vec<PreviewLink>,
}

/// Connect an activation range in the rendered block to its destination.
#[derive(Deserialize)]
pub struct PreviewLink {
    pub target: forge_buffer::identity::TargetId,
    pub destination: String,
}

impl RpcRequest for PreviewRequest {
    const METHOD: &'static str = "markdown.preview";
    type Response = PreviewContent;
}

impl RpcRequest for SourceStyleRequest {
    const METHOD: &'static str = "markdown.source_style";
    type Response = SourceStyleResult;
}

/// Retain the initialization diagnostic for a non-boolean mode.
fn services_only<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
    bool::deserialize(input)
        .map_err(|_| serde::de::Error::custom("services_only must be a boolean"))
}
