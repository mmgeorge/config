//! Typed requests and responses owned by the executable's host connection.

pub use crate::runtime::{
    commit_message::{Comparison, GenerationInput, GenerationRequest},
    markdown_preview::{PreviewRequest, SuggestionContext},
    markdown_source_style::{SourceStyleRequest, SourceStyleResult},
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
    pub status_delivery_timing: bool,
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
    pub initialize: forge_harness::broker::InitializeRequest,
}

impl RpcRequest for InitializeSession {
    const METHOD: &'static str = "session.initialize";
    type Response = SessionOpening;
}

/// Service-only initialization may succeed without opening a session.
#[derive(Deserialize)]
pub struct SessionOpening {
    pub session: Option<forge_harness::session::HarnessSession>,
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

/// Read the completion status and optional commit message.
#[derive(Deserialize)]
pub struct GeneratedMessage {
    pub state: String,
    pub message: Option<String>,
}

impl RpcRequest for GenerationRequest {
    const METHOD: &'static str = "repository.generation";
    type Response = GeneratedMessage;
}

/// Retain the initialization diagnostic for a non-boolean mode.
fn services_only<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
    bool::deserialize(input)
        .map_err(|_| serde::de::Error::custom("services_only must be a boolean"))
}
