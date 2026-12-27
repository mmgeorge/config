//! Typed requests and responses owned by the executable's host connection.

/// Translate Git requests, progress and receipts.
pub mod git;

/// Preview document requests and progress events.
pub(crate) mod markdown_preview;
/// Request parsing and generation checks for source styling.
pub(crate) mod markdown_source_style;

pub use {
  self::{markdown_preview::PreviewRequest, markdown_source_style::SourceStyleRequest},
  crate::services::ServiceConfig,
  crate::plan_flow_image::{GridRequest, RenderRequest, RenderResult},
};
use {
  crate::{HostError, error::{Context, Result, ensure}},
  forge_protocol::{RpcRequest, credit::Consumption, message::{Request, Response}},
  serde::{Deserialize, Serialize},
  std::path::PathBuf,
};

/// Wire request and its editor-supplied session scope.
#[derive(Deserialize)]
pub(crate) struct IncomingRequest {
  #[serde(default)]
  pub(crate) session_id: Option<String>,
  #[serde(flatten)]
  pub(crate) request: Request,
}

impl IncomingRequest {
  /// Decode the acknowledgement count while draining output.
  pub(crate) fn consumed_frames(&self) -> Result<usize> {
    ensure!(self.request.method == Consumption::METHOD, "request arrived after shutdown");
    Ok(self.request.decode_params::<Consumption>()?.frames)
  }

  pub(crate) fn validate_context(&self) -> Result<()> {
    forge_protocol::contract::method_policy(&self.request.method)
      .context("unknown Forge method")?
      .validate_session(self.session_id.as_deref())
      .map_err(crate::HostError::Rejected)
  }
}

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
pub struct HandshakeRequest {
  pub protocol_version: u32,
  #[serde(flatten)]
  pub config: ServiceConfig,
}

impl TryFrom<IncomingRequest> for HandshakeRequest {
  type Error = HostError;

  fn try_from(incoming: IncomingRequest) -> Result<Self> {
    ensure!(
      incoming.request.method == Self::METHOD,
      "first Forge request must initialize the host"
    );
    incoming.validate_context()?;
    let request = incoming.request;
    // An incompatible editor may send fields the current schema rejects.
    let version = request
      .params
      .get("protocol_version")
      .and_then(serde_json::Value::as_u64);
    if version != Some(u64::from(crate::WIRE_VERSION)) {
      return Err(HostError::ProtocolMismatch);
    }
    request
      .decode_params::<Self>()
      .context("decode Forge host handshake")?
      .validate()
  }
}

impl HandshakeRequest {
  fn validate(self) -> Result<Self> {
    for (path, label) in [
      (&self.config.recovery_directory, "GitHub recovery directory"),
      (&self.config.status_ignored_directory, "Status ignored directory"),
      (&self.config.status_exit_log, "Status exit log"),
      (&self.config.history_data_root, "Harness data root"),
    ] {
      if let Some(path) = path {
        ensure!(path.is_absolute(), "{label} must be an absolute path");
      }
    }
    Ok(self)
  }
}

impl RpcRequest for HandshakeRequest {
  type Response = HandshakeResponse;

  const METHOD: &'static str = "host.initialize";
}

#[derive(Debug, Serialize, Deserialize)]
pub struct HandshakeResponse {
  pub(crate) provider_registry: serde_json::Value,
  pub protocol_version: u32,
}

impl HandshakeResponse {
  pub(crate) fn rejection(id: u64, error: HostError) -> Result<Response> {
    if matches!(error, HostError::ProtocolMismatch) {
      let details = VersionMismatch { expected_version: crate::WIRE_VERSION };
      return Ok(Response::failure_with_details(id, "protocol_mismatch", error.to_string(), details)?);
    }
    Ok(Response::failure(id, "invalid_request", error.diagnostic_message()))
  }

  pub(crate) fn new() -> Self {
    let providers = forge_providers::catalog();
    Self {
      protocol_version: crate::WIRE_VERSION,
      provider_registry: serde_json::json!({
        "default_provider": providers.default_id(),
        "providers": providers.descriptors(),
      }),
    }
  }
}

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeGit {
  pub cache_path: PathBuf,
}

impl RpcRequest for InitializeGit {
  type Response = CacheStatus;

  const METHOD: &'static str = "git.initialize";
}

#[derive(Debug, Serialize, Deserialize)]
pub struct CacheStatus {
  pub(crate) state: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) warning: Option<String>,
}

impl From<Result<&'static str, forge_git::GitError>> for CacheStatus {
  fn from(configured: Result<&'static str, forge_git::GitError>) -> Self {
    match configured {
      Ok(state) => Self { state: state.into(), warning: None },
      Err(error) => Self {
        state: "error".into(),
        warning: Some(format!("Git configuration location cache: {error:#}")),
      },
    }
  }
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
