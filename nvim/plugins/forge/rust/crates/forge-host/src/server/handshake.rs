use {
  super::{reader::Reader, writer::log_response},
  crate::{
    error::{Context, Result, ensure},
    router::IncomingRequest,
    rpc::{CacheStatus, HostInitialize, Initialized, VersionMismatch},
    services::{EventOptions, SHUTDOWN_DEADLINE, Services},
  },
  forge_protocol::{message::{Message, Response}, outbound::{self, RequestTrace}},
  serde::Deserialize,
  std::sync::Arc,
  tokio::io::{AsyncWrite, AsyncWriteExt},
};

pub(super) struct Handshake {
  pub(super) services: Services,
  pub(super) bytes: Vec<u8>,
  pub(super) trace: Arc<RequestTrace>,
  pub(super) events: EventOptions,
}

/// Reject incompatible editors before creating services. A delivered rejection ends the connection normally.
pub(super) async fn initialize(
  reader: &mut Reader,
  output: &mut (impl AsyncWrite + Unpin),
) -> Result<Option<Handshake>> {
  let envelope = reader
    .next_request()
    .await
    .context("decode Forge initialize request")?
    .context("Forge client closed before initialize")?;
  ensure!(envelope.request.method == "host.initialize", "first Forge request must initialize the host");
  let trace = envelope.trace();
  if let Err(error) = envelope.validate_context() {
    return reject_invalid(output, &trace, error).await;
  }
  if !compatible(&envelope) {
    let response = Response::failure_with_details(
      trace.request_id,
      "protocol_mismatch",
      "Forge client and host wire versions differ. Rebuild Forge and restart the client.",
      VersionMismatch { expected_version: crate::WIRE_VERSION },
    )?;
    reject(output, &trace, response).await?;
    return Ok(None);
  }
  let options = envelope
    .request
    .decode_params()
    .context("decode Forge host handshake")
    .and_then(validate);
  let options = match options {
    Ok(options) => options,
    Err(error) => return reject_invalid(output, &trace, error).await,
  };
  finish(Services::new()?, options, trace, output).await
}

fn compatible(envelope: &IncomingRequest) -> bool {
  // Reject older clients before validating the current host's configuration
  // fields.
  #[derive(Deserialize)]
  struct Version {
    protocol_version: u32,
  }
  envelope
    .request
    .decode_params::<Version>()
    .is_ok_and(|version| version.protocol_version == crate::WIRE_VERSION)
}

fn validate(initialize: HostInitialize) -> Result<HostInitialize> {
  if let Some(path) = &initialize.git_config_cache_path {
    ensure!(path.is_absolute(), "Git configuration cache must be an absolute path");
  }
  if let Some(directory) = &initialize.recovery_directory {
    ensure!(directory.is_absolute(), "GitHub recovery directory must be an absolute path");
  }
  if let Some(directory) = &initialize.status_ignored_directory {
    ensure!(directory.is_absolute(), "Status ignored directory must be an absolute path");
  }
  if let Some(path) = &initialize.status_exit_log {
    ensure!(path.is_absolute(), "Status exit log must be an absolute path");
  }
  if let Some(root) = &initialize.history_data_root {
    ensure!(root.is_absolute(), "Harness data root must be an absolute path");
  }
  Ok(initialize)
}

/// Stop any services already started if configuration or response encoding fails.
pub(super) async fn finish(
  services: Services,
  mut options: HostInitialize,
  trace: Arc<RequestTrace>,
  output: &mut (impl AsyncWrite + Unpin),
) -> Result<Option<Handshake>> {
  let events = EventOptions {
    status_send_timing: options.status_send_timing,
    exit_log: options.status_exit_log.take(),
  };
  let error = match configure_services(&services, options).await {
    Ok(cache) => match encode_success(&services, trace.request_id, cache) {
      Ok(bytes) => return Ok(Some(Handshake { services, bytes, trace, events })),
      Err(error) => Some(error),
    },
    Err(error) => reject_invalid(output, &trace, error).await.err(),
  };
  let cleanup = tokio::time::timeout(SHUTDOWN_DEADLINE, services.shutdown())
    .await
    .context("Forge runtime shutdown deadline expired")
    .flatten();
  let failures = error.into_iter().chain(cleanup.err());
  crate::HostError::combine_all(failures).map_or(Ok(None), Err)
}

async fn configure_services(
  services: &Services,
  options: HostInitialize,
) -> Result<Option<CacheStatus>> {
  if let Some(root) = options.history_data_root {
    services
      .history_data_root
      .set(root)
      .map_err(|_| crate::HostError::Rejected("Harness data root already configured".into()))?;
  }
  services
    .repositories
    .diagnostic_skip_line_stats
    .store(options.diagnostic_skip_line_stats, std::sync::atomic::Ordering::Relaxed);
  if let Some(level) = options.log_level {
    let _ = services.harness.default_log_level.set(level);
  }
  if let Some(command) = options.math_converter {
    services.markdown_math.configure(command)?;
  }
  if let Some(directory) = options.recovery_directory {
    services.github.configure_recovery(directory)?;
  }
  if let Some(directory) = options.status_ignored_directory {
    services
      .status
      .configure_ignored_directory(directory)?;
  }
  Ok(configure_cache(services, options.git_config_cache_path).await)
}

async fn configure_cache(
  services: &Services,
  path: Option<std::path::PathBuf>,
) -> Option<CacheStatus> {
  let path = path?;
  let configured: Result<&'static str> = async {
    services
      .repositories
      .reads
      .submit(move |_| forge_git::config_location::configure(&path))
      .map_err(forge_git::GitError::from)?
      .finish()
      .await
      .map_err(crate::HostError::from)
  }
  .await;
  let cache = match configured {
    Ok(state) => CacheStatus {
      state: state.into(),
      warning: None,
    },
    Err(error) => CacheStatus {
      state: "error".into(),
      warning: Some(format!("Git configuration location cache: {error:#}")),
    },
  };
  Some(cache)
}

fn encode_success(services: &Services, id: u64, cache: Option<CacheStatus>) -> Result<Vec<u8>> {
  let response = Response::success(id, Initialized {
    protocol_version: crate::WIRE_VERSION,
    provider_registry: provider_registry(services),
    git_config_cache: cache,
  })?;
  Ok(outbound::encode(&Message::Response(response), forge_protocol::MAX_FRAME_BYTES)?)
}

fn provider_registry(services: &Services) -> serde_json::Value {
  let providers = services.harness.providers;
  serde_json::json!({
      "default_provider": providers.default_id(),
      "providers": providers.descriptors(),
  })
}

async fn reject_invalid(
  output: &mut (impl AsyncWrite + Unpin),
  trace: &RequestTrace,
  error: crate::HostError,
) -> Result<Option<Handshake>> {
  let response = Response::failure(trace.request_id, "invalid_request", error.diagnostic_message());
  reject(output, trace, response).await?;
  Ok(None)
}

async fn reject(
  output: &mut (impl AsyncWrite + Unpin),
  trace: &RequestTrace,
  response: Response,
) -> Result<()> {
  let error_code = response
    .error()
    .map_or_else(|| "unknown".to_owned(), |error| error.code.clone());
  tracing::error!(
      target: "forge::record",
      event_name = "ipc.request.failed",
      direction = "outgoing",
      request_id = trace.request_id,
      method = %trace.method,
      session_id = trace.session_id.as_deref().unwrap_or("global"),
      error_code,
  );
  let bytes = outbound::encode(&Message::Response(response), forge_protocol::MAX_FRAME_BYTES)?;
  let written = async {
    output.write_all(&bytes).await?;
    output
      .flush()
      .await
      .context("flush Forge handshake rejection")
  }
  .await;
  log_response(
    trace.request_id,
    Some(trace),
    Some(&error_code),
    false,
    bytes.len(),
    written.is_ok(),
  );
  written
}
