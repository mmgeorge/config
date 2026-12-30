use {
  crate::{error::{Context, Result}, router::Router, status},
  forge_diagram::DiagramRenderer,
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_github::{Github, GithubShutdown},
  forge_harness::harness::sessions::HarnessService,
  forge_markdown::{MarkdownService, math::MarkdownMath},
  forge_protocol::{RequestContext, outbound},
  forge_rpc_macros::commands,
  forge_source_view::source_document::SourceOpen,
  serde::{Deserialize, Serialize},
  std::{
    path::PathBuf,
    sync::Arc,
    time::Duration,
  },
};

/// Time allowed for each host and executor shutdown phase.
pub const SHUTDOWN_DEADLINE: Duration = Duration::from_secs(2);

/// Editor settings used to construct the host's services.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct HostConfig {
  #[serde(skip_serializing_if = "Option::is_none")]
  pub log_level: Option<forge_trace::LogLevel>,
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
  #[serde(default, skip_serializing_if = "std::ops::Not::not")]
  #[serde(rename = "status_delivery_timing")]
  pub status_send_timing: bool,
}

/// Construct, route and shut down the services used by one editor connection.
pub(crate) struct Host {
  diagram_renderer: Arc<DiagramRenderer>,
  markdown: Arc<MarkdownService>,
  text: Arc<forge_spelling::TextCorrectionService>,
  syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  pub(crate) status: Arc<forge_status::StatusService>,
  status_events: Option<tokio_util::task::AbortOnDropHandle<Result<()>>>,
  exit_log: Option<std::path::PathBuf>,
  status_send_timing: bool,
  sources: Arc<forge_source_view::source_document::SourceDocumentService>,
  repositories: Arc<RepositoryStore>,
  diff: Arc<DiffEngine>,
  harness: Arc<HarnessService>,
  github: Arc<Github>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OpenSavedDiff {
  document: forge_buffer::identity::DocumentId,
  input: forge_buffer::input::DocumentInput,
}

#[commands]
impl Host {
  pub(crate) fn new(config: HostConfig) -> Result<Self> {
    let markdown_math = Arc::new(MarkdownMath::default());
    if let Some(command) = config.math_converter {
      markdown_math.configure(command)?;
    }
    let repositories = Arc::new(RepositoryStore::default());
    repositories.diagnostic_skip_line_stats.store(
      config.diagnostic_skip_line_stats,
      std::sync::atomic::Ordering::Relaxed,
    );
    let pool = Arc::new(
      forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
        workers: std::thread::available_parallelism()
          .map_or(1, |count| count.get().saturating_sub(1).clamp(1, 4)),
        jobs: 4,
      })
      .with_profiler(Arc::new(DiffProfiler)),
    );
    let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
    let diff = DiffEngine::new(repositories.analysis.clone(), syntax.clone(), pool.clone());
    let status = forge_status::StatusService::new(
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
      config.status_ignored_directory,
    )?;
    let sources = forge_source_view::source_document::SourceDocumentService::new(
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
    );
    let harness = HarnessService::new(
      forge_providers::catalog(),
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
      Some(Arc::clone(&markdown_math)),
      config.log_level,
    ).with_history_root(config.history_data_root);
    let github = Github::new(
      "gh".into(),
      config.recovery_directory,
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
      pool,
    )?;
    Ok(Self {
      diagram_renderer: Default::default(),
      markdown: Arc::new(MarkdownService::new(markdown_math, syntax.clone(), diff.clone())),
      text: Arc::new(forge_spelling::TextCorrectionService::new()),
      syntax,
      status: Arc::new(status),
      status_events: None,
      exit_log: config.status_exit_log,
      status_send_timing: config.status_send_timing,
      sources: Arc::new(sources),
      repositories,
      diff,
      harness: Arc::new(harness),
      github: Arc::new(github),
    })
  }

  /// Install the commands once. Shutdown retains the same service instances.
  pub(crate) fn router(self: &Arc<Self>) -> Router {
    let mut router = Router::default();
    router.install(self.clone());
    router.install(self.repositories.clone());
    router.install(self.text.clone());
    router.install(self.sources.clone());
    router.install(self.status.clone());
    router.install(self.github.clone());
    router.install(self.harness.clone());
    router.install(self.diagram_renderer.clone());
    router.install(self.markdown.clone());
    router
  }

  /// Bind the editor before sharing services with request tasks.
  pub(crate) fn connect(mut self, sink: &outbound::Sender) -> Arc<Self> {
    self.status_events = Some(status::start(&self.status, sink, self.status_send_timing));
    Arc::new(self)
  }

  /// Resolve the transcript selection before publishing an independent source document.
  #[command("session.diff.open")]
  async fn open_saved_diff(
    &self,
    request: OpenSavedDiff,
    context: &RequestContext,
  ) -> Result<SourceOpen> {
    let session = context.session_id().map(str::to_owned);
    let source = self.harness.saved_diff(session, request.input).await?;
    Ok(self.sources.open_saved_diff(request.document, "Saved diff".into(), source).await?)
  }

  /// Finish work that depends on repository and analysis workers before stopping them.
  pub(crate) async fn shutdown(&self) -> Result<()> {
    if let Some(events) = &self.status_events {
      events.abort();
    }
    self.sources.close_all();
    self.syntax.close();

    let (status, harness, diagram_renderer, text, github) = tokio::join!(
      status::shutdown(&self.status, self.exit_log.as_deref()),
      self.harness.shutdown(SHUTDOWN_DEADLINE),
      self.diagram_renderer.shutdown(SHUTDOWN_DEADLINE),
      self.text.shutdown(SHUTDOWN_DEADLINE),
      self.github.shutdown(SHUTDOWN_DEADLINE),
    );
    let (repositories, analysis) = tokio::join!(
      self.repositories.shutdown(SHUTDOWN_DEADLINE),
      self.diff.shutdown(SHUTDOWN_DEADLINE),
    );

    let GithubShutdown { review, issues, storage, remote } = github;
    let results = [
      status,
      harness.context("shut down Harness sessions"),
      diagram_renderer.map_err(crate::HostError::from),
      text.context("shut down text correction"),
      review.context("shut down GitHub reviews"),
      issues.context("shut down GitHub issues"),
      storage.context("shut down GitHub storage"),
      remote.context("shut down native GitHub reads"),
      repositories.context("shut down repositories"),
      analysis.context("shut down analysis"),
    ];
    // Report every failure, keeping the first as the process error.
    for error in results.iter().filter_map(|result| result.as_ref().err()) {
      tracing::error!(target: "forge::record", event_name = "service.shutdown.failed", error = %error.diagnostic_message());
    }
    results.into_iter().collect()
  }
}

struct DiffProfiler;

impl forge_syntax::profile::ProfileSink for DiffProfiler {
  fn enabled(&self) -> bool {
    tracing::enabled!(target: "forge::diff::profile", tracing::Level::TRACE)
  }

  fn time_rules(&self) -> bool {
    tracing::enabled!(target: "forge::diff::rule_timing", tracing::Level::TRACE)
  }

  fn record(&self, sample: forge_syntax::profile::Measurement) {
    tracing::trace!(target: "forge::diff::profile",
            operation = sample.operation, parent = sample.parent, phase = sample.phase,
            outcome = ?sample.outcome, elapsed_ns = sample.elapsed.as_nanos() as u64,
            items = sample.items, bytes = sample.bytes, calls = sample.invocations);
  }
}
