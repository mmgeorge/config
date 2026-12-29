use {
  forge_rpc_macros::commands,
  crate::{error::{Context, Result}, router::Router, rpc::{markdown_preview, markdown_source_style}},
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_github::{remote::GithubClient, service::GithubService},
  forge_github_view::service::ReviewService,
  forge_harness::{harness::sessions::HarnessHost, markdown_math::MarkdownMath, protocol::RuntimeMethod},
  forge_protocol::{RequestContext, contract, outbound},
  session_document::{SessionDocumentReply, SessionDocumentRequest, SessionSourceRequest},
  serde::{Deserialize, Serialize},
  std::{
    path::PathBuf,
    sync::Arc,
    time::Duration,
  },
};

/// Time allowed for each host and executor shutdown phase.
pub const SHUTDOWN_DEADLINE: Duration = Duration::from_secs(2);

pub(crate) mod cache;
mod github;
mod session_document;
mod status;
mod status_requests;

/// Editor settings used to construct the host's services.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ServiceConfig {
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

/// Owns shared repository resources for one host without opening a repository
/// at construction.
pub(crate) struct Services {
  diagram_renderer: Arc<crate::plan_flow_image::DiagramRenderer>,
  history_data_root: Option<std::path::PathBuf>,
  stop_pruning: Arc<std::sync::atomic::AtomicBool>,
  markdown_math: Arc<MarkdownMath>,
  previews: Arc<forge_diff_view::view::suggestion::SuggestionStore>,
  text: Arc<forge_spelling::TextCorrectionService>,
  syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  status: Arc<forge_status::StatusService>,
  status_events: Option<tokio_util::task::AbortOnDropHandle<Result<()>>>,
  exit_log: Option<std::path::PathBuf>,
  status_send_timing: bool,
  sources: Arc<forge_source_view::source_document::SourceDocumentService>,
  issues: Arc<forge_github_view::issues::editor::IssueDocumentService>,
  repositories: Arc<RepositoryStore>,
  diff: Arc<DiffEngine>,
  harness: Arc<HarnessHost>,
  github: Arc<GithubService>,
  review: Arc<ReviewService>,
  github_remote: Arc<GithubClient>,
}

#[commands]
impl Services {
  pub(crate) fn new(config: ServiceConfig) -> Result<Self> {
    let markdown_math = Arc::new(MarkdownMath::default());
    if let Some(command) = config.math_converter {
      markdown_math.configure(command)?;
    }
    let github = GithubService::default();
    if let Some(directory) = config.recovery_directory {
      github.configure_recovery(directory)?;
    }
    let github_remote = Arc::new(GithubClient::new("gh".into())?);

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
    );
    if let Some(directory) = config.status_ignored_directory {
      status.configure_ignored_directory(directory)?;
    }
    let sources = forge_source_view::source_document::SourceDocumentService::new(
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
    );
    let harness = HarnessHost::new(
      forge_providers::catalog(),
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
    )
    .with_markdown_math(Arc::clone(&markdown_math));
    if let Some(level) = config.log_level {
      let _ = harness.default_log_level.set(level);
    }
    let review = ReviewService::new(
      github.clone(),
      github_remote.clone(),
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
    );
    let issues = forge_github_view::issues::editor::IssueDocumentService::new(
      github.clone(),
      github_remote.clone(),
      forge_buffer::edit::EditBudget::default(),
      pool,
    );
    Ok(Self {
      diagram_renderer: Default::default(),
      history_data_root: config.history_data_root,
      stop_pruning: Default::default(),
      markdown_math,
      previews: Default::default(),
      text: Arc::new(forge_spelling::TextCorrectionService::new()),
      syntax,
      status: Arc::new(status),
      status_events: None,
      exit_log: config.status_exit_log,
      status_send_timing: config.status_send_timing,
      sources: Arc::new(sources),
      issues: Arc::new(issues),
      repositories,
      diff,
      harness: Arc::new(harness),
      github: Arc::new(github),
      review: Arc::new(review),
      github_remote,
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
    router.install(self.github_remote.clone());
    router.install(self.review.clone());
    router.install(self.issues.clone());
    router.install(self.harness.clone());
    router.install(self.diagram_renderer.clone());
    self.install_harness(&mut router);
    self.install_diagram_render(&mut router);
    router
  }

  /// Bind the editor before sharing services with request tasks.
  pub(crate) fn connect(mut self, sink: &outbound::Sender) -> Arc<Self> {
    self.status_events = Some(status::start(&self.status, sink, self.status_send_timing));
    Arc::new(self)
  }

  /// Finish work that depends on repository and analysis workers before stopping them.
  pub(crate) async fn shutdown(&self) -> Result<()> {
    if let Some(events) = &self.status_events {
      events.abort();
    }
    self.stop_pruning.store(true, std::sync::atomic::Ordering::Release);
    self.sources.close_all();
    self.syntax.close();

    let (status, harness, diagram_renderer, text, review, issues, storage, remote) = tokio::join!(
      status::shutdown(&self.status, self.exit_log.as_deref()),
      self.harness.shutdown(SHUTDOWN_DEADLINE),
      self.diagram_renderer.shutdown(),
      self.text.shutdown(SHUTDOWN_DEADLINE),
      self.review.shutdown(SHUTDOWN_DEADLINE),
      self.issues.shutdown(SHUTDOWN_DEADLINE),
      self.github.shutdown(SHUTDOWN_DEADLINE),
      self.github_remote.shutdown(SHUTDOWN_DEADLINE),
    );
    let (repositories, analysis) = tokio::join!(
      self.repositories.shutdown(SHUTDOWN_DEADLINE),
      self.diff.shutdown(SHUTDOWN_DEADLINE),
    );

    let results = [
      status,
      harness.context("shut down Harness sessions"),
      diagram_renderer,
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

  fn install_harness(&self, router: &mut Router) {
    let harness = self.harness.clone();
    router.register("session.initialize", Box::new(move |context, mut request| {
      let params = request.take_params()?;
      let harness = harness.clone();
      Ok(Box::pin(async move {
        Ok(harness.initialize_session(context.id(), params, context.sender()).await?)
      }))
    }));
    let harness = self.harness.clone();
    router.register("repository.generation", Box::new(move |context, mut request| {
      let work = harness.admit_generation(request.id, request.take_params()?)?;
      let harness = harness.clone();
      Ok(Box::pin(async move {
        let result = harness.generate_commit_message(work).await?;
        Ok(context.reply(result).await?)
      }))
    }));
    self.install_runtime(router);
  }

  fn install_runtime(&self, router: &mut Router) {
    for &(name, ref policy) in contract::METHODS {
      let Ok(method) = RuntimeMethod::decode(name) else { continue };
      let harness = self.harness.clone();
      router.register(name, Box::new(move |context, request| {
        let task = harness.clone().dispatch(context, method, policy, request)?;
        Ok(Box::pin(async move { Ok(task.await?) }))
      }));
    }
  }

  fn install_diagram_render(&self, router: &mut Router) {
    let diagram_renderer = self.diagram_renderer.clone();
    router.register("plan.diagram.render", Box::new(move |context, mut request| {
      let render = diagram_renderer.prepare(request.take_params()?)?;
      Ok(Box::pin(async move {
        let result = render.render().await?;
        Ok(context.reply(result).await?)
      }))
    }));
  }

  #[command("repository.status.context")]
  async fn status_context(
    &self,
    request: forge_status::rpc::StatusContextRequest,
  ) -> Result<status_requests::StatusContextReply> {
    status_requests::context(&self.status, &self.sources, request).await
  }

  #[command("repository.status.document")]
  async fn status_document(
    &self,
    request: forge_status::rpc::StatusRequest,
    context: &RequestContext,
  ) -> Result<status_requests::StatusDocumentReply> {
    status_requests::document(&self.status, request, context).await
  }

  #[command("session.active.document")]
  async fn session_document(
    &self,
    request: SessionDocumentRequest,
    context: &RequestContext,
  ) -> Result<SessionDocumentReply> {
    let session = context.session_id().map(str::to_owned);
    match request {
      SessionDocumentRequest::Source(SessionSourceRequest::OpenDiff { document, input }) => {
        let source = self.harness.saved_diff(session, input).await?;
        let opened = self.sources.open_saved_diff(document, "Saved diff".into(), source).await?;
        Ok(SessionDocumentReply::Source(opened))
      },
      SessionDocumentRequest::View(view) => {
        Ok(SessionDocumentReply::View(self.harness.view(session, view).await?))
      },
    }
  }

  #[command("markdown.preview")]
  async fn preview(
    &self,
    operation: markdown_preview::Operation,
    context: &RequestContext,
  ) -> Result<Option<markdown_preview::PreviewResult>> {
    match operation {
      markdown_preview::Operation::Release(request) => {
        self.previews.release(request.id, request.release_generation);
        Ok(None)
      },
      markdown_preview::Operation::Render(request) => {
        markdown_preview::render(
          &self.markdown_math, &self.previews, &self.syntax, &self.diff, context, request,
        ).await.map(Some)
      },
    }
  }

  #[command("markdown.source_style")]
  async fn source_style(
    &self,
    request: markdown_source_style::SourceStyleRequest,
  ) -> Result<markdown_source_style::SourceStyleResult> {
    markdown_source_style::style(&self.syntax, request).await
  }

  #[command("github.repository.metadata")]
  async fn repository_metadata(&self, params: github::MetadataParams) -> Result<github::RepositoryMetadata> {
    Ok(self.github.metadata(self.github_remote.clone(), params.cache_directory, params.request).await?)
  }

  #[command("github.notification.list")]
  async fn notification_list(&self, params: github::NotificationPageParams) -> Result<github::NotificationPage> {
    Ok(self.github.notification_page(params.directory, self.github_remote.clone(), params.request).await?)
  }

  #[command("github.notification.action")]
  async fn notification_action(
    &self,
    params: github::NotificationActionParams,
  ) -> Result<github::NotificationActionResult> {
    Ok(self.github.notification_action(self.github_remote.clone(), params).await?)
  }

  #[command("history.prune")]
  async fn prune(&self, _: crate::rpc::PruneHistory) -> Result<forge_harness::history::PruneReport> {
    let root = self.history_data_root.clone().context("Missing history data root")?;
    let stop = self.stop_pruning.clone();
    Ok(tokio::task::spawn_blocking(move || {
      forge_harness::history::prune_history_until(&root, &stop)
    }).await.context("Join history maintenance")??)
  }

  #[command("cache.usage")]
  async fn cache(&self, _: serde::de::IgnoredAny) -> Result<crate::services::cache::CacheUsage> {
    Ok(crate::services::cache::usage(self).await)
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
