use {
  forge_rpc_macros::commands,
  crate::{error::{Context, Result}, router::Router},
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_github::{remote::GithubClient, service::GithubService},
  forge_github_view::service::ReviewService,
  forge_harness::{harness::sessions::{HarnessHost, InitializeMessage}, markdown_math::MarkdownMath, protocol::RuntimeMethod},
  forge_protocol::{Responder, contract, outbound::MessageSender},
  serde::{Deserialize, Serialize},
  std::{
    path::PathBuf,
    sync::{Arc, Mutex},
    time::Duration,
  },
  tokio::task::JoinHandle,
};

/// Time allowed for each host and executor shutdown phase.
pub const SHUTDOWN_DEADLINE: Duration = Duration::from_secs(2);

pub(crate) mod cache;
mod git;
mod github;
mod issues;
mod markdown;
mod reply;
mod review;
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
  diagrams: Arc<crate::plan_flow_image::Diagrams>,
  pub(crate) history_data_root: Option<std::path::PathBuf>,
  pub(crate) stop_pruning: Arc<std::sync::atomic::AtomicBool>,
  pub(crate) markdown_math: Arc<MarkdownMath>,
  previews: Arc<forge_diff_view::view::suggestion::SuggestionStore>,
  pub(crate) writer: Arc<forge_git::writer::GitWriteService>,
  text: Arc<forge_spelling::TextCorrectionService>,
  pub(crate) syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  status: Arc<forge_status::StatusService>,
  status_events: Mutex<Option<status::StatusEvents>>,
  exit_log: Option<std::path::PathBuf>,
  status_send_timing: bool,
  sources: Arc<forge_source_view::source_document::SourceDocumentService>,
  issues: Arc<forge_github_view::issues::editor::IssueDocumentService>,
  pub(crate) repositories: Arc<RepositoryStore>,
  pub(crate) diff: Arc<DiffEngine>,
  harness: Arc<HarnessHost>,
  github: Arc<GithubService>,
  review: Arc<ReviewService>,
  pub(crate) github_remote: Arc<GithubClient>,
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
    let writer = Arc::new(forge_git::writer::GitWriteService::new(Arc::clone(&repositories)));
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
      Arc::clone(&writer),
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
    let review = ReviewService::with_engines(
      github.clone(),
      Arc::clone(&repositories),
      Arc::clone(&diff),
      Arc::clone(&syntax),
    );
    let issues = forge_github_view::issues::editor::IssueDocumentService::new(
      github.clone(),
      forge_buffer::edit::EditBudget::default(),
      pool,
    );
    Ok(Self {
      diagrams: Default::default(),
      history_data_root: config.history_data_root,
      stop_pruning: Default::default(),
      markdown_math,
      previews: Default::default(),
      writer,
      text: Arc::new(forge_spelling::TextCorrectionService::new()),
      syntax,
      status: Arc::new(status),
      status_events: Mutex::default(),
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
    router.install(Arc::new(git::GitHost {
      repositories: self.repositories.clone(),
      writer: self.writer.clone(),
    }));
    router.install(Arc::new(status_requests::StatusHost {
      status: self.status.clone(),
      repositories: self.repositories.clone(),
      writer: self.writer.clone(),
      sources: self.sources.clone(),
    }));
    self.install_github(&mut router);
    self.install_harness(&mut router);
    self.install_rendering(&mut router);
    router
  }

  fn install_github(&self, router: &mut Router) {
    router.install(self.github.clone());
    router.install(self.github_remote.clone());
    router.install(self.review.clone());
    router.install(Arc::new(github::GithubHost {
      github: self.github.clone(),
      remote: self.github_remote.clone(),
      repositories: self.repositories.clone(),
    }));
    router.install(Arc::new(issues::Issues {
      github: self.github.clone(),
      remote: self.github_remote.clone(),
      documents: self.issues.clone(),
    }));
    router.install(Arc::new(review::ReviewHost {
      review: self.review.clone(),
      remote: self.github_remote.clone(),
    }));
  }

  fn install_harness(&self, router: &mut Router) {
    router.install(self.harness.clone());
    router.install(Arc::new(session_document::SessionDocuments {
      harness: self.harness.clone(),
      sources: self.sources.clone(),
    }));
    let harness = self.harness.clone();
    router.register("session.initialize", Box::new(move |session, mut request, sender| {
      let message = InitializeMessage::new(request.id, session, request.take_params()?, sender);
      let harness = harness.clone();
      Ok(Box::pin(async move { Ok(harness.initialize_session(message).await?) }))
    }));
    let harness = self.harness.clone();
    router.register("repository.generation", Box::new(move |session, mut request, sender| {
      let work = harness.admit_generation(request.id, request.take_params()?)?;
      let reply = Responder::new(request.id, session, sender);
      let harness = harness.clone();
      Ok(Box::pin(async move {
        let result = harness.generate_commit_message(work).await?;
        Ok(reply.send(result).await?)
      }))
    }));
    self.install_runtime(router);
  }

  fn install_runtime(&self, router: &mut Router) {
    for &(name, _) in contract::METHODS {
      let Ok(method) = RuntimeMethod::decode(name) else { continue };
      let harness = self.harness.clone();
      router.register(name, Box::new(move |session, request, sender| {
        let message = harness.enqueue_message(session, method, request, sender)?;
        let harness = harness.clone();
        Ok(Box::pin(async move { Ok(harness.handle_message(message).await?) }))
      }));
    }
  }

  fn install_rendering(&self, router: &mut Router) {
    router.install(Arc::new(markdown::Markdown {
      math: self.markdown_math.clone(),
      previews: self.previews.clone(),
      syntax: self.syntax.clone(),
      diff: self.diff.clone(),
    }));
    router.install(self.diagrams.clone());
    let diagrams = self.diagrams.clone();
    router.register("plan.diagram.render", Box::new(move |session, mut request, sender| {
      let render = diagrams.prepare(request.take_params()?)?;
      let reply = Responder::new(request.id, session, sender);
      Ok(Box::pin(async move { Ok(reply.send(render.render().await?).await?) }))
    }));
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

  /// Bind the editor before sharing services with request tasks.
  pub(crate) fn connect(mut self, sink: &MessageSender) -> Arc<Self> {
    let events = status::StatusEvents::start(&self.status, sink, self.status_send_timing);
    self.status_events = Mutex::new(Some(events));
    Arc::new(self)
  }

  /// Signal feature event forwarding to drain its queue and return its task.
  pub(crate) fn finish_events(&self) -> Option<JoinHandle<Result<()>>> {
    let events = self.status_events.lock().expect("Status events lock").take()?;
    Some(events.finish())
  }

  /// Quiesce Harness, close shared read admission, and report owners
  /// remaining at the deadline.
  pub(crate) async fn shutdown(&self) -> Result<()> {
    self.stop(None).await
  }

  /// Stop forwarding events and settle journaled writes when the editor leaves.
  /// Clients without a receipt destination still drain their replies on input EOF.
  pub(crate) fn detached_shutdown(&self) -> Option<impl Future<Output = Result<()>> + '_> {
    let path = self.exit_log.as_deref()?;
    Some(async move {
      let forwarding = match self.finish_events() {
        Some(task) => Self::abort_events(task).await
          .map_err(|error| error.context("Forge event forwarding failed after editor exit")),
        None => Ok(()),
      };
      let settled = self.stop(Some(path)).await;
      let errors = [forwarding.err(), settled.err()].into_iter().flatten();
      crate::HostError::combine_all(errors).map_or(Ok(()), Err)
    })
  }

  pub(crate) async fn abort_events(task: JoinHandle<Result<()>>) -> Result<()> {
    task.abort();
    match task.await {
      Ok(result) => result,
      Err(error) if error.is_cancelled() => Ok(()),
      Err(error) => Err(error.into()),
    }
  }

  /// Keep repository workers available for journal-owned writes after an editor disconnects.
  async fn stop(&self, exit_log: Option<&std::path::Path>) -> Result<()> {
    self.harness.close_generation();
    self
      .stop_pruning
      .store(true, std::sync::atomic::Ordering::Release);
    self.text.close();
    let tickets = if exit_log.is_some() {
      let tickets = self.status.close_for_editor_exit().await;
      let retained = tickets.iter().map(|(id, _)| *id).collect::<Vec<_>>();
      self.repositories.writes.close_except(&retained);
      tickets
    }
    else {
      self.status.close_all();
      Vec::new()
    };
    self.sources.close_all();
    self.issues.close();
    self.syntax.close();
    let deadline = tokio::time::Instant::now() + SHUTDOWN_DEADLINE;
    self.review.close();
    self.github.close();
    let (harness, diagrams, receipts) =
      tokio::join!(self.harness.shutdown(SHUTDOWN_DEADLINE), self.diagrams.shutdown(), async {
        let Some(path) = exit_log
        else {
          return Ok(());
        };
        let mut failures = Vec::new();
        for (id, ticket) in tickets {
          use std::io::Write;
          let settled = ticket.finish().await;
          let operation_failed = settled.is_err();
          let success = settled.as_ref().is_ok_and(|outcome| {
            outcome.settlement_diagnostic.is_none()
              && (outcome.settled.is_some() || outcome.affected.is_empty())
              && outcome
                .target
                .iter()
                .all(|t| t.state == forge_git::writer::WriteTargetState::Completed)
          });
          let exit_code = settled.as_ref().ok().and_then(|outcome| {
            outcome
              .target
              .iter()
              .find_map(|t| t.exit_code.filter(|code| *code != 0))
          });
          #[derive(serde::Serialize)]
          struct DetachedResult {
            event: &'static str,
            host_pid: u32,
            operation: u64,
            success: bool,
            exit_code: Option<i32>,
          }
          if let Err(error) = settled {
            failures.push(error.into());
          }
          let result = DetachedResult {
            event: "status.detached.settled",
            host_pid: std::process::id(),
            operation: id.value(),
            success,
            exit_code,
          };
          if !success && !operation_failed {
            failures.push(crate::HostError::Rejected(format!(
              "detached Status operation {} did not complete successfully",
              id.value()
            )));
          }
          // A failed receipt must not skip the remaining accepted writes.
          let receipt = serde_json::to_vec(&result)
            .map_err(crate::HostError::from)
            .and_then(|mut bytes| {
              bytes.push(b'\n');
              let mut file = std::fs::OpenOptions::new().append(true).open(path)?;
              file.write_all(&bytes)?;
              Ok(())
            });
          if let Err(error) = receipt {
            failures.push(
              error.context(format!("record detached Status result for operation {}", id.value())),
            );
          }
        }
        match crate::HostError::combine_all(failures) {
          Some(error) => Err(error),
          None => Ok(()),
        }
      });
    let remaining = if exit_log.is_some() {
      SHUTDOWN_DEADLINE
    }
    else {
      deadline.saturating_duration_since(tokio::time::Instant::now())
    };
    self.diff.close();
    let (report, unfinished_analysis, storage, remote, review, issues, generation, text) = tokio::join!(
      self.repositories.shutdown(remaining),
      self.diff.shutdown(remaining),
      self.github.shutdown(remaining),
      self.github_remote.shutdown(remaining),
      self.review.shutdown(remaining),
      self.issues.shutdown(remaining),
      self.harness.drain_generation(remaining),
      self.text.shutdown(remaining),
    );
    let unfinished_mutations = self.repositories.writes.close();
    self.repositories.evict_idle();
    let mut failures = Vec::new();
    if let Err(error) = harness {
      failures.push(crate::HostError::from(error).context("shut down Harness sessions"));
    }
    if let Err(error) = diagrams {
      failures.push(error);
    }
    if let Err(error) = receipts {
      failures.push(error);
    }
    if !report.unfinished.is_empty()
      || !unfinished_mutations.is_empty()
      || unfinished_analysis.unfinished_jobs != 0
      || unfinished_analysis.unfinished_workers != 0
      || storage.unfinished_jobs != 0
      || storage.failed_jobs != 0
      || review.unfinished_jobs != 0
      || issues.unfinished_jobs != 0
    {
      failures.push(crate::HostError::Rejected(format!(
                "Forge shutdown left Harness work unfinished: repository reads {:?}, mutations {:?}, analyses {:?}, issue storage {:?}, review jobs {:?}, issue jobs {:?}",
                report.unfinished,
                unfinished_mutations,
                unfinished_analysis,
                storage,
                (review.unfinished_jobs, review.failures.len()),
                (issues.unfinished_jobs, issues.failures.len())
            )));
    }
    for (service, errors) in [("review", review.failures), ("issue", issues.failures)] {
      failures.extend(
        errors
          .into_iter()
          .map(|source| crate::HostError::GithubWorker { service, source }),
      );
    }
    if let Err(error) = remote {
      failures.push(crate::HostError::from(error).context("shut down native GitHub reads"));
    }
    if let Err(error) = generation {
      failures.push(crate::HostError::from(error).context("shut down commit message generation"));
    }
    if let Err(error) = text {
      failures.push(crate::HostError::from(error).context("shut down text correction"));
    }
    if let Some(error) = crate::HostError::combine_all(failures) {
      return Err(error);
    }
    Ok(())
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
