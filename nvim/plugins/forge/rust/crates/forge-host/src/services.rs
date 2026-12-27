use {
  crate::error::Result,
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_github::{remote::GithubClient, service::GithubService},
  forge_github_view::service::ReviewService,
  forge_harness::{harness::sessions::HarnessHost, markdown_math::MarkdownMath},
  forge_protocol::outbound::MessageSender,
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
mod status;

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
  pub(crate) diagrams: crate::plan_flow_image::Diagrams,
  pub(crate) history_data_root: Option<std::path::PathBuf>,
  pub(crate) stop_pruning: Arc<std::sync::atomic::AtomicBool>,
  pub(crate) markdown_math: Arc<MarkdownMath>,
  pub(crate) previews: forge_diff_view::view::suggestion::SuggestionStore,
  pub(crate) writer: Arc<forge_git::writer::GitWriteService>,
  pub(crate) text: forge_spelling::TextCorrectionService,
  pub(crate) syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  pub status: forge_status::StatusService,
  status_events: Mutex<Option<status::StatusEvents>>,
  exit_log: Option<std::path::PathBuf>,
  status_send_timing: bool,
  pub sources: forge_source_view::source_document::SourceDocumentService,
  pub issues: forge_github_view::issues::editor::IssueDocumentService,
  pub(crate) repositories: Arc<RepositoryStore>,
  pub(crate) diff: Arc<DiffEngine>,
  pub(crate) harness: HarnessHost,
  pub(crate) github: GithubService,
  pub(crate) review: ReviewService,
  pub(crate) github_remote: Arc<GithubClient>,
}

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
      text: forge_spelling::TextCorrectionService::new(),
      syntax,
      status,
      status_events: Mutex::default(),
      exit_log: config.status_exit_log,
      status_send_timing: config.status_send_timing,
      sources,
      issues,
      repositories,
      diff,
      harness,
      github,
      review,
      github_remote,
    })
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
