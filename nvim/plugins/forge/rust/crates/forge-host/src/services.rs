use std::sync::Arc;
use std::time::Duration;

use crate::error::Result;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_github::{remote::GithubClient, service::GithubService};
use forge_github_documents::service::ReviewService;
use forge_harness::markdown_math::MarkdownMath;
use forge_harness_service::HarnessService;

pub(crate) const SHUTDOWN_DEADLINE: Duration = Duration::from_secs(2);

mod cache;

/// Owns shared repository resources for one host without opening a repository at construction.
pub struct Services {
    pub(crate) markdown_math: Arc<MarkdownMath>,
    pub(crate) previews: forge_diff_view::view::suggestion::SuggestionStore,
    pub(crate) writer: Arc<forge_git::writer::GitWriteService>,
    pub(crate) reservations: forge_git::reservations::WriteReservations,
    pub(crate) text: forge_spelling::TextCorrectionService,
    pub(crate) syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    pub(crate) status: forge_status::StatusService,
    pub(crate) sources: forge_source_view::source_document::SourceDocumentService,
    pub(crate) walkthrough: forge_walkthrough::walkthrough::WalkthroughService,
    pub(crate) issues: forge_github_documents::issues::issue_service::IssueDocumentService,
    pub repositories: Arc<RepositoryStore>,
    pub diff: Arc<DiffEngine>,
    pub harness: HarnessService,
    pub github: GithubService,
    pub review: ReviewService,
    pub github_remote: Arc<GithubClient>,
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

impl Services {
    pub fn new() -> Result<Self> {
        let repositories = Arc::new(RepositoryStore::default());
        let writer = Arc::new(forge_git::writer::GitWriteService::new(Arc::clone(
            &repositories,
        )));
        let epoch = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)?
            .as_nanos();
        let reservations = forge_git::reservations::WriteReservations::new(format!(
            "{}:{epoch}",
            std::process::id()
        ));
        let pool = Arc::new(
            forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                workers: std::thread::available_parallelism()
                    .map_or(1, |count| count.get().saturating_sub(1).clamp(1, 4)),
                jobs: 4,
            })
            .with_profiler(Arc::new(DiffProfiler)),
        );
        let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
        let diff = DiffEngine::new(
            repositories.analysis.clone(),
            syntax.clone(),
            pool.clone(),
            4,
        );
        let status = forge_status::StatusService::new(
            Arc::clone(&repositories),
            Arc::clone(&diff),
            Arc::clone(&syntax),
            Arc::clone(&writer),
        );
        let sources = forge_source_view::source_document::SourceDocumentService::new(
            Arc::clone(&repositories),
            Arc::clone(&diff),
            Arc::clone(&syntax),
        );
        let markdown_math = Arc::new(MarkdownMath::default());
        let harness = HarnessService::new(
            forge_providers::catalog(),
            Arc::clone(&repositories),
            Arc::clone(&diff),
            Arc::clone(&syntax),
        )
        .with_markdown_math(Arc::clone(&markdown_math));
        let github = GithubService::default();
        let review = ReviewService::with_engines(
            github.clone(),
            Arc::clone(&repositories),
            Arc::clone(&diff),
            Arc::clone(&syntax),
        );
        let walkthrough =
            forge_walkthrough::walkthrough::WalkthroughService::new(Arc::clone(&repositories));
        let issues = forge_github_documents::issues::issue_service::IssueDocumentService::new(
            github.clone(),
            forge_buffer::edit::EditBudget::default(),
            pool,
        );
        let github_remote = Arc::new(GithubClient::new("gh".into())?);
        Ok(Self {
            markdown_math,
            previews: Default::default(),
            writer,
            reservations,
            text: forge_spelling::TextCorrectionService::new(),
            syntax,
            status,
            sources,
            walkthrough,
            issues,
            repositories,
            diff,
            harness,
            github,
            review,
            github_remote,
        })
    }

    /// Quiesces Harness, closes shared read admission, and reports owners remaining at the deadline.
    pub async fn shutdown(&self) -> Result<()> {
        self.editor_disconnected(None).await
    }

    /// Keep repository workers available for journal-owned writes after an editor disconnects.
    pub(crate) async fn editor_disconnected(
        &self,
        exit_log: Option<&std::path::Path>,
    ) -> Result<()> {
        self.reservations.close();
        self.harness.sessions.close_generation();
        self.text.close();
        let tickets = if exit_log.is_some() {
            let tickets = self.status.close_for_editor_exit().await;
            let retained = tickets.iter().map(|(id, _)| *id).collect::<Vec<_>>();
            self.repositories.writes.close_except(&retained);
            tickets
        } else {
            self.status.close_all();
            Vec::new()
        };
        self.sources.close_all();
        self.walkthrough.close_all();
        self.issues.close();
        self.syntax.close();
        let deadline = tokio::time::Instant::now() + SHUTDOWN_DEADLINE;
        self.review.close();
        self.github.close();
        let (harness, receipts) =
            tokio::join!(self.harness.sessions.shutdown(SHUTDOWN_DEADLINE), async {
                let Some(path) = exit_log else { return Ok(()) };
                let mut failures = Vec::new();
                for (id, ticket) in tickets {
                    use std::io::Write;
                    let settled = ticket.finish().await;
                    let operation_failed = settled.is_err();
                    let success = settled.as_ref().is_ok_and(|outcome| {
                        outcome.settlement_diagnostic.is_none()
                            && (outcome.settled.is_some() || outcome.affected.is_empty())
                            && outcome.target.iter().all(|t| {
                                t.completion == forge_git::writer::TargetCompletion::Completed
                            })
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
                        failures.push(error.context(format!(
                            "record detached Status result for operation {}",
                            id.value()
                        )));
                    }
                }
                match crate::HostError::combine_all(failures) {
                    Some(error) => Err(error),
                    None => Ok(()),
                }
            });
        let remaining = if exit_log.is_some() {
            SHUTDOWN_DEADLINE
        } else {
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
            self.harness.sessions.drain_generation(remaining),
            self.text.shutdown(remaining),
        );
        let unfinished_mutations = self.repositories.writes.close();
        self.repositories.evict_idle();
        let mut failures = Vec::new();
        if let Err(error) = harness {
            failures.push(crate::HostError::from(error).context("shut down Harness sessions"));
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
            || review.failed_jobs > review.failures.len()
            || issues.unfinished_jobs != 0
            || issues.failed_jobs > issues.failures.len()
        {
            failures.push(crate::HostError::Rejected(format!(
                "Forge shutdown left Harness work unfinished: repository reads {:?}, mutations {:?}, analyses {:?}, issue storage {:?}, review jobs {:?}, issue jobs {:?}",
                report.unfinished,
                unfinished_mutations,
                unfinished_analysis,
                storage,
                (review.unfinished_jobs, review.failed_jobs),
                (issues.unfinished_jobs, issues.failed_jobs)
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
            failures
                .push(crate::HostError::from(error).context("shut down commit message generation"));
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
