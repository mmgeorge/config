use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_buffer::{
    admission::DocumentAdmissionStore,
    block::TextRange,
    delivery::BodyState,
    identity::{BlockId, DocumentId, DocumentRevision, TargetId},
    patch::{BufferPatch, BufferSnapshot},
};
use forge_diff::engine::{DiffEngine, DiffRequest};
use forge_diff_view::{projection::optional_syntax, source_filter::SourceFilters};
use forge_git::{
    snapshot::LineStats,
    store::RepositoryStore,
    writer::{
        DiscardSource, GitWriteAction, GitWriteService, GitWriteTicket, PatchDirection, PatchTarget,
    },
};
use forge_syntax::{
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis},
    workers::{WorkBudget, WorkPriority},
};
use serde::Serialize;
use tokio::time::timeout;

use crate::{
    StatusSection,
    document::{FileTarget, StatusDocument, label},
    protocol::{
        CountTarget, FileMatch, StatusDelta, StatusInput, StatusLocation, StatusSelection,
        StatusSnapshot, file_target,
    },
    source::sources,
};

const OPEN_STAGE_DEADLINE: Duration = Duration::from_secs(8);
pub(crate) const FILE_QUERY_PAGE_LIMIT: usize = 100;

pub(crate) enum LoadedBody {
    Text(
        forge_diff::cache::AnalysisHandle,
        Option<HighlightedSource>,
        Option<HighlightedSource>,
        Option<String>,
    ),
    Summary(String),
}

#[derive(Debug, Serialize)]
pub struct BodyDelivery {
    /// Header derived from this body, scoped to the same file generation.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file_record: Option<crate::protocol::StatusFile>,
    pub patch: Option<BufferPatch>,
    pub document: DocumentId,
    pub file: u64,
    pub generation: u64,
    pub snapshot: Option<BufferSnapshot>,
    pub state: BodyState,
    pub more: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub syntax_diagnostic: Option<String>,
}

#[derive(Debug, Serialize)]
pub struct StatusOpenTarget {
    #[serde(flatten)]
    pub input: StatusInput,
    pub id: String,
    pub kind: &'static str,
    pub path: String,
    pub row: usize,
    pub column: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_revision: Option<String>,
}

/// Reports bounded phase durations for one successful status document open.
#[derive(Debug, Serialize)]
pub struct StatusOpenTiming {
    pub admission_ms: u128,
    pub repository_discovery_ms: u128,
    pub repository_observation_ms: u128,
    pub repository_observation: StatusObservationTiming,
    pub context_collection_ms: u128,
    pub ignored_paths_ms: u128,
    pub document_build_ms: u128,
    pub snapshot_ms: u128,
    pub document_insert_ms: u128,
    pub total_ms: u128,
    pub changed_path_count: usize,
    pub file_count: usize,
}

/// Projects repository timing into the status transport without coupling Git state to Serde.
#[derive(Debug, Serialize)]
pub struct StatusObservationTiming {
    pub queue_wait_ms: u128,
    pub head_and_index_ms: u128,
    pub initial_status_ms: u128,
    pub initial_metadata_ms: u128,
    pub verification_status_ms: u128,
    pub line_stats_ms: u128,
    pub line_stats_skipped: bool,
    pub line_stats_eligible_pairs: usize,
    pub line_stats_skipped_pairs: usize,
    pub line_stats_preparation_us: u128,
    pub line_stats_verification_us: u128,
    pub line_stats_source_reads: usize,
    pub line_stats_fast_count_pairs: usize,
    pub line_stats_cache_hits: usize,
    pub line_stats_count_cache_hits: usize,
    pub line_stats_count_metadata_us: u128,
    pub line_stats_cache_retained: usize,
    pub line_stats_cache_skipped: usize,
    pub line_stats_retained_entries: usize,
    pub line_stats_retained_source_bytes: usize,
    pub line_stats_retained_result_bytes: usize,
    pub line_stats_staged_source_us: u128,
    pub line_stats_worktree_source_us: u128,
    pub line_stats_diff_us: u128,
    pub line_stats_compared_pairs: usize,
    pub line_stats_unchanged_side_pairs: usize,
    pub line_stats_source_bytes: usize,
    pub verification_metadata_ms: u128,
    pub identity_verification_ms: u128,
    pub collection_total_ms: u128,
    pub retry_ms: u128,
    pub retry_reason: Option<String>,
    pub overall_ms: u128,
    pub attempt_count: usize,
}

impl From<forge_git::snapshot::ObservationTiming> for StatusObservationTiming {
    fn from(timing: forge_git::snapshot::ObservationTiming) -> Self {
        Self {
            queue_wait_ms: timing.queue_wait_ms,
            head_and_index_ms: timing.head_and_index_ms,
            initial_status_ms: timing.initial_status_ms,
            initial_metadata_ms: timing.initial_metadata_ms,
            verification_status_ms: timing.verification_status_ms,
            line_stats_ms: timing.line_stats_ms,
            line_stats_skipped: timing.line_stats_detail.skipped,
            line_stats_eligible_pairs: timing.line_stats_detail.eligible_pairs,
            line_stats_skipped_pairs: timing.line_stats_detail.skipped_pairs,
            line_stats_preparation_us: timing.line_stats_detail.preparation_us,
            line_stats_verification_us: timing.line_stats_detail.verification_us,
            line_stats_source_reads: timing.line_stats_detail.source_reads,
            line_stats_fast_count_pairs: timing.line_stats_detail.fast_count_pairs,
            line_stats_cache_hits: timing.line_stats_detail.cache_hits,
            line_stats_count_cache_hits: timing.line_stats_detail.count_cache_hits,
            line_stats_count_metadata_us: timing.line_stats_detail.count_metadata_us,
            line_stats_cache_retained: timing.line_stats_detail.cache_retained,
            line_stats_cache_skipped: timing.line_stats_detail.cache_skipped,
            line_stats_retained_entries: timing.line_stats_detail.retained_entries,
            line_stats_retained_source_bytes: timing.line_stats_detail.retained_source_bytes,
            line_stats_retained_result_bytes: timing.line_stats_detail.retained_result_bytes,
            line_stats_staged_source_us: timing.line_stats_detail.staged_source_us,
            line_stats_worktree_source_us: timing.line_stats_detail.worktree_source_us,
            line_stats_diff_us: timing.line_stats_detail.diff_us,
            line_stats_compared_pairs: timing.line_stats_detail.compared_pairs,
            line_stats_unchanged_side_pairs: timing.line_stats_detail.unchanged_side_pairs,
            line_stats_source_bytes: timing.line_stats_detail.source_bytes,
            verification_metadata_ms: timing.verification_metadata_ms,
            identity_verification_ms: timing.identity_verification_ms,
            collection_total_ms: timing.collection_total_ms,
            retry_ms: timing.retry_ms,
            retry_reason: timing.retry_reason,
            overall_ms: timing.overall_ms,
            attempt_count: timing.attempt_count,
        }
    }
}

pub(crate) use crate::selection::ChangeSelection as SelectedFile;

/// Owns at most eight status documents and reuses the host's repository and analysis services.
#[derive(Clone)]
pub struct StatusService {
    pub(crate) store: Arc<RepositoryStore>,
    pub(crate) diff: Arc<DiffEngine>,
    pub(crate) syntax: Arc<SourceAnalysis>,
    pub(crate) writer: Arc<GitWriteService>,
    context: Arc<crate::context::StatusContextService>,
    watches: Arc<crate::watcher::WorktreeStore>,
    pub(crate) document: Arc<Mutex<HashMap<DocumentId, Arc<tokio::sync::Mutex<StatusDocument>>>>>,
    pub(crate) admitted: Arc<DocumentAdmissionStore>,
    pub(crate) closed: Arc<AtomicBool>,
    pub(crate) ignored_directory: Arc<Mutex<Option<PathBuf>>>,
    pub(crate) mutation: Arc<crate::mutation::MutationStore>,
    pub(crate) calls: Arc<crate::call_diff::Comparisons>,
}

fn initial_view(
    document: &mut StatusDocument,
    view: forge_diff_view::view::DiffViewOptions,
) -> Result<()> {
    if document.diff_view.committed() == view {
        return Ok(());
    }
    let prepared = document.diff_view.request_options(view).map_err(|error| {
        crate::StatusError::external("prepare initial comparison controls", error)
    })?;
    ensure!(
        document.diff_view.commit(prepared),
        "initial comparison controls were superseded"
    );
    Ok(())
}

struct LoadingLease(Arc<AtomicBool>);

impl Drop for LoadingLease {
    fn drop(&mut self) {
        self.0.store(false, Ordering::Release);
    }
}

impl StatusService {
    pub fn new(
        store: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
        writer: Arc<GitWriteService>,
    ) -> Self {
        Self {
            context: Arc::new(crate::context::StatusContextService::new(Arc::clone(
                &store,
            ))),
            store,
            diff,
            syntax,
            writer,
            watches: Arc::default(),
            document: Arc::new(Mutex::new(HashMap::new())),
            admitted: Arc::new(DocumentAdmissionStore::default()),
            closed: Arc::new(AtomicBool::new(false)),
            ignored_directory: Arc::new(Mutex::new(None)),
            mutation: Arc::new(crate::mutation::MutationStore::default()),
            calls: Arc::default(),
        }
    }

    pub fn configure_ignored_directory(&self, directory: PathBuf) -> Result<()> {
        ensure!(
            directory.is_absolute(),
            "ignored store directory must be absolute"
        );
        let mut configured = self
            .ignored_directory
            .lock()
            .expect("ignored directory lock");
        if let Some(current) = configured.as_ref() {
            ensure!(
                current == &directory,
                "ignored store directory is immutable after initialization"
            );
            return Ok(());
        }
        ensure!(
            self.document
                .lock()
                .expect("status document lock")
                .is_empty(),
            "ignored store must be configured before documents open"
        );
        *configured = Some(directory);
        Ok(())
    }

    async fn load_ignored(
        &self,
        repository: &forge_git::repository::RepositoryState,
    ) -> Result<crate::ignored::IgnoredPathSet> {
        let directory = self
            .ignored_directory
            .lock()
            .expect("ignored directory lock")
            .clone();
        let root = repository
            .identity
            .worktree_root
            .clone()
            .context("ignored paths require a worktree")?;
        self.store
            .reads
            .submit(1024 * 1024, move |cancellation| {
                cancellation.check()?;
                let result = crate::ignored::load(directory.as_deref(), &root);
                if result.is_ok() {
                    cancellation.check()?;
                }
                Ok(result)
            })?
            .finish()
            .await?
    }

    /// Publishes all section and file headers without acquiring diff bodies or syntax trees.
    pub async fn open(&self, id: DocumentId, path: PathBuf) -> Result<StatusSnapshot> {
        let (snapshot, _) = self.open_with_timing(id, path).await?;
        Ok(snapshot)
    }

    /// Publishes the initial status snapshot and reports the cost of each acquisition phase.
    pub async fn open_with_timing(
        &self,
        id: DocumentId,
        path: PathBuf,
    ) -> Result<(StatusSnapshot, StatusOpenTiming)> {
        self.open_with_view(id, path, Default::default()).await
    }

    /// Open a working tree with the editor's current diff preferences.
    pub async fn open_with_view(
        &self,
        id: DocumentId,
        path: PathBuf,
        view: forge_diff_view::view::DiffViewOptions,
    ) -> Result<(StatusSnapshot, StatusOpenTiming)> {
        let started = Instant::now();
        id.validate()?;
        ensure!(
            !self.closed.load(Ordering::Acquire),
            "status service is closed"
        );
        let admission = self.admitted.admit(id.clone())?;
        let admission_ms = started.elapsed().as_millis();
        let stage_started = Instant::now();
        let repository = timeout(OPEN_STAGE_DEADLINE, self.store.open(path.clone()))
            .await
            .context("status open timed out while discovering its repository")??
            .context("status path has no Git repository")?;
        let repository_discovery_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let (observation, repository_observation) = timeout(
            OPEN_STAGE_DEADLINE,
            repository.observe_inventory(&self.store),
        )
        .await
        .context("status open timed out while observing repository state")??;
        let repository_observation_ms = stage_started.elapsed().as_millis();
        let changed_path_count = observation.path.len();
        let stage_started = Instant::now();
        let context = timeout(
            OPEN_STAGE_DEADLINE,
            self.context.collect_repository(Arc::clone(&repository)),
        )
        .await
        .context("status open timed out while collecting repository context")??;
        let context_collection_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let ignored = self.load_ignored(&repository).await?;
        let ignored_paths_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let mut document = StatusDocument::new(
            id.clone(),
            repository,
            &observation,
            admission,
            context,
            ignored,
        )?;
        initial_view(&mut document, view)?;
        let document_build_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let snapshot_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let snapshot = self.register_document(document).await?;
        let file_count = snapshot.file.len();
        let document_insert_ms = stage_started.elapsed().as_millis();
        Ok((
            snapshot,
            StatusOpenTiming {
                admission_ms,
                repository_discovery_ms,
                repository_observation_ms,
                repository_observation: repository_observation.into(),
                context_collection_ms,
                ignored_paths_ms,
                document_build_ms,
                snapshot_ms,
                document_insert_ms,
                total_ms: started.elapsed().as_millis(),
                changed_path_count,
                file_count,
            },
        ))
    }

    /// Keep the subscription alive only while this Status document is open.
    pub async fn watch_worktree<F>(
        &self,
        id: &DocumentId,
        publish: impl Fn(Option<String>) -> F + Send + 'static,
    ) -> Result<()>
    where
        F: Future<Output = bool> + Send,
    {
        let owner = self.get(id)?;
        let mut document = owner.lock().await;
        document.watch = Some(
            self.watches
                .subscribe(&document.repository.identity, publish)?,
        );
        Ok(())
    }

    pub async fn snapshot(&self, id: &DocumentId) -> Result<StatusSnapshot> {
        Ok(self.get(id)?.lock().await.snapshot())
    }

    /// Share the exact text that produced the reviewed rows. A later filesystem
    /// read could capture a different edit, or the worktree instead of the index.
    pub async fn discussion_source(
        &self,
        id: &DocumentId,
        base: &str,
        checkout: Option<&str>,
        file: u64,
        generation: u64,
    ) -> Result<(PathBuf, forge_syntax::source::SourcePair)> {
        let owner = self.get(id)?;
        let document = owner.lock().await;
        ensure!(
            document.local_path.is_none()
                && document
                    .comparison
                    .as_ref()
                    .is_none_or(|view| view.worktree)
                && document.stash.is_none()
                && document.comparison_checkout.as_deref() == checkout
                && document.status_head().object.as_deref() == Some(base),
            "Status comparison changed"
        );
        let root = document
            .repository
            .identity
            .worktree_root
            .clone()
            .context("Status needs a worktree")?;
        let source = document
            .file
            .get(&file_target(file))
            .filter(|target| target.generation == generation)
            .and_then(|target| target.projection.analysis())
            .context("Status source changed or is no longer loaded")?;
        Ok((root, source.source().clone()))
    }

    /// Read counts for live file handles without publishing a new inventory or loading bodies.
    pub async fn line_counts(
        &self,
        id: &DocumentId,
        files: Vec<crate::protocol::CountTarget>,
    ) -> Result<Vec<crate::protocol::FileCount>> {
        use forge_git::snapshot::{ChangeKind, ObservedPath, WorktreeStamp};
        ensure!(
            files.len() <= FILE_QUERY_PAGE_LIMIT,
            "line count page exceeds 100 files"
        );
        let owner = self.get(id)?;
        let document = owner.lock().await;
        ensure!(
            document.cursor_counts(),
            "document does not page line counts"
        );
        let repository = Arc::clone(&document.repository);
        let generation = repository.generation();
        let mut targets = Vec::new();
        let mut paths = Vec::new();
        let mut partial = Vec::new();
        for target in files {
            let Some(file) = document.file.get(&file_target(target.id)) else {
                continue;
            };
            if file.generation != target.generation {
                continue;
            }
            if let Some(projected) = &file.projected {
                if file.review.is_some() {
                    let source = projected
                        .captured_sources(file.section)
                        .context("missing partial review sources")?;
                    partial.push((target, source));
                }
                continue;
            }
            let (record, section) = file.comparison_source();
            let mut change = record.clone();
            if section == StatusSection::Staged {
                change.unstaged = ChangeKind::Unchanged;
            } else {
                change.staged = ChangeKind::Unchanged;
            }
            targets.push(target);
            paths.push(ObservedPath {
                change,
                worktree: WorktreeStamp::Unobserved,
                origin: None,
                analysis: Default::default(),
                worktree_count: None,
            });
        }
        drop(document);
        let observed = if paths.is_empty() {
            Vec::new()
        } else {
            match repository.count_headers(&self.store, paths).await {
                Err(error) if forge_git::repository::transient_observation_failure(&error) => {
                    return Ok(Vec::new());
                }
                result => result?.value,
            }
        };
        // The saved review split has no Git object. Count its two sections
        // against their captured endpoints on the shared diff worker.
        let mut counts = Vec::with_capacity(partial.len());
        for (target, source) in partial {
            let analysis = self
                .diff
                .compare(DiffRequest {
                    matcher: forge_diff::engine::DiffMatcher::Lines,
                    source,
                    priority: WorkPriority::Visible,
                })
                .await
                .map_err(|error| crate::StatusError::external("count partial review", error))?;
            let lines = analysis.line_counts();
            let stats = LineStats::Exact {
                added: lines.added,
                deleted: lines.deleted,
            };
            counts.push((target, stats));
        }
        let mut document = owner.lock().await;
        document._admission.check()?;
        if repository.generation() != generation {
            return Ok(Vec::new());
        }
        let mut result = Vec::with_capacity(observed.len() + counts.len());
        for (target, observed) in targets.into_iter().zip(observed) {
            let Some(file) = document.file.get_mut(&file_target(target.id)) else {
                continue;
            };
            if file.generation != target.generation || file.projected.is_some() {
                continue;
            }
            let stats = if file.comparison_source().1 == StatusSection::Staged {
                observed.change.staged_stats
            } else if observed.change.unstaged_stats == LineStats::Lfs {
                LineStats::Lfs
            } else if observed.worktree == file.stamp {
                file.worktree_count = observed.worktree_count;
                observed.change.unstaged_stats
            } else {
                LineStats::Unknown
            };
            result.push(file.header_count(stats));
        }
        for (target, stats) in counts {
            let Some(file) = document.file.get_mut(&file_target(target.id)) else {
                continue;
            };
            if file.generation == target.generation && file.projected.is_some() {
                result.push(file.header_count(stats));
            }
        }
        Ok(result)
    }

    /// Classify current file versions without demanding or publishing bodies.
    /// Reject obsolete documents or views and omit obsolete file handles.
    /// Read and classification failures keep the heading and carry a diagnostic.
    pub async fn filter_files(
        &self,
        id: &DocumentId,
        revision: DocumentRevision,
        files: Vec<CountTarget>,
        filters: SourceFilters,
    ) -> Result<Vec<FileMatch>> {
        ensure!(
            filters.active(),
            "file filtering requires an active source filter"
        );
        ensure!(
            files.len() <= FILE_QUERY_PAGE_LIMIT,
            "file filter page exceeds 100 files"
        );
        let owner = self.get(id)?;
        let document = owner.lock().await;
        document._admission.check()?;
        ensure!(document.revision == revision, "stale status revision");
        let repository = Arc::clone(&document.repository);
        let generation = repository.generation();
        let options = document.diff_view.committed();
        let targets = files
            .into_iter()
            .filter_map(|target| {
                let file = document.file.get(&file_target(target.id))?;
                (file.generation == target.generation).then(|| {
                    let (record, section) = file.comparison_source();
                    (
                        target,
                        record.clone(),
                        section,
                        file.stamp.clone(),
                        file.prepared.clone(),
                        file.projected.clone(),
                        file.filter_counts,
                    )
                })
            })
            .collect::<Vec<_>>();
        drop(document);

        let mut result = Vec::with_capacity(targets.len());
        let mut counted = Vec::new();
        for (target, record, section, stamp, prepared, projected, counts) in targets {
            ensure!(
                repository.generation() == generation,
                "status file filtering was superseded"
            );
            let matched = async {
                if projected.is_none()
                    && section == StatusSection::Staged
                    && let LineStats::Exact { added, deleted } = record.staged_stats
                    && let Some(matches) = filters.full_counts(options, added, deleted)
                {
                    return Ok((matches, None));
                }
                let worktree = projected.is_none()
                    && matches!(
                        section,
                        StatusSection::Unstaged | StatusSection::Untracked | StatusSection::Ignored
                    )
                    && stamp != forge_git::snapshot::WorktreeStamp::Unobserved;
                if worktree {
                    repository
                        .verify_worktree_stamp(&self.store, record.path.clone(), stamp.clone())
                        .await?;
                }
                let stats = if section == StatusSection::Staged {
                    record.staged_stats
                } else {
                    record.unstaged_stats
                };
                let counts = counts.or(match stats {
                    LineStats::Exact { added, deleted } if projected.is_none() => {
                        Some((added, deleted))
                    }
                    _ => None,
                });
                if let Some(matches) =
                    counts.and_then(|(added, deleted)| filters.full_counts(options, added, deleted))
                {
                    return Ok((matches, None));
                }
                let content = self
                    .load_content(
                        &repository,
                        &record,
                        section,
                        prepared.as_ref(),
                        projected.as_deref(),
                    )
                    .await?;
                if worktree {
                    repository
                        .verify_worktree_stamp(&self.store, record.path.clone(), stamp)
                        .await?;
                }
                let forge_diff::body::DiffContent::Text(source) = content else {
                    return Ok((true, None));
                };
                if options.presentation == forge_diff_view::view::DiffPresentation::Full
                    && filters.adds
                    && filters.deletes
                    && filters.modified
                    && source.old.identity() != source.new.identity()
                {
                    return Ok((false, None));
                }
                if source.old.bytes().is_empty() || source.new.bytes().is_empty() {
                    let counts = forge_diff::raw::compute_counts(&source);
                    counted.push((target, counts.added, counts.deleted));
                    if let Some(matches) =
                        filters.full_counts(options, counts.added, counts.deleted)
                    {
                        return Ok((matches, None));
                    }
                }
                let (old, new, diagnostic) = self.source_syntax(&record, &source).await;
                if diagnostic.is_some() {
                    return Ok((true, diagnostic));
                }
                let bytes = forge_diff::engine::reservation_bytes(&source);
                let permit = self
                    .diff
                    .analysis_pool()
                    .reserve(
                        WorkPriority::Visible,
                        WorkBudget::new(bytes.source + bytes.result, None),
                    )
                    .map_err(|error| {
                        crate::StatusError::external("admit Status file filter", error)
                    })?;
                let ticket = permit.ticket();
                let (sender, receiver) = tokio::sync::oneshot::channel();
                permit.submit(move |budget| {
                    let result = (|| {
                        let analysis = forge_diff::engine::compare_transient(
                            source,
                            old.as_ref(),
                            new.as_ref(),
                            &budget,
                        )
                        .map_err(|error| {
                            crate::StatusError::external("compare Status sources", error)
                        })?;
                        Ok::<_, crate::StatusError>((
                            filters.matches(&analysis, old.as_ref(), new.as_ref(), options)?,
                            analysis.line_counts(),
                        ))
                    })();
                    let _ = sender.send(result);
                });
                let answer = receiver.await.context("status file filter worker ended");
                ticket.completed().await;
                let (matches, counts) = answer??;
                counted.push((target, counts.added, counts.deleted));
                Ok::<_, crate::StatusError>((matches, None))
            }
            .await;
            let (matches, diagnostic) =
                matched.unwrap_or_else(|error| (true, Some(format!("{error:#}"))));
            result.push(FileMatch {
                target,
                matches,
                diagnostic,
            });
        }

        let mut document = owner.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == revision
                && document.diff_view.committed() == options
                && repository.generation() == generation,
            "status file filtering was superseded"
        );
        for (target, added, deleted) in counted {
            if let Some(file) = document.file.get_mut(&file_target(target.id))
                && file.generation == target.generation
            {
                file.filter_counts = Some((added, deleted));
            }
        }
        result.retain(|entry| {
            document
                .file
                .get(&file_target(entry.target.id))
                .is_some_and(|file| file.generation == entry.target.generation)
        });
        Ok(result)
    }

    pub async fn open_local(&self, id: DocumentId, filename: PathBuf) -> Result<StatusSnapshot> {
        self.open_local_with_view(id, filename, Default::default())
            .await
    }

    pub async fn open_local_with_view(
        &self,
        id: DocumentId,
        filename: PathBuf,
        view: forge_diff_view::view::DiffViewOptions,
    ) -> Result<StatusSnapshot> {
        id.validate()?;
        ensure!(
            filename.is_absolute(),
            "local diff requires an absolute filename"
        );
        ensure!(
            !self.closed.load(Ordering::Acquire),
            "status service is closed"
        );
        let admission = self.admitted.admit(id.clone())?;
        let (parent, filename) = self
            .store
            .reads
            .submit(
                filename.as_os_str().as_encoded_bytes().len(),
                move |cancellation| {
                    cancellation.check()?;
                    let result = (|| -> Result<_> {
                        let parent = filename
                            .parent()
                            .context("local file has no parent")?
                            .canonicalize()
                            .context("resolve local file parent")?;
                        let filename =
                            parent.join(filename.file_name().context("local file has no name")?);
                        Ok((parent, filename))
                    })();
                    if result.is_ok() {
                        cancellation.check()?;
                    }
                    Ok(result)
                },
            )?
            .finish()
            .await??;
        let repository = self
            .store
            .open(parent)
            .await?
            .context("local file has no repository")?;
        let root = repository
            .identity
            .worktree_root
            .as_ref()
            .context("local diff requires worktree")?
            .clone();
        let relative = self
            .store
            .reads
            .submit(
                root.as_os_str().as_encoded_bytes().len(),
                move |cancellation| {
                    cancellation.check()?;
                    Ok(root
                        .canonicalize()
                        .context("resolve local diff worktree")
                        .and_then(|root| {
                            filename
                                .strip_prefix(root)
                                .context("local file is outside resolved worktree")
                                .map(Path::to_path_buf)
                        }))
                },
            )?
            .finish()
            .await??;
        let mut raw = Vec::new();
        for component in relative.components() {
            let std::path::Component::Normal(component) = component else {
                crate::error::bail!("local file path is not normalized")
            };
            if !raw.is_empty() {
                raw.push(b'/');
            }
            raw.extend_from_slice(component.as_encoded_bytes());
        }
        let path = forge_git::RepositoryPath::new(raw)?;
        forge_git::resolve_argument(&path)?;
        let observation = repository.observe(&self.store).await?;
        let ignored = self.load_ignored(&repository).await?;
        let mut document = StatusDocument::local(
            id.clone(),
            repository,
            &observation,
            path,
            admission,
            ignored,
        )?;
        initial_view(&mut document, view)?;
        self.register_document(document).await
    }

    pub async fn open_comparison(
        &self,
        id: DocumentId,
        workspace: PathBuf,
        mut request: forge_git::revision::comparison::ComparisonRequest,
        view: forge_diff_view::view::DiffViewOptions,
    ) -> Result<StatusSnapshot> {
        id.validate()?;
        ensure!(
            !self.closed.load(Ordering::Acquire),
            "status service is closed"
        );
        let admission = self.admitted.admit(id.clone())?;
        let repository = self
            .store
            .open(workspace)
            .await?
            .context("comparison has no repository")?;
        let mut observation = forge_git::revision::comparison::observe(
            &self.store,
            Arc::clone(&repository),
            request.clone(),
        )
        .await?
        .value;
        let title = request.reference.clone();
        if !request.worktree { request.reference = observation.commit.to_string(); }
        let review = if request.worktree {
            self.project_review(&repository, &mut observation).await?
        } else {
            Default::default()
        };
        let mut document = StatusDocument::comparison(
            id.clone(),
            repository,
            &observation,
            request,
            admission,
            title,
        )?;
        crate::review::attach(&mut document, &review);
        document.calls = crate::call_diff::Review::new(&mut observation);
        initial_view(&mut document, view)?;
        self.register_document(document).await
    }

    /// Discard confirmed branch-review selections from the index and worktree without moving HEAD.
    ///
    /// Whole-file targets restore the base entry. Normal body targets restore their
    /// raw hunks, and Visual targets restore only the selected changed lines.
    /// Reject stale captures, unsupported entries, and overlapping unstaged changes.
    /// Once the index is committed, a later refresh failure is reported separately.
    pub async fn restore_branch_index(
        &self,
        input: StatusInput,
        selection: Option<StatusSelection>,
    ) -> Result<StatusSnapshot> {
        crate::restore_index::restore(self, input, selection).await
    }

    /// Reconciles changed file ranges while preserving unchanged body blocks and their identities.
    pub async fn refresh(&self, id: &DocumentId) -> Result<Option<StatusDelta>> {
        let timing = |stage: &'static str, started: Instant| {
            tracing::info!(target: "forge::record", event_name = "status.refresh.phase",
                stage, duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                "document={}", id.0);
        };
        let owner = self.get(id)?;
        if owner.lock().await.stash.is_some() {
            return Ok(None);
        }
        let repository = Arc::clone(&owner.lock().await.repository);
        let waiting = Instant::now();
        let _refresh = repository.begin_status_refresh().await;
        timing("repository_lock", waiting);
        let reconcile = Instant::now();
        self.writer.reconcile(&repository).await?;
        timing("writer_reconcile", reconcile);
        if self.has_pending_mutation(&repository).await {
            return Ok(None);
        }
        let comparison = owner.lock().await.comparison.clone();
        repository.invalidate()?;
        let reading = Instant::now();
        if let Some(comparison) = comparison {
            let generation = repository.generation();
            let mut observation = forge_git::revision::comparison::observe(
                &self.store,
                Arc::clone(&repository),
                comparison,
            )
            .await?
            .value;
            timing("comparison_read", reading);
            let mut document = owner.lock().await;
            let review = if observation.worktree {
                self.project_review(&repository, &mut observation).await?
            } else {
                Default::default()
            };
            ensure!(
                generation == repository.generation(),
                "status refresh was invalidated"
            );
            let before = document.snapshot();
            let delta = crate::reconcile::reconcile(
                &mut document,
                &forge_git::snapshot::HeadState::Detached {
                    target: observation.commit,
                },
                &observation.path,
                None,
                Default::default(),
            )?;
            crate::review::attach(&mut document, &review);
            let checkout_changed = document.comparison_checkout != observation.checkout;
            let index_changed = document.calls.as_ref().is_some_and(|calls| {
                observation.index_stamp.as_ref() != Some(&calls.index)
            });
            if checkout_changed || index_changed {
                document.calls = crate::call_diff::Review::new(&mut observation);
            }
            document.comparison_checkout = observation.checkout;
            if checkout_changed || index_changed {
                if delta.is_none() {
                    document.revision = document.revision.next()?;
                }
                return Ok(Some(crate::reconcile::delta(&before, &document.snapshot())));
            }
            return Ok(delta);
        }
        let local_path = owner.lock().await.local_path.clone();
        let observation = if local_path.is_some() {
            repository.observe(&self.store).await?
        } else {
            repository.observe_inventory(&self.store).await?.0
        };
        timing("status_read", reading);
        let ignored = self.load_ignored(&repository).await?;
        if let Some(path) = local_path {
            let journal = self.lock_mutations(&repository).await?;
            if journal.has_pending() {
                return Ok(None);
            }
            let observed: Vec<_> = observation
                .path
                .iter()
                .filter(|observed| observed.change.affects(&path))
                .cloned()
                .collect();
            let mut document = owner.lock().await;
            ensure!(
                observation.generation == repository.generation(),
                "status refresh was invalidated"
            );
            return crate::reconcile::reconcile(
                &mut document,
                &observation.head,
                &observed,
                None,
                ignored,
            );
        }
        let context = self
            .context
            .collect_repository(Arc::clone(&repository))
            .await?;
        let journal = self.lock_mutations(&repository).await?;
        if journal.has_pending() {
            return Ok(None);
        }
        let mut document = owner.lock().await;
        ensure!(
            observation.generation == repository.generation(),
            "status refresh was invalidated"
        );
        crate::reconcile::reconcile(
            &mut document,
            &observation.head,
            &observation.path,
            Some(context),
            ignored,
        )
    }

    pub async fn context_action(
        &self,
        input: StatusInput,
    ) -> Result<crate::context::ContextAction> {
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        let target = validate_input(&mut document, &input)?;
        document
            .context
            .as_ref()
            .context("comparison has no repository context")?
            .action(&target)
            .context("context target is unavailable")
    }

    pub async fn context_commit_message(&self, workspace: PathBuf, oid: String) -> Result<String> {
        self.context.commit_message(workspace, oid).await
    }

    pub async fn context_issues(&self, input: StatusInput, text: &str) -> Result<GitWriteTicket> {
        let owner = self.get(&input.document)?;
        let (repository, action) = {
            let mut document = owner.lock().await;
            let target = validate_input(&mut document, &input)?;
            let context = document
                .context
                .as_ref()
                .context("comparison is read-only")?;
            ensure!(
                matches!(
                    context.action(&target),
                    Some(crate::context::ContextAction::Issues { .. })
                ),
                "input does not select Issues"
            );
            (
                Arc::clone(&document.repository),
                GitWriteAction::UpdateRepositoryConfig {
                    expected: context.config_source.clone(),
                    replacement: context.issues_replacement(text)?,
                },
            )
        };
        let intent = self.writer.prepare(repository, action).await?;
        Ok(self.writer.submit(intent)?)
    }

    /// Produces one bounded body delivery. `more` requests another visible-demand turn.
    /// Body blocks remain installed when demand stops or a window collapses its native fold.
    pub async fn navigate(&self, input: StatusInput, forward: bool) -> Result<NavigationDelivery> {
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        resolve_position(&document, &input)?;
        let destination = crate::navigation::destination(&document, &input.location, forward)?;
        match destination {
            crate::navigation::Destination::Demand(target) => {
                let mut demand = input;
                demand.location = StatusLocation::File {
                    id: document.file[&target].id,
                };
                demand.action = "demand".into();
                drop(document);
                let body = self.demand(demand).await?;
                Ok(NavigationDelivery {
                    effect: None,
                    body: Some(body),
                    more: true,
                })
            }
            crate::navigation::Destination::Header(location) => {
                document.input.insert(input.view.clone(), input.sequence);
                Ok(NavigationDelivery {
                    body: None,
                    more: false,
                    effect: Some(NavigationEffect {
                        document: input.document,
                        revision: document.revision,
                        view: input.view,
                        sequence: input.sequence,
                        id: document.next_id("navigation")?,
                        kind: "cursor",
                        location,
                    }),
                })
            }
            crate::navigation::Destination::End => {
                document.input.insert(input.view, input.sequence);
                Ok(NavigationDelivery {
                    effect: None,
                    body: None,
                    more: false,
                })
            }
        }
    }

    /// Resolve a source line or publish one bounded step toward its diff row.
    pub async fn reveal_line(
        &self,
        mut input: StatusInput,
        filename: &Path,
        line: usize,
    ) -> Result<SourceLineDelivery> {
        use crate::navigation::{SourceDestination, source_destination};

        let owner = self.get(&input.document)?;
        let document = owner.lock().await;
        resolve_position(&document, &input)?;
        let file = match source_destination(&document, filename, line) {
            SourceDestination::End => return Ok(SourceLineDelivery::default()),
            SourceDestination::Row(location) => {
                return Ok(SourceLineDelivery {
                    location: Some(location),
                    ..Default::default()
                });
            }
            SourceDestination::Demand(file) => file,
        };

        // Demand uses the same generation checks and publication path as an ordinary unfold.
        drop(document);
        input.location = StatusLocation::File { id: file };
        input.action = "demand".into();
        let revision = input.revision;
        let body = self.demand(input).await?;
        let document = owner.lock().await;
        let (location, more) = if document.revision == revision {
            match source_destination(&document, filename, line) {
                SourceDestination::Row(location) => (Some(location), false),
                SourceDestination::Demand(next) => (
                    None,
                    next != file || body.more && (body.snapshot.is_some() || body.patch.is_some()),
                ),
                SourceDestination::End => (None, false),
            }
        } else {
            (None, false)
        };
        Ok(SourceLineDelivery {
            body: Some(body),
            location,
            more,
        })
    }

    /// Load a file body, deferring invalidated reads to the next demand without caching a failure.
    pub async fn demand(&self, mut input: StatusInput) -> Result<BodyDelivery> {
        let mut syntax_diagnostic = None;
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        if matches!(input.location, StatusLocation::File { .. }) {
            ensure!(
                input.revision <= document.revision,
                "status demand uses a future revision"
            );
            input.revision = document.revision;
        }
        let target = validate_input(&mut document, &input)?;
        let file_id = document
            .hunk
            .get(&target)
            .map_or(target.clone(), |hunk| hunk.file.clone());
        let file = document
            .file
            .get_mut(&file_id)
            .context("target is not a status file")?;
        if matches!(file.projection.state(), BodyState::Loading)
            && file
                .projection
                .loading()
                .is_some_and(|active| active.load(Ordering::Acquire))
        {
            return Ok(BodyDelivery {
                file_record: None,
                patch: None,
                document: input.document.clone(),
                file: file.id,
                generation: file.generation,
                snapshot: None,
                state: BodyState::Loading,
                more: false,
                syntax_diagnostic: None,
            });
        }
        if file.projection.analysis().is_none()
            && !matches!(
                file.projection.state(),
                BodyState::Ready | BodyState::Unavailable(_) | BodyState::Failed(_)
            )
        {
            let active = Arc::new(AtomicBool::new(true));
            file.projection = crate::document::SourceProjection::Loading(Arc::clone(&active));
            let lease = LoadingLease(active);
            let (record, section) = file.comparison_source();
            let record = record.clone();
            let stamp = file.stamp.clone();
            let prepared = file.prepared.clone();
            let projected = file.projected.clone();
            let repository = Arc::clone(&document.repository);
            drop(document);
            let loaded = self
                .load(
                    &repository,
                    &record,
                    section,
                    prepared.as_ref(),
                    projected.as_deref(),
                )
                .await;
            ensure!(
                self.get(&input.document)
                    .is_ok_and(|current| Arc::ptr_eq(&current, &owner)),
                "status demand document closed"
            );
            document = owner.lock().await;
            let statistics = loaded.as_ref().ok().and_then(|loaded| {
                let LoadedBody::Text(analysis, _, _, _) = loaded else {
                    return None;
                };
                let source = analysis.source();
                if source.display_only() {
                    return Some(LineStats::Lfs);
                }
                let counts = analysis.line_counts();
                Some(LineStats::Exact {
                    added: counts.added,
                    deleted: counts.deleted,
                })
            });
            let file = document
                .file
                .get_mut(&file_id)
                .context("status demand target disappeared")?;
            ensure!(
                file.comparison_source() == (&record, section)
                    && file.stamp == stamp
                    && file
                        .projection
                        .loading()
                        .is_some_and(|active| Arc::ptr_eq(active, &lease.0)),
                "status demand was superseded"
            );
            match loaded {
                Ok(LoadedBody::Summary(summary)) => {
                    file.projection = crate::document::SourceProjection::Summary(summary)
                }
                Ok(LoadedBody::Text(analysis, old_syntax, new_syntax, diagnostic)) => {
                    if let Some(statistics) = statistics {
                        file.retain_statistics(statistics);
                    }
                    file.source_view = Some(
                        forge_diff_view::source_projection::SourceDiffProjection::new(
                            analysis.clone(),
                            old_syntax.clone(),
                            new_syntax.clone(),
                            Default::default(),
                        ),
                    );
                    file.projection = crate::document::SourceProjection::loaded(analysis);
                    file.old_syntax = old_syntax;
                    file.new_syntax = new_syntax;
                    file.context_requested = true;
                    syntax_diagnostic = diagnostic;
                }
                Err(error) if matches!(error.kind(), crate::StatusError::Git(source) if forge_git::repository::transient_observation_failure(source)) =>
                {
                    file.projection = crate::document::SourceProjection::Deferred;
                }
                Err(error) => {
                    file.projection = if error.source_unavailable() {
                        crate::document::SourceProjection::Unavailable(format!("{error:#}"))
                    } else {
                        crate::document::SourceProjection::Failed(format!("{error:#}"))
                    };
                }
            }
            drop(lease);
        }
        if document.file[&file_id].projection.analysis().is_some() {
            drop(document);
            let mut delivery = self
                .demand_source_view(
                    &input.document,
                    &file_id,
                    crate::diff_view::SourceViewChange::Demand,
                )
                .await?;
            delivery.syntax_diagnostic = syntax_diagnostic.or(delivery.syntax_diagnostic);
            return Ok(delivery);
        }
        let mut file = document
            .file
            .remove(&file_id)
            .context("status file disappeared")?;
        let result = self
            .deliver_notice(&mut document, &file_id, &mut file)
            .map(|mut delivery| {
                delivery.syntax_diagnostic = syntax_diagnostic;
                delivery
            });
        document.file.insert(file_id, file);
        result
    }

    /// Resolves stage, unstage, and discard from native file or raw-hunk identity.
    /// Discard confirmation remains an editor effect completed before this call is admitted.
    pub async fn input(&self, input: StatusInput) -> Result<crate::StatusOperationTicket> {
        match self.act(input, None).await? {
            StatusAction::Write(ticket) => Ok(crate::StatusOperationTicket::Write(ticket)),
            StatusAction::Accepted(_, ticket) => Ok(ticket),
            StatusAction::Projection(_) => {
                crate::error::bail!("status input completed without a Git operation")
            }
        }
    }

    pub async fn input_selection(
        &self,
        input: StatusInput,
        selection: StatusSelection,
    ) -> Result<crate::StatusOperationTicket> {
        match self.act(input, Some(selection)).await? {
            StatusAction::Write(ticket) => Ok(crate::StatusOperationTicket::Write(ticket)),
            StatusAction::Accepted(_, ticket) => Ok(ticket),
            StatusAction::Projection(_) => {
                crate::error::bail!("status selection completed without a Git operation")
            }
        }
    }

    pub async fn act(
        &self,
        mut input: StatusInput,
        mut selection: Option<StatusSelection>,
    ) -> Result<StatusAction> {
        let private_unignore = if input.action == "unstage" {
            let owner = self.get(&input.document)?;
            let document = owner.lock().await;
            match &input.location {
                StatusLocation::Section { section } => *section == StatusSection::Ignored,
                StatusLocation::File { id } | StatusLocation::Body { file: id, .. } => document
                    .file
                    .get(&file_target(*id))
                    .is_some_and(|file| file.section == StatusSection::Ignored),
                _ => false,
            }
        } else {
            false
        };
        if matches!(input.action.as_str(), "stage" | "unstage") && !private_unignore {
            let (accepted, ticket) = self.admit_mutation(input, selection).await?;
            return Ok(StatusAction::Accepted(accepted, ticket));
        }
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        ensure!(
            document.comparison.is_none(),
            "comparison documents are read-only"
        );
        if (input.action == "ignore" || private_unignore) && input.revision != document.revision {
            let captured =
                crate::mutation::SelectionVersion::historical(&document, input.revision)?;
            let rebased = captured.rebase_file_selection(&document, &input, selection.as_ref())?;
            input.location = rebased.target[0].clone();
            input.revision = document.revision;
            selection = Some(rebased);
        }
        let target = validate_input(&mut document, &input)?;
        ensure!(
            matches!(
                input.action.as_str(),
                "stage" | "unstage" | "discard" | "ignore"
            ),
            "unknown status action"
        );
        let selected = selected_files(&document, &input, selection.as_ref(), &target)?;
        let mut selected: Vec<_> = selected.into_iter().collect();
        if input.action == "discard" {
            let repository = Arc::clone(&document.repository);
            let sources = selected
                .iter()
                .flat_map(|(id, _)| document.file[id].record.source_paths().cloned())
                .collect();
            drop(document);
            crate::source::ensure_non_lfs(&self.store, &repository, sources).await?;
            document = owner.lock().await;
            document._admission.check()?;
            ensure!(
                document.revision == input.revision
                    && document.input.get(&input.view) == Some(&input.sequence),
                "discard input changed while checking LFS attributes"
            );
        }
        selected.sort_by(|(left, _), (right, _)| {
            document.file[left]
                .record
                .path
                .raw()
                .cmp(document.file[right].record.path.raw())
        });
        let mut path_selection = HashMap::new();
        if input.action == "discard" {
            for (id, choice) in &selected {
                let entry = path_selection
                    .entry(document.file[id].record.path.clone())
                    .or_insert((0usize, false));
                entry.0 += 1;
                entry.1 |= !choice.whole;
            }
        }
        let mut captured = HashMap::new();
        let mut missing = Vec::new();
        for (id, _) in &selected {
            let file = &document.file[id];
            let mixed = path_selection
                .get(&file.record.path)
                .is_some_and(|(count, partial)| *count > 1 && *partial);
            if mixed {
                if let Some(analysis) = file.projection.analysis() {
                    captured.insert(id.clone(), analysis.clone());
                } else {
                    missing.push((
                        id.clone(),
                        file.record.clone(),
                        file.section,
                        file.stamp.clone(),
                    ));
                }
            }
        }
        if !missing.is_empty() {
            let repository = Arc::clone(&document.repository);
            drop(document);
            for (id, record, section, _) in &missing {
                let (source, _) = sources(&self.store, &repository, record, *section).await?;
                let analysis = self
                    .diff
                    .compare(DiffRequest {
                        matcher: forge_diff::engine::DiffMatcher::Lines,
                        source,
                        priority: WorkPriority::Visible,
                    })
                    .await
                    .map_err(|error| {
                        crate::StatusError::external("analyze discard selection", error)
                    })?;
                captured.insert(id.clone(), analysis);
            }
            document = owner.lock().await;
            document._admission.check()?;
            ensure!(
                document.revision == input.revision
                    && document.input.get(&input.view) == Some(&input.sequence),
                "discard input changed while capturing sources"
            );
            for (id, record, _, stamp) in &missing {
                let current = document
                    .file
                    .get(id)
                    .context("discard target disappeared")?;
                ensure!(
                    current.record == *record && current.stamp == *stamp,
                    "discard source changed"
                );
            }
        }
        let visibility = document.diff_view.committed().visibility;
        let mut scoped_source = selected
            .iter()
            .filter(|(_, selected)| {
                input.action != "ignore" && selected.requires_comparison(visibility)
            })
            .map(|(id, _)| {
                (
                    id.clone(),
                    crate::selection::SelectedSource::capture(&document.file[id], &document.hunk),
                )
            })
            .collect::<HashMap<_, _>>();
        let mut scoped_edit = HashMap::new();
        if !scoped_source.is_empty() {
            let repository = Arc::clone(&document.repository);
            drop(document);
            for (id, source) in &mut scoped_source {
                let selected = &selected
                    .iter()
                    .find(|(target, _)| target == id)
                    .context("selected source disappeared")?
                    .1;
                source
                    .prepare_comparison(self, &repository, selected.whole)
                    .await?;
                if let Some(analysis) = &source.analysis {
                    let edit = selected.capture(
                        analysis,
                        source.comparison.as_deref(),
                        visibility,
                        if input.action == "stage" {
                            forge_diff::edit::EditDirection::Forward
                        } else {
                            forge_diff::edit::EditDirection::Reverse
                        },
                    )?;
                    captured.insert(id.clone(), analysis.clone());
                    scoped_edit.insert(id.clone(), edit);
                }
            }
            document = owner.lock().await;
            document._admission.check()?;
            ensure!(
                document.revision == input.revision
                    && document.input.get(&input.view) == Some(&input.sequence),
                "scoped status input changed while capturing sources"
            );
            for (id, source) in &scoped_source {
                let current = document.file.get(id).context("scoped target disappeared")?;
                ensure!(
                    current.record == source.observed.change
                        && current.stamp == source.observed.worktree
                        && current.generation == source.generation,
                    "scoped status source changed"
                );
            }
        }
        let mut action = Vec::new();
        let mut observed = Vec::new();
        let observed_head = document.observed_head.clone();
        let mut private_path = Vec::new();
        let mut ignored_unstage = std::collections::HashSet::new();
        for (id, selected) in selected {
            let file = &document.file[&id];
            if scoped_edit
                .get(&id)
                .and_then(Option::as_ref)
                .is_some_and(|edit| edit.is_empty())
            {
                continue;
            }
            if input.action == "ignore" {
                if file.section == StatusSection::Staged {
                    let mut path = vec![file.record.path.clone()];
                    if let forge_git::snapshot::PathState::Tracked {
                        relocation: Some(relocation),
                        ..
                    } = &file.record.state
                        && relocation.kind == forge_git::snapshot::ChangeKind::Renamed
                    {
                        path.push(relocation.origin.clone());
                    }
                    ignored_unstage.extend(path.iter().cloned());
                    private_path.extend(path.iter().cloned());
                    action.push(whole_action(file.section, path, "unstage")?);
                } else if matches!(
                    file.section,
                    StatusSection::Unstaged | StatusSection::Untracked
                ) {
                    private_path.push(file.record.path.clone());
                }
                continue;
            }
            if file.section == StatusSection::Ignored
                && matches!(input.action.as_str(), "stage" | "unstage")
            {
                private_path.push(file.record.path.clone());
                if input.action == "unstage" {
                    continue;
                }
            }
            if (input.action == "stage" && file.section == StatusSection::Staged)
                || (input.action == "unstage" && file.section != StatusSection::Staged)
            {
                continue;
            }
            validate_action(file.section, &input.action)?;
            observed.push(forge_git::snapshot::ObservedPath {
                analysis: Default::default(),
                change: file.record.clone(),
                worktree: file.stamp.clone(),
                origin: file.origin_stamp.clone(),
                worktree_count: None,
            });
            if selected.whole && !captured.contains_key(&id) {
                let mut path = vec![file.record.path.clone()];
                if let forge_git::snapshot::PathState::Tracked {
                    relocation: Some(relocation),
                    ..
                } = &file.record.state
                    && relocation.kind == forge_git::snapshot::ChangeKind::Renamed
                {
                    path.push(relocation.origin.clone());
                }
                action.push(whole_action(file.section, path, &input.action)?);
            } else {
                let direction = match input.action.as_str() {
                    "stage" => PatchDirection::Stage,
                    "unstage" => PatchDirection::Unstage,
                    "discard" if file.section == StatusSection::Staged => {
                        PatchDirection::DiscardStaged
                    }
                    "discard" => PatchDirection::Discard,
                    _ => unreachable!("validated Git action"),
                };
                action.push(GitWriteAction::Patch {
                    direction,
                    target: PatchTarget {
                        scoped: scoped_edit.remove(&id).flatten().map(Box::new),
                        path: file.record.path.clone(),
                        analysis: (**captured
                            .get(&id)
                            .or(file.projection.analysis())
                            .context("selection analysis expired")?)
                        .clone(),
                        selected: if selected.whole {
                            captured[&id].hunks().iter().map(|hunk| hunk.id).collect()
                        } else {
                            selected.hunk.keys().copied().collect()
                        },
                    },
                });
            }
        }
        if input.action == "discard" {
            action = combine_discard(action)?;
        }
        private_path.sort_by(|left, right| left.raw().cmp(right.raw()));
        private_path.dedup();
        let expected: crate::ignored::IgnoredPathSet = private_path
            .iter()
            .filter(|path| document.ignored.contains(*path))
            .cloned()
            .collect();
        let repository = Arc::clone(&document.repository);
        let root = repository
            .identity
            .worktree_root
            .clone()
            .context("ignored paths require worktree")?;
        let directory = self
            .ignored_directory
            .lock()
            .expect("ignored directory lock")
            .clone();
        if !private_path.is_empty() {
            ensure!(
                directory.is_some(),
                "Forge ignored-path persistence is unavailable"
            );
        }
        drop(document);
        if action.is_empty() {
            if private_path.is_empty()
                && visibility == forge_diff::visibility::DiffVisibility::Public
            {
                return Ok(StatusAction::Projection(None));
            }
            ensure!(
                !private_path.is_empty(),
                "selection contains no applicable changes"
            );
            let directory = directory.context("ignored persistence unavailable")?;
            let ignored = input.action == "ignore";
            let retained = private_path
                .iter()
                .map(|path| path.retained_bytes() * 2 + 64)
                .sum::<usize>();
            let ignored_paths = self
                .store
                .reads
                .submit(retained, move |cancellation| {
                    cancellation.check()?;
                    Ok(crate::ignored::update(
                        &directory,
                        &root,
                        &expected,
                        &private_path,
                        ignored,
                    ))
                })?
                .finish()
                .await??;
            let mut document = owner.lock().await;
            document._admission.check()?;
            // A concurrent refresh or Git write owns newer observations. Reconcile from disk
            // rather than applying a marker result to a different document version.
            if document.revision != input.revision || !document.pending.is_empty() {
                drop(document);
                return Ok(StatusAction::Projection(
                    self.refresh(&input.document).await?,
                ));
            }
            // An in-flight repository refresh may still hold the previous marker set.
            repository.invalidate()?;
            let changed = document
                .ignored
                .symmetric_difference(&ignored_paths)
                .collect();
            let ids = document.affected_targets(&changed);
            let paths: HashMap<_, _> = ids
                .iter()
                .map(|id| {
                    let file = &document.file[id];
                    (&file.record.path, crate::selection::observed(file))
                })
                .collect();
            let paths = paths.into_values().collect::<Vec<_>>();
            document.ignored = ignored_paths;
            let delta = Self::replace_paths(&mut document, &ids, &paths)?;
            return Ok(StatusAction::Projection(Some(delta)));
        }
        let action = if action.len() == 1 {
            action.pop().expect("one action")
        } else {
            GitWriteAction::Batch { action }
        };
        let mut intent = self.writer.prepare(repository, action).await?;
        intent.validate_observed_sources(&observed_head, observed)?;
        if !private_path.is_empty() {
            let directory = directory.context("ignored persistence unavailable")?;
            let stage = input.action == "stage";
            let ignore = input.action == "ignore";
            intent.set_settlement_handler(Arc::new(move |outcome| {
                let completed: Vec<_> = private_path
                    .iter()
                    .filter(|path| {
                        (!stage && !ignored_unstage.contains(*path))
                            || outcome.target.iter().any(|target| {
                                target.path.as_ref() == Some(*path)
                                    && target.completion
                                        == forge_git::writer::TargetCompletion::Completed
                            })
                    })
                    .cloned()
                    .collect();
                if !completed.is_empty() {
                    crate::ignored::settle(&directory, &root, &expected, &completed, ignore)?;
                }
                Ok(())
            }))?;
        }
        Ok(StatusAction::Write(self.writer.submit(intent)?))
    }

    pub async fn open_target(&self, input: StatusInput) -> Result<StatusOpenTarget> {
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        let target = validate_input(&mut document, &input)?;
        let file_target = document
            .hunk
            .get(&target)
            .map_or(&target, |hunk| &hunk.file);
        let file = document
            .file
            .get(file_target)
            .context("status target has no source file")?;
        let coordinate = match &input.location {
            StatusLocation::Body {
                block, position, ..
            } => {
                let source = file.source_row.get(block);
                if input.action == "open_removed" {
                    Some(
                        source
                            .and_then(|source| {
                                source
                                    .removals
                                    .iter()
                                    .find(|(column, _)| *column == position.column)
                            })
                            .context("inline deletion has no source")?
                            .1,
                    )
                } else {
                    source
                        .and_then(|source| source.start)
                        .map(|mut coordinate| {
                            coordinate.line += position.row;
                            coordinate
                        })
                }
            }
            _ => None,
        }
        .unwrap_or(forge_syntax::source::SourceCoordinate {
            side: forge_syntax::source::SourceSide::New,
            line: 0,
            byte_column: 0,
        });
        let root = document
            .repository
            .identity
            .worktree_root
            .as_ref()
            .context("source target requires a worktree")?;
        let captured = document.comparison.is_some();
        let path = (!captured || file.review.is_some())
            .then(|| forge_git::validate_path(root, &file.record.path))
            .transpose()?;
        let old = coordinate.side == forge_syntax::source::SourceSide::Old;
        let mut checkout = None;
        let (kind, path, workspace, source_revision) = if let Some(path) = path
            && !old
            && path.try_exists()?
            && (file.review.is_none() || !std::fs::symlink_metadata(&path)?.is_symlink())
        {
            (
                "open_file",
                path.to_str()
                    .context("source path is not UTF-8")?
                    .replace('\\', "/"),
                None,
                None,
            )
        } else {
            let record = file
                .review
                .as_ref()
                .map_or(&file.record, |review| review.original_record());
            let forge_git::snapshot::PathState::Tracked {
                head,
                index,
                relocation,
            } = &record.state
            else {
                crate::error::bail!("source target has no captured Git blob");
            };
            let from_base = (captured || file.review.is_some() || file.section == StatusSection::Staged)
                && (old || index.mode == 0);
            let (object, source_path) = if from_base {
                (
                    head,
                    relocation
                        .as_ref()
                        .map_or(&record.path, |move_| &move_.origin),
                )
            } else {
                (index, &record.path)
            };
            ensure!(
                object.mode != 0 && !object.object.is_null(),
                "captured source blob is unavailable"
            );
            if captured && !old && !from_base && matches!(object.mode, 0o100644 | 0o100755) {
                checkout = Some((root.clone(), source_path.clone(), object.object));
            }
            (
                "open_source",
                STANDARD.encode(source_path.raw()),
                Some(
                    root.to_str()
                        .context("source workspace is not UTF-8")?
                        .replace('\\', "/"),
                ),
                Some(format!("object:{}", object.object)),
            )
        };
        let row = if file.review.is_some() && matches!(&input.location, StatusLocation::Body { .. })
        {
            file.projected
                .as_ref()
                .map(|projected| projected.review_line(file.section, coordinate))
                .unwrap_or(Some(coordinate.line))
                .context("the reviewed row has no source location")?
        } else {
            coordinate.line
        };
        let column = if input.action == "open_removed" {
            coordinate.byte_column
        } else {
            input.position().column
        };
        let mut target = StatusOpenTarget {
            input,
            id: document.next_id("open")?,
            kind,
            path,
            row,
            column,
            workspace,
            source_revision,
        };
        drop(document);
        if let Some((root, path, object)) = checkout
            && let Some(path) = tokio::task::spawn_blocking(move || -> Result<Option<PathBuf>> {
                let path = forge_git::validate_path(&root, &path)?;
                let metadata = match std::fs::symlink_metadata(&path) {
                    Ok(metadata) if metadata.is_file() => metadata,
                    Ok(_) => return Ok(None),
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
                    Err(error) => return Err(error.into()),
                };
                let mut file = std::fs::File::open(&path)?;
                let hash = gix::objs::compute_stream_hash(
                    object.kind(), gix::objs::Kind::Blob, &mut file, metadata.len(),
                    &mut gix::progress::Discard, &AtomicBool::new(false),
                ).map_err(|error| crate::StatusError::external("compare checkout with reviewed blob", error))?;
                Ok((hash == object).then_some(path))
            }).await??
        {
            target.kind = "open_file";
            target.path = path.to_str().context("source path is not UTF-8")?.replace('\\', "/");
            target.source_revision = None;
            target.workspace = None;
        }
        Ok(target)
    }

    pub fn close(&self, id: &DocumentId) -> bool {
        let admitted = self.admitted.cancel(id);
        self.document
            .lock()
            .expect("status document lock")
            .remove(id)
            .is_some()
            || admitted
    }

    pub async fn close_collected(&self, id: &DocumentId) -> bool {
        let closed = self.close(id);
        self.admitted.wait_closed(id).await;
        closed
    }

    pub fn close_all(&self) {
        self.closed.store(true, Ordering::Release);
        self.admitted.cancel_all();
        self.document.lock().expect("status document lock").clear();
    }

    pub async fn close_view(
        &self,
        id: &DocumentId,
        view: &forge_buffer::identity::ViewId,
    ) -> Result<Option<StatusDelta>> {
        let owner = self.get(id)?;
        let mut document = owner.lock().await;
        document.input.remove(view);
        Ok(None)
    }

    pub async fn body_snapshot(
        &self,
        id: &DocumentId,
        file: u64,
        generation: u64,
    ) -> Result<BodyDelivery> {
        let owner = self.get(id)?;
        let document = owner.lock().await;
        document._admission.check()?;
        let file = document
            .file
            .get(&file_target(file))
            .context("status body file disappeared")?;
        ensure!(
            file.generation == generation,
            "status body generation changed"
        );
        Ok(BodyDelivery {
            file_record: file.source_statistics.map(|_| file.semantic()),
            document: id.clone(),
            file: file.id,
            generation,
            patch: None,
            snapshot: file.body.as_ref().map(|body| body.snapshot()),
            state: file.projection.state().clone(),
            more: matches!(
                file.projection.state(),
                BodyState::Deferred | BodyState::Partial
            ),
            syntax_diagnostic: None,
        })
    }

    pub(crate) fn get(&self, id: &DocumentId) -> Result<Arc<tokio::sync::Mutex<StatusDocument>>> {
        self.document
            .lock()
            .expect("status document lock")
            .get(id)
            .cloned()
            .context("unknown status document")
    }

    pub(crate) fn deliver_notice(
        &self,
        document: &mut StatusDocument,
        target: &TargetId,
        file: &mut FileTarget,
    ) -> Result<BodyDelivery> {
        document._admission.check()?;
        file.body_mut()?;
        if matches!(
            file.projection.state(),
            BodyState::Ready | BodyState::Unavailable(_) | BodyState::Failed(_)
        ) {
            let patch = if !file.notice_delivered {
                match &file.projection {
                    crate::document::SourceProjection::Summary(diagnostic)
                    | crate::document::SourceProjection::Unavailable(diagnostic)
                    | crate::document::SourceProjection::Failed(diagnostic) => {
                        let block = label(
                            BlockId(document.next_id("notice")?),
                            &diagnostic.replace(['\n', '\r'], " "),
                            "Comment",
                            Some(target.clone()),
                        )?;
                        let body = file.body_mut()?;
                        let after = body.block_count();
                        let patch = body.edit(after..after, vec![block])?;
                        file.notice_delivered = true;
                        patch
                    }
                    _ => None,
                }
            } else {
                None
            };
            return body_delivery(document, file, patch);
        }
        body_delivery(document, file, None)
    }

    pub(crate) async fn load(
        &self,
        repository: &Arc<forge_git::repository::RepositoryState>,
        record: &forge_git::snapshot::PathRecord,
        section: StatusSection,
        prepared: Option<&forge_git::snapshot::PreparedAnalysis>,
        projected: Option<&crate::mutation::ProjectedIndex>,
    ) -> Result<LoadedBody> {
        let generation = repository.generation();
        let content = self
            .load_content(repository, record, section, prepared, projected)
            .await?;
        let source = match content {
            forge_diff::body::DiffContent::Text(source) => source,
            forge_diff::body::DiffContent::Binary { before, after } => {
                return Ok(LoadedBody::Summary(
                    forge_diff_view::file_header::binary_summary(Some((before, after))),
                ));
            }
            forge_diff::body::DiffContent::MissingPayload { before, after } => {
                return Err(forge_git::content::SourceUnavailable(format!(
                    "LFS content not downloaded: {}",
                    forge_diff_view::file_header::size_change(before, after)
                ))
                .into());
            }
        };
        let (old_syntax, new_syntax, diagnostic) = self.source_syntax(record, &source).await;
        let analysis = self
            .diff
            .compare_with_syntax(
                source,
                old_syntax.clone(),
                new_syntax.clone(),
                WorkPriority::Visible,
            )
            .await
            .map_err(|error| crate::StatusError::external("compare Status sources", error))?;
        ensure!(
            projected.is_some() || generation == repository.generation(),
            "status body source generation changed"
        );
        Ok(LoadedBody::Text(
            analysis, old_syntax, new_syntax, diagnostic,
        ))
    }

    async fn load_content(
        &self,
        repository: &Arc<forge_git::repository::RepositoryState>,
        record: &forge_git::snapshot::PathRecord,
        section: StatusSection,
        prepared: Option<&forge_git::snapshot::PreparedAnalysis>,
        projected: Option<&crate::mutation::ProjectedIndex>,
    ) -> Result<forge_diff::body::DiffContent> {
        if projected.is_some()
            && !repository
                .lfs_paths(&self.store, record.source_paths().cloned().collect())
                .await?
                .value
                .is_empty()
        {
            return Err(forge_git::content::SourceUnavailable(
                "LFS content awaits index settlement".into(),
            )
            .into());
        }
        if let Some(projected) = projected {
            Ok(forge_diff::body::DiffContent::Text(
                projected.sources(self, repository, section).await?.0,
            ))
        } else {
            crate::source::body_sources(&self.store, repository, record, section, prepared).await
        }
    }

    async fn source_syntax(
        &self,
        record: &forge_git::snapshot::PathRecord,
        source: &forge_syntax::source::SourcePair,
    ) -> (
        Option<HighlightedSource>,
        Option<HighlightedSource>,
        Option<String>,
    ) {
        let Some(language) = crate::source::diff_language(&record.path, source) else {
            return (None, None, None);
        };
        let ((old_syntax, old_diagnostic), (new_syntax, new_diagnostic)) = tokio::join!(
            optional_syntax(
                &self.syntax,
                ParseRequest {
                    source: source.old.clone(),
                    language,
                    priority: WorkPriority::Visible,
                    deadline: None,
                },
            ),
            optional_syntax(
                &self.syntax,
                ParseRequest {
                    source: source.new.clone(),
                    language,
                    priority: WorkPriority::Visible,
                    deadline: None,
                },
            ),
        );
        let diagnostic = old_diagnostic
            .into_iter()
            .chain(new_diagnostic)
            .collect::<Vec<_>>();
        (
            old_syntax,
            new_syntax,
            (!diagnostic.is_empty()).then(|| diagnostic.join("\n")),
        )
    }
}

fn body_delivery(
    document: &StatusDocument,
    file: &mut FileTarget,
    patch: Option<BufferPatch>,
) -> Result<BodyDelivery> {
    let first = patch.as_ref().is_some_and(|patch| patch.base.0 == 0);
    let snapshot = if first {
        Some(file.body_mut()?.snapshot())
    } else {
        None
    };
    Ok(BodyDelivery {
        file_record: None,
        document: document.id.clone(),
        file: file.id,
        generation: file.generation,
        snapshot,
        patch: if first { None } else { patch },
        state: file.projection.state().clone(),
        more: matches!(
            file.projection.state(),
            BodyState::Deferred | BodyState::Partial
        ),
        syntax_diagnostic: None,
    })
}

fn validate_input(document: &mut StatusDocument, input: &StatusInput) -> Result<TargetId> {
    let target = resolve_input(document, input)?;
    document.input.insert(input.view.clone(), input.sequence);
    Ok(target)
}

fn resolve_input(document: &StatusDocument, input: &StatusInput) -> Result<TargetId> {
    resolve_position(document, input)?.context("status input position has no target")
}

pub(crate) fn resolve_position(
    document: &StatusDocument,
    input: &StatusInput,
) -> Result<Option<TargetId>> {
    document._admission.check()?;
    input.validate()?;
    ensure!(
        input.revision == document.revision,
        "status input uses a stale revision"
    );
    ensure!(
        input.sequence.0 > 0
            && document
                .input
                .get(&input.view)
                .is_none_or(|sequence| *sequence < input.sequence),
        "status input sequence was already accepted"
    );
    resolve_location(document, &input.location)
}

fn resolve_location(
    document: &StatusDocument,
    location: &StatusLocation,
) -> Result<Option<TargetId>> {
    match location {
        StatusLocation::Boundary { .. } => Ok(None),
        StatusLocation::File { id } => {
            let target = file_target(*id);
            ensure!(
                document.file.contains_key(&target),
                "status file disappeared"
            );
            Ok(Some(target))
        }
        StatusLocation::Section { section } => {
            ensure!(
                document.section_files(*section).next().is_some(),
                "status section disappeared"
            );
            Ok(Some(TargetId(format!("section:{section:?}"))))
        }
        StatusLocation::Context { role } => {
            let target = TargetId(format!("status:context:{role}"));
            ensure!(
                document
                    .context
                    .as_ref()
                    .is_some_and(|context| context.action(&target).is_some()),
                "context target disappeared"
            );
            Ok(Some(target))
        }
        StatusLocation::Body {
            file,
            generation,
            revision,
            block,
            position,
            target,
        } => {
            let file = document
                .file
                .get(&file_target(*file))
                .context("status body file disappeared")?;
            ensure!(
                file.generation == *generation,
                "status body generation changed"
            );
            let body = file.body.as_ref().context("status body is not loaded")?;
            ensure!(body.revision() == *revision, "status body revision changed");
            let block = body.block(block).context("status body block disappeared")?;
            TextRange {
                start: *position,
                end: *position,
            }
            .validate(&block.text)?;
            let resolved = block.target_at(*position);
            ensure!(
                target
                    .as_ref()
                    .is_none_or(|target| Some(target) == resolved),
                "status target does not match position"
            );
            Ok(resolved.cloned())
        }
    }
}

fn section_target(target: &TargetId) -> Option<StatusSection> {
    [
        StatusSection::Staged,
        StatusSection::Unstaged,
        StatusSection::Untracked,
        StatusSection::Conflicted,
        StatusSection::Ignored,
    ]
    .into_iter()
    .find(|section| target.0 == format!("section:{section:?}"))
}

fn validate_action(section: StatusSection, action: &str) -> Result<()> {
    match action {
        "stage" => ensure!(section != StatusSection::Staged, "target is already staged"),
        "unstage" => ensure!(section == StatusSection::Staged, "target is not staged"),
        "discard" => {}
        _ => crate::error::bail!("unknown status action"),
    }
    Ok(())
}

fn whole_action(
    section: StatusSection,
    path: Vec<forge_git::RepositoryPath>,
    action: &str,
) -> Result<GitWriteAction> {
    validate_action(section, action)?;
    Ok(match action {
        "stage" => GitWriteAction::Stage { path },
        "unstage" => GitWriteAction::Unstage { path },
        "discard" => GitWriteAction::Discard {
            path,
            source: if section == StatusSection::Staged {
                DiscardSource::Head
            } else {
                DiscardSource::Index
            },
        },
        _ => unreachable!("validated status action"),
    })
}

#[derive(Serialize)]
pub struct NavigationDelivery {
    pub effect: Option<NavigationEffect>,
    pub body: Option<BodyDelivery>,
    pub more: bool,
}

/// Carry a published source-line destination or a bounded body delivery.
#[derive(Default, Serialize)]
pub struct SourceLineDelivery {
    /// Body update to install before resolving the destination.
    pub body: Option<BodyDelivery>,
    /// Exact changed row in the current body revision.
    pub location: Option<StatusLocation>,
    /// Continue the lookup after applying this delivery.
    pub more: bool,
}

#[derive(Serialize)]
pub struct NavigationEffect {
    pub document: DocumentId,
    pub revision: forge_buffer::identity::DocumentRevision,
    pub view: forge_buffer::identity::ViewId,
    pub sequence: forge_buffer::identity::InputSequence,
    pub id: String,
    pub kind: &'static str,
    pub location: StatusLocation,
}

fn selected_files(
    document: &StatusDocument,
    _input: &StatusInput,
    selection: Option<&StatusSelection>,
    target: &TargetId,
) -> Result<HashMap<TargetId, SelectedFile>> {
    let mut selected = HashMap::new();
    if let Some(selection) = selection {
        ensure!(
            !selection.target.is_empty(),
            "invalid status selection size"
        );
        for location in &selection.target {
            let target =
                resolve_location(document, location)?.context("status selection has no target")?;
            select_target(document, &target, &mut selected);
        }
    } else {
        select_target(document, target, &mut selected);
    }
    Ok(selected)
}

fn select_target(
    document: &StatusDocument,
    target: &TargetId,
    selected: &mut HashMap<TargetId, SelectedFile>,
) {
    if let Some(section) = section_target(target) {
        for id in document.section_files(section) {
            selected.entry(id.clone()).or_default().whole = true;
        }
    } else if document.file.contains_key(target) {
        selected.entry(target.clone()).or_default().whole = true;
    } else if let Some(hunk) = document.hunk.get(target) {
        selected
            .entry(hunk.file.clone())
            .or_default()
            .include(&hunk.raw, hunk.declaration.as_deref());
    }
}

#[expect(
    clippy::large_enum_variant,
    reason = "The router consumes one action immediately. Keep the public status delta inline without allocating a separate box for each projection."
)]
pub enum StatusAction {
    Accepted(crate::StatusActionAccepted, crate::StatusOperationTicket),
    Write(GitWriteTicket),
    Projection(Option<StatusDelta>),
}

fn combine_discard(action: Vec<GitWriteAction>) -> Result<Vec<GitWriteAction>> {
    let mut result: Vec<GitWriteAction> = Vec::new();
    for next in action {
        let path = match &next {
            GitWriteAction::Discard { path, .. } => &path[0],
            GitWriteAction::Patch { target, .. } => &target.path,
            _ => crate::error::bail!("invalid discard action"),
        };
        let existing = result
            .last()
            .filter(|action| match action {
                GitWriteAction::Discard { path: previous, .. } => previous.first() == Some(path),
                GitWriteAction::Patch { target, .. } => target.path == *path,
                _ => false,
            })
            .map(|_| result.len() - 1);
        let Some(index) = existing else {
            result.push(next);
            continue;
        };
        let previous = result.remove(index);
        let combined = match (previous, next) {
            (
                GitWriteAction::Discard { mut path, .. },
                GitWriteAction::Discard { path: other, .. },
            ) => {
                path.extend(other);
                path.sort_by(|left, right| left.raw().cmp(right.raw()));
                path.dedup();
                GitWriteAction::Discard {
                    path,
                    source: DiscardSource::Head,
                }
            }
            (
                GitWriteAction::Patch {
                    direction: PatchDirection::DiscardStaged,
                    target: staged,
                },
                GitWriteAction::Patch {
                    direction: PatchDirection::Discard,
                    target: unstaged,
                },
            )
            | (
                GitWriteAction::Patch {
                    direction: PatchDirection::Discard,
                    target: unstaged,
                },
                GitWriteAction::Patch {
                    direction: PatchDirection::DiscardStaged,
                    target: staged,
                },
            ) => GitWriteAction::DiscardCombined { staged, unstaged },
            _ => crate::error::bail!("incompatible discard selections for one path"),
        };
        result.insert(index, combined);
    }
    Ok(result)
}
