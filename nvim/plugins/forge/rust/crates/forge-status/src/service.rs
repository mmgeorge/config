use std::{
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};
use forge_buffer::{
    BodyState,
    block::GapExpansion,
    admission::DocumentAdmissionStore,
    identity::{BlockId, DocumentId, DocumentRevision, TargetId},
    patch::{BufferPatch, BufferSnapshot},
};
use forge_diff::{engine::DiffEngine, line_mapping::LineMapping};
use forge_diff_view::{source_filter::SourceFilters, view::DiffViewOptions};
use forge_git::{
    RepositoryPath,
    mutation::OperationId,
    repository::RepositoryState,
    revision::comparison::{ComparisonRequest, compare_stash},
    snapshot::LineStats,
    stash::{self, StashEntry, StashSide, StashTarget},
    store::RepositoryStore,
    writer::{GitWriteAction, GitWriteService, GitWriteTicket, WriteOutcome, WriteTargetState},
};
use forge_syntax::{
    source::{SourceSide, SourceVersion},
    syntax::SourceAnalysis,
    workers::WorkPriority,
};
use serde::Serialize;
use tokio::{sync::broadcast, time::timeout};

use crate::{
    StatusOperationTicket, StatusSection, StatusUpdate,
    stash::{StashAction, StashResult},
    document::{FileTarget, StatusDocument, label},
    mutation::DocumentLifetime,
    protocol::{
        CountTarget, FileMatch, StatusDelta, StatusInput, StatusLocation, StatusSelection,
        StatusSnapshot, file_target,
    },
    selection::{resolve_position, validate_input},
    source::{LoadedBody, load_body, load_content, source_syntax},
    write_selection::StatusAction,
};

const OPEN_STAGE_DEADLINE: Duration = Duration::from_secs(8);
const FILE_QUERY_PAGE_LIMIT: usize = 100;

/// Loaded source from the displayed side of a Status file.
pub struct DiscussionSource {
    /// Selected side after applying the empty-source fallback.
    pub side: SourceSide,
    /// Immutable bytes from the loaded comparison.
    pub version: SourceVersion,
}

/// Original discussion ranges translated to the current source.
#[derive(Debug, Serialize)]
pub struct DiscussionPlacement {
    pub(crate) side: SourceSide,
    pub unchanged: bool,
    pub ranges: Vec<Option<[u64; 2]>>,
}

impl DiscussionSource {
    /// Translate one-based original ranges and omit ranges without a valid placement.
    pub fn translate(&self, original: &[u8], ranges: Vec<[u64; 2]>) -> Result<DiscussionPlacement> {
        let unchanged = original == self.version.bytes();
        let ranges = if unchanged {
            let lines = self.version.newline().line_count as u64;
            ranges
                .into_iter()
                .map(|[first, last]| {
                    (first > 0 && first <= last && last <= lines).then_some([first, last])
                })
                .collect()
        } else {
            let mapping = LineMapping::new(std::str::from_utf8(original)?, self.version.text());
            ranges
                .into_iter()
                .map(|range| mapping.translate(range))
                .collect()
        };
        Ok(DiscussionPlacement {
            side: self.side,
            unchanged,
            ranges,
        })
    }
}

#[derive(Debug, Serialize)]
pub struct FileBodyUpdate {
    /// Header derived from this body, scoped to the same file generation.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file_record: Option<crate::protocol::StatusFile>,
    pub patch: Option<BufferPatch>,
    pub(crate) document: DocumentId,
    pub file: u64,
    pub(crate) generation: u64,
    pub snapshot: Option<BufferSnapshot>,
    pub state: BodyState,
    pub more: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) syntax_diagnostic: Option<String>,
}

#[derive(Debug, Serialize)]
pub struct StatusOpenTarget {
    #[serde(flatten)]
    pub(crate) input: StatusInput,
    pub(crate) id: String,
    pub kind: &'static str,
    pub path: String,
    pub row: usize,
    pub column: usize,
}

/// Reports bounded phase durations for one successful status document open.
#[derive(Debug, Serialize)]
pub struct StatusOpenTiming {
    pub(crate) admission_ms: u128,
    pub(crate) repository_discovery_ms: u128,
    #[serde(rename = "repository_observation_ms")]
    pub(crate) repository_scan_ms: u128,
    #[serde(rename = "repository_observation")]
    pub repository_scan: forge_git::snapshot::SnapshotTiming,
    pub(crate) context_collection_ms: u128,
    pub(crate) ignored_paths_ms: u128,
    pub(crate) document_build_ms: u128,
    pub(crate) document_insert_ms: u128,
    pub(crate) total_ms: u128,
    pub(crate) changed_path_count: usize,
    pub file_count: usize,
}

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
        }
    }

    /// List the current Git stash stack for the owning Status repository.
    pub async fn stash_list(&self, document: &DocumentId) -> Result<Vec<StashEntry>> {
        Ok(stash::list(&self.store, self.stash_repository(document).await?).await?)
    }

    /// Open one immutable stash layer with the normal Status file body machinery.
    pub async fn stash_open(
        &self,
        parent: &DocumentId,
        id: DocumentId,
        target: StashTarget,
        side: StashSide,
        options: DiffViewOptions,
    ) -> Result<StatusSnapshot> {
        id.validate()?;
        let repository = self.stash_repository(parent).await?;
        let admission = self.admitted.admit(id.clone())?;
        let snapshot =
            compare_stash(&self.store, Arc::clone(&repository), target.clone(), side).await?;
        let comparison = ComparisonRequest {
            reference: snapshot.commit.to_string(),
            head: None,
            worktree: false,
            path: None,
        };
        let mut document = StatusDocument::comparison(
            id,
            repository,
            &snapshot,
            comparison,
            admission,
            "Stash".to_owned(),
        )?;
        document.stash = Some((target, side));
        let request = document
            .diff_view
            .request_options(options)
            .map_err(|error| crate::StatusError::external("prepare stash diff options", error))?;
        ensure!(
            document.diff_view.commit(request),
            "stash diff options superseded"
        );
        crate::mutation::finish_open(self, document, DocumentLifetime::Registered).await
    }

    /// Validate editor identities, reserve a repository write, and wait for settlement.
    pub async fn stash_write(
        &self,
        document: &DocumentId,
        action: StashAction,
    ) -> Result<StashResult> {
        let repository = self.stash_repository(document).await?;
        crate::stash::write(self, document, repository, action).await
    }

    /// Move captured changes between review sections without updating the Git index.
    ///
    /// Whole-file targets move the file. Normal body targets expand to their raw
    /// hunks, while a Visual selection uses only the addressed changed lines.
    /// Persist progress for the resolved base and checkout. Reject obsolete
    /// inputs, changed source versions, and conflicting updates from another view.
    pub async fn review(
        &self,
        input: StatusInput,
        selection: Option<StatusSelection>,
    ) -> Result<StatusDelta> {
        let destination = match input.action.as_str() {
            "viewed" => StatusSection::Staged,
            "unviewed" => StatusSection::Unstaged,
            _ => crate::error::bail!("invalid branch review action"),
        };
        crate::review::apply(self, input, selection, destination).await
    }

    /// Subscribe to status changes published by worktree mutations.
    pub fn subscribe_updates(&self) -> broadcast::Receiver<Arc<StatusUpdate>> {
        self.mutation.event.subscribe()
    }

    /// Adopt a confirmed discard only while its base document, HEAD, and repository
    /// generation still match. Otherwise the editor requests a fresh snapshot.
    pub async fn discard_settlement(
        &self,
        id: &DocumentId,
        base: DocumentRevision,
        outcome: &WriteOutcome,
    ) -> Result<Option<crate::StatusDelta>> {
        let Some(settled) = outcome.settled.as_ref().filter(|_| {
            outcome.settlement_diagnostic.is_none()
                && outcome
                    .target
                    .iter()
                    .all(|target| target.state == WriteTargetState::Completed)
        }) else {
            return Ok(None);
        };
        let handle = self.get(id)?;
        let repository = Arc::clone(&handle.lock().await.repository);
        let mutations = self.mutation.lock(&repository).await?;
        let mut document = handle.lock().await;
        if mutations.has_pending()
            || document.revision != base
            || document.displayed_head != settled.head
            || repository.generation() != settled.generation
            || document.comparison.is_some()
        {
            return Ok(None);
        }
        document._admission.check()?;
        let applicable = |path: &RepositoryPath| {
            document
                .local_path
                .as_ref()
                .is_none_or(|selected| selected == path)
        };
        let affected: HashSet<_> = outcome
            .affected
            .iter()
            .filter(|path| applicable(path))
            .cloned()
            .chain(
                settled
                    .path
                    .iter()
                    .filter(|p| applicable(&p.change.path))
                    .map(|p| p.change.path.clone()),
            )
            .collect();
        let ids: Vec<_> = affected
            .iter()
            .flat_map(|path| document.path_targets(path))
            .collect();
        let paths: Vec<_> = settled
            .path
            .iter()
            .filter(|p| affected.contains(&p.change.path))
            .cloned()
            .collect();
        Ok(Some(crate::mutation::replace_paths(&mut document, &ids, &paths)?))
    }

    /// Close document admission and collect the outstanding write tickets for editor shutdown.
    pub async fn close_for_editor_exit(&self) -> Vec<(OperationId, StatusOperationTicket)> {
        self.close_all();
        self.mutation.outstanding().await
    }

    /// Queue the submitted message against the index left by earlier writers.
    pub async fn commit_message(
        &self,
        document: &DocumentId,
        message: String,
    ) -> Result<Arc<WriteOutcome>> {
        let handle = self.get(document)?;
        let repository = {
            let doc = handle.lock().await;
            ensure!(
                doc.comparison.is_none(),
                "comparison documents are read-only"
            );
            Arc::clone(&doc.repository)
        };
        crate::mutation::commit(self, repository, message).await
    }

    /// Commit linked inline comparisons with their owning status view in one native transaction.
    pub async fn change_diff_views(
        &self,
        input: StatusInput,
        related: Vec<DocumentId>,
    ) -> Result<Vec<StatusUpdate>> {
        let parent = self.get(&input.document)?;
        let mut selected = Vec::new();
        for id in related {
            if id != input.document && !selected.iter().any(|(previous, _)| previous == &id) {
                selected.push((id.clone(), self.get(&id)?));
            }
        }
        let repository = parent.lock().await.repository.identity.worktree.clone();
        for (_, document_handle) in &selected {
            let related = document_handle.lock().await;
            ensure!(
                related.repository.identity.worktree == repository,
                "linked diff belongs to another worktree"
            );
            ensure!(
                related.comparison.is_some(),
                "linked diff is not a read-only comparison"
            );
        }
        crate::diff_view::change_views(self, input, parent, selected).await
    }

    /// Expand a control in the addressed body without resolving a Git action.
    pub async fn expand_gap(
        &self,
        input: StatusInput,
        gap: GapExpansion,
    ) -> Result<FileBodyUpdate> {
        let crate::StatusLocation::Body {
            file,
            block,
            position,
            ..
        } = &input.location
        else {
            crate::error::bail!("expected a source gap in a file body");
        };
        crate::diff_view::expand_gap(self, &input, gap, file_target(*file), block, position.row).await
    }

    /// Resolve expansion from the captured native declaration target.
    pub async fn source_section(&self, input: StatusInput) -> Result<FileBodyUpdate> {
        if matches!(
            input.action.as_str(),
            "toggle_extraction" | "toggle_replacement"
        ) {
            return crate::diff_view::toggle_row(self, input).await;
        }
        let expanded = match input.action.as_str() {
            "source_expand" => true,
            "source_collapse" => false,
            _ => crate::error::bail!("unknown source section action"),
        };
        let document_handle = self.get(&input.document)?;
        let (target, identity) = {
            let mut document = document_handle.lock().await;
            let target = crate::selection::resolve_position(&document, &input)?
                .context("source section target is missing")?;
            let target = document
                .hunk
                .get(&target)
                .context("source section expired")?;
            let identity = target
                .declaration
                .clone()
                .context("target is not a semantic declaration")?;
            let target = target.file.clone();
            document.input.insert(input.view.clone(), input.sequence);
            (target, identity)
        };
        crate::diff_view::demand_source_view(
            self,
            &input.document,
            &target,
            crate::diff_view::SourceViewChange::Declaration { identity, expanded },
        )
        .await
    }

    async fn stash_repository(&self, document: &DocumentId) -> Result<Arc<RepositoryState>> {
        let document_handle = self.get(document)?;
        let document = document_handle.lock().await;
        document._admission.check()?;
        ensure!(
            document.comparison.is_none() && document.local_path.is_none(),
            "stash commands require ForgeStatus"
        );
        Ok(Arc::clone(&document.repository))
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
            .submit(move |cancellation| {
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

    /// Open a working tree with the editor's diff preferences and report acquisition costs.
    /// Publish section and file headers without reading diff bodies or building syntax trees.
    pub async fn open_with_view(
        &self,
        id: DocumentId,
        path: PathBuf,
        view: forge_diff_view::view::DiffViewOptions,
    ) -> Result<(StatusSnapshot, StatusOpenTiming)> {
        self.read_worktree(id, path, view, DocumentLifetime::Registered)
            .await
    }

    /// Read a worktree with pending index changes and release its admission before returning.
    /// The snapshot has no live document, subscription or watcher.
    pub async fn worktree_preview(&self, id: DocumentId, path: PathBuf) -> Result<StatusSnapshot> {
        let (snapshot, _) = self
            .read_worktree(id, path, Default::default(), DocumentLifetime::Preview)
            .await?;
        Ok(snapshot)
    }

    async fn read_worktree(
        &self,
        id: DocumentId,
        path: PathBuf,
        view: forge_diff_view::view::DiffViewOptions,
        lifetime: DocumentLifetime,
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
        let repository = timeout(OPEN_STAGE_DEADLINE, self.store.open(path))
            .await
            .context("status open timed out while discovering its repository")??
            .context("status path has no Git repository")?;
        let repository_discovery_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let repository_snapshot =
            timeout(OPEN_STAGE_DEADLINE, repository.status_paths(&self.store))
                .await
                .context("status open timed out while scanning repository status")??;
        let repository_scan_ms = stage_started.elapsed().as_millis();
        let changed_path_count = repository_snapshot.path.len();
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
            &repository_snapshot,
            admission,
            context,
            ignored,
        )?;
        initial_view(&mut document, view)?;
        let document_build_ms = stage_started.elapsed().as_millis();
        let stage_started = Instant::now();
        let snapshot = crate::mutation::finish_open(self, document, lifetime).await?;
        let file_count = snapshot.file.len();
        let document_insert_ms = stage_started.elapsed().as_millis();
        Ok((
            snapshot,
            StatusOpenTiming {
                admission_ms,
                repository_discovery_ms,
                repository_scan_ms,
                repository_scan: repository_snapshot.timing,
                context_collection_ms,
                ignored_paths_ms,
                document_build_ms,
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
        let document_handle = self.get(id)?;
        let mut document = document_handle.lock().await;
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
        side: SourceSide,
    ) -> Result<(PathBuf, DiscussionSource)> {
        let document_handle = self.get(id)?;
        let document = document_handle.lock().await;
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
            .and_then(|target| target.source_state.analysis())
            .context("Status source changed or is no longer loaded")?;
        let pair = source.source();
        let (side, version) = match side {
            SourceSide::Old if !pair.old().bytes().is_empty() => (SourceSide::Old, pair.old()),
            SourceSide::New if !pair.new_side().bytes().is_empty() => {
                (SourceSide::New, pair.new_side())
            }
            SourceSide::Old => (SourceSide::New, pair.new_side()),
            SourceSide::New => (SourceSide::Old, pair.old()),
        };
        Ok((
            root,
            DiscussionSource {
                side,
                version: version.clone(),
            },
        ))
    }

    /// Read counts for live file handles without publishing a new inventory or loading bodies.
    pub async fn line_counts(
        &self,
        id: &DocumentId,
        files: Vec<crate::protocol::CountTarget>,
    ) -> Result<Vec<crate::protocol::FileCount>> {
        use forge_git::snapshot::{ChangeKind, PathSnapshot, WorktreeStamp};
        ensure!(
            files.len() <= FILE_QUERY_PAGE_LIMIT,
            "line count page exceeds 100 files"
        );
        let document_handle = self.get(id)?;
        let document = document_handle.lock().await;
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
            if let Some(preview) = &file.index_preview {
                if file.review.is_some() {
                    let source = preview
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
            paths.push(PathSnapshot {
                change,
                worktree: WorktreeStamp::Unchecked,
                origin: None,
                worktree_count: None,
            });
        }
        drop(document);
        let counted_paths = if paths.is_empty() {
            Vec::new()
        } else {
            match repository.count_headers(&self.store, paths).await {
                Err(error) if forge_git::repository::can_retry_snapshot(&error) => {
                    return Ok(Vec::new());
                }
                result => result?.value,
            }
        };
        // The saved review split has no Git object. Count its two sections
        // against their captured endpoints on the shared diff worker.
        let mut counts = Vec::with_capacity(partial.len());
        for (target, source) in partial {
            let analysis = source
                .prepare(&self.diff, [None, None])
                .analyze_one(WorkPriority::Visible)
                .await
                .map_err(|error| crate::StatusError::external("count partial review", error))?;
            let lines = analysis.line_counts();
            let stats = LineStats::Exact {
                added: lines.added,
                deleted: lines.deleted,
            };
            counts.push((target, stats));
        }
        let mut document = document_handle.lock().await;
        document._admission.check()?;
        if repository.generation() != generation {
            return Ok(Vec::new());
        }
        let mut result = Vec::with_capacity(counted_paths.len() + counts.len());
        for (target, counted) in targets.into_iter().zip(counted_paths) {
            let Some(file) = document.file.get_mut(&file_target(target.id)) else {
                continue;
            };
            if file.generation != target.generation || file.index_preview.is_some() {
                continue;
            }
            let stats = if file.comparison_source().1 == StatusSection::Staged {
                counted.change.staged_stats
            } else if counted.change.unstaged_stats == LineStats::Lfs {
                LineStats::Lfs
            } else if counted.worktree == file.stamp {
                file.worktree_count = counted.worktree_count;
                counted.change.unstaged_stats
            } else {
                LineStats::Unknown
            };
            result.push(file.header_count(stats));
        }
        for (target, stats) in counts {
            let Some(file) = document.file.get_mut(&file_target(target.id)) else {
                continue;
            };
            if file.generation == target.generation && file.index_preview.is_some() {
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
        let document_handle = self.get(id)?;
        let document = document_handle.lock().await;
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
                        file.index_preview.clone(),
                        file.filter_counts,
                    )
                })
            })
            .collect::<Vec<_>>();
        drop(document);

        let mut result = Vec::with_capacity(targets.len());
        let mut counted = Vec::new();
        for (target, record, section, stamp, preview, counts) in targets {
            ensure!(
                repository.generation() == generation,
                "status file filtering was superseded"
            );
            let matched = async {
                if preview.is_none()
                    && section == StatusSection::Staged
                    && let LineStats::Exact { added, deleted } = record.staged_stats
                    && let Some(matches) = filters.full_counts(options, added, deleted)
                {
                    return Ok((matches, None));
                }
                let worktree = preview.is_none()
                    && matches!(
                        section,
                        StatusSection::Unstaged | StatusSection::Untracked | StatusSection::Ignored
                    )
                    && stamp != forge_git::snapshot::WorktreeStamp::Unchecked;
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
                    LineStats::Exact { added, deleted } if preview.is_none() => {
                        Some((added, deleted))
                    }
                    _ => None,
                });
                if let Some(matches) =
                    counts.and_then(|(added, deleted)| filters.full_counts(options, added, deleted))
                {
                    return Ok((matches, None));
                }
                let content = load_content(
                    &self.store,
                    &repository,
                    &record,
                    section,
                    preview.as_deref(),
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
                    && source.old().identity() != source.new_side().identity()
                {
                    return Ok((false, None));
                }
                if source.old().bytes().is_empty() || source.new_side().bytes().is_empty() {
                    let counts = forge_diff::compute_counts(&source);
                    counted.push((target, counts.added, counts.deleted));
                    if let Some(matches) =
                        filters.full_counts(options, counts.added, counts.deleted)
                    {
                        return Ok((matches, None));
                    }
                }
                let (old, new, diagnostic) = source_syntax(&self.syntax, &record, &source).await;
                if diagnostic.is_some() {
                    return Ok((true, diagnostic));
                }
                let analysis = source
                    .prepare(&self.diff, [old.as_ref(), new.as_ref()])
                    .with_cache_policy(forge_diff::comparison::CachePolicy::Transient)
                    .analyze_one(WorkPriority::Visible)
                    .await
                    .map_err(|error| {
                        crate::StatusError::external("compare Status sources", error)
                    })?;
                let (matches, counts) = self
                    .syntax
                    .pool()
                    .run(WorkPriority::Visible, move || {
                        Ok::<_, crate::StatusError>((
                            filters.matches(&analysis, old.as_ref(), new.as_ref(), options)?,
                            analysis.line_counts(),
                        ))
                    })
                    .await
                    .map_err(|error| {
                        crate::StatusError::external("admit Status file filter", error)
                    })?
                    .context("status file filter worker ended")??;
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

        let mut document = document_handle.lock().await;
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
            .submit(move |cancellation| {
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
            })?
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
            .submit(move |cancellation| {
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
            })?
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
        let snapshot = repository.status_with_counts(&self.store).await?;
        let ignored = self.load_ignored(&repository).await?;
        let mut document =
            StatusDocument::local(id.clone(), repository, &snapshot, path, admission, ignored)?;
        initial_view(&mut document, view)?;
        crate::mutation::finish_open(self, document, DocumentLifetime::Registered).await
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
        let mut snapshot = forge_git::revision::comparison::compare(
            &self.store,
            Arc::clone(&repository),
            request.clone(),
        )
        .await?
        .value;
        let title = request.reference.clone();
        if !request.worktree {
            request.reference = snapshot.commit.to_string();
        }
        let review = if request.worktree {
            crate::review::restore_review(self, &repository, &mut snapshot).await?
        } else {
            Default::default()
        };
        let mut document = StatusDocument::comparison(
            id.clone(),
            repository,
            &snapshot,
            request,
            admission,
            title,
        )?;
        crate::review::attach(&mut document, &review);
        initial_view(&mut document, view)?;
        crate::mutation::finish_open(self, document, DocumentLifetime::Registered).await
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
        let document_handle = self.get(id)?;
        if document_handle.lock().await.stash.is_some() {
            return Ok(None);
        }
        let repository = Arc::clone(&document_handle.lock().await.repository);
        let waiting = Instant::now();
        let _refresh = repository.begin_status_refresh().await;
        timing("repository_lock", waiting);
        let reconcile = Instant::now();
        self.writer.reconcile(&repository).await?;
        timing("writer_reconcile", reconcile);
        if self.mutation.has_pending(&repository).await {
            return Ok(None);
        }
        let comparison = document_handle.lock().await.comparison.clone();
        repository.invalidate()?;
        let reading = Instant::now();
        if let Some(comparison) = comparison {
            let generation = repository.generation();
            let mut snapshot = forge_git::revision::comparison::compare(
                &self.store,
                Arc::clone(&repository),
                comparison,
            )
            .await?
            .value;
            timing("comparison_read", reading);
            let mut document = document_handle.lock().await;
            let review = if snapshot.worktree {
                crate::review::restore_review(self, &repository, &mut snapshot).await?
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
                    target: snapshot.commit,
                },
                &snapshot.path,
                None,
                Default::default(),
            )?;
            crate::review::attach(&mut document, &review);
            let checkout_changed = document.comparison_checkout != snapshot.checkout;
            document.comparison_checkout = snapshot.checkout;
            if checkout_changed {
                if delta.is_none() {
                    document.revision = document.revision.next()?;
                }
                return Ok(Some(crate::reconcile::delta(&before, &document.snapshot())));
            }
            return Ok(delta);
        }
        let local_path = document_handle.lock().await.local_path.clone();
        let snapshot = if local_path.is_some() {
            repository.status_with_counts(&self.store).await?
        } else {
            repository.status_paths(&self.store).await?
        };
        timing("status_read", reading);
        let ignored = self.load_ignored(&repository).await?;
        if let Some(path) = local_path {
            let mutations = self.mutation.lock(&repository).await?;
            if mutations.has_pending() {
                return Ok(None);
            }
            let path_snapshots: Vec<_> = snapshot
                .path
                .iter()
                .filter(|snapshot| snapshot.change.affects(&path))
                .cloned()
                .collect();
            let mut document = document_handle.lock().await;
            ensure!(
                snapshot.generation == repository.generation(),
                "status refresh was invalidated"
            );
            return crate::reconcile::reconcile(
                &mut document,
                &snapshot.head,
                &path_snapshots,
                None,
                ignored,
            );
        }
        let context = self
            .context
            .collect_repository(Arc::clone(&repository))
            .await?;
        let mutations = self.mutation.lock(&repository).await?;
        if mutations.has_pending() {
            return Ok(None);
        }
        let mut document = document_handle.lock().await;
        ensure!(
            snapshot.generation == repository.generation(),
            "status refresh was invalidated"
        );
        crate::reconcile::reconcile(
            &mut document,
            &snapshot.head,
            &snapshot.path,
            Some(context),
            ignored,
        )
    }

    pub async fn context_action(
        &self,
        input: StatusInput,
    ) -> Result<crate::context::ContextAction> {
        let document_handle = self.get(&input.document)?;
        let mut document = document_handle.lock().await;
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
        let document_handle = self.get(&input.document)?;
        let (repository, action) = {
            let mut document = document_handle.lock().await;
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
        let intent = self
            .writer
            .reserve_with_preconditions(repository, action)
            .await?;
        Ok(self.writer.submit(intent)?)
    }

    /// Produces one bounded body update. `more` indicates that another page is available.
    /// Body blocks remain installed when demand stops or a window collapses its native fold.
    pub async fn navigate(&self, input: StatusInput, forward: bool) -> Result<NavigationReply> {
        let document_handle = self.get(&input.document)?;
        let mut document = document_handle.lock().await;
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
                Ok(NavigationReply {
                    cursor: None,
                    body: Some(body),
                    more: true,
                })
            }
            crate::navigation::Destination::Header(location) => {
                document.input.insert(input.view.clone(), input.sequence);
                Ok(NavigationReply {
                    body: None,
                    more: false,
                    cursor: Some(CursorMove {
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
                Ok(NavigationReply {
                    cursor: None,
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
    ) -> Result<SourceLineReply> {
        use crate::navigation::{SourceDestination, source_destination};

        let document_handle = self.get(&input.document)?;
        let document = document_handle.lock().await;
        resolve_position(&document, &input)?;
        let file = match source_destination(&document, filename, line) {
            SourceDestination::End => return Ok(SourceLineReply::default()),
            SourceDestination::Row(location) => {
                return Ok(SourceLineReply {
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
        let document = document_handle.lock().await;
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
        Ok(SourceLineReply {
            body: Some(body),
            location,
            more,
        })
    }

    /// Load a file body, deferring invalidated reads to the next demand without caching a failure.
    pub async fn demand(&self, mut input: StatusInput) -> Result<FileBodyUpdate> {
        let mut syntax_diagnostic = None;
        let document_handle = self.get(&input.document)?;
        let mut document = document_handle.lock().await;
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
        if matches!(file.source_state.state(), BodyState::Loading)
            && file
                .source_state
                .loading()
                .is_some_and(|active| active.load(Ordering::Acquire))
        {
            return Ok(FileBodyUpdate {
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
        if file.source_state.analysis().is_none()
            && !matches!(
                file.source_state.state(),
                BodyState::Ready | BodyState::Unavailable(_) | BodyState::Failed(_)
            )
        {
            let active = Arc::new(AtomicBool::new(true));
            file.source_state = crate::document::SourceLoadState::Loading(Arc::clone(&active));
            let lease = LoadingLease(active);
            let (record, section) = file.comparison_source();
            let record = record.clone();
            let stamp = file.stamp.clone();
            let preview = file.index_preview.clone();
            let repository = Arc::clone(&document.repository);
            drop(document);
            let loaded = load_body(self, &repository, &record, section, preview.as_deref()).await;
            ensure!(
                self.get(&input.document)
                    .is_ok_and(|current| Arc::ptr_eq(&current, &document_handle)),
                "status demand document closed"
            );
            document = document_handle.lock().await;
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
                        .source_state
                        .loading()
                        .is_some_and(|active| Arc::ptr_eq(active, &lease.0)),
                "status demand was superseded"
            );
            match loaded {
                Ok(LoadedBody::Summary(summary)) => {
                    file.source_state = crate::document::SourceLoadState::Summary(summary)
                }
                Ok(LoadedBody::Text(analysis, old_syntax, new_syntax, diagnostic)) => {
                    if let Some(statistics) = statistics {
                        file.retain_statistics(statistics);
                    }
                    file.source_view = None;
                    file.source_state = crate::document::SourceLoadState::loaded(analysis);
                    file.old_syntax = old_syntax;
                    file.new_syntax = new_syntax;
                    file.context_requested = true;
                    syntax_diagnostic = diagnostic;
                }
                Err(error) if matches!(error.kind(), crate::StatusError::Git(source) if forge_git::repository::can_retry_snapshot(source)) =>
                {
                    file.source_state = crate::document::SourceLoadState::Deferred;
                }
                Err(error) => {
                    file.source_state = if error.source_unavailable() {
                        crate::document::SourceLoadState::Unavailable(format!("{error:#}"))
                    } else {
                        crate::document::SourceLoadState::Failed(format!("{error:#}"))
                    };
                }
            }
            drop(lease);
        }
        if document.file[&file_id].source_state.analysis().is_some() {
            drop(document);
            let mut update = crate::diff_view::demand_source_view(
                    self,
                    &input.document,
                    &file_id,
                    crate::diff_view::SourceViewChange::Demand,
                )
                .await?;
            update.syntax_diagnostic = syntax_diagnostic.or(update.syntax_diagnostic);
            return Ok(update);
        }
        let mut file = document
            .file
            .remove(&file_id)
            .context("status file disappeared")?;
        let result = self
            .update_body_notice(&mut document, &file_id, &mut file)
            .map(|mut update| {
                update.syntax_diagnostic = syntax_diagnostic;
                update
            });
        document.file.insert(file_id, file);
        result
    }

    /// Resolve stage, unstage, discard, and ignore from native file or raw-hunk identity.
    /// The editor confirms discard before admitting this call.
    pub async fn act(
        &self,
        input: StatusInput,
        selection: Option<StatusSelection>,
    ) -> Result<StatusAction> {
        let unignore = if input.action == "unstage" {
            let document_handle = self.get(&input.document)?;
            let document = document_handle.lock().await;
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
        if matches!(input.action.as_str(), "stage" | "unstage") && !unignore {
            let (accepted, ticket) = crate::mutation::admit_mutation(self, input, selection).await?;
            return Ok(StatusAction::Accepted(accepted, ticket));
        }
        crate::write_selection::write_selection(self, input, selection, unignore).await
    }

    pub async fn open_target(&self, input: StatusInput) -> Result<StatusOpenTarget> {
        let document_handle = self.get(&input.document)?;
        let mut document = document_handle.lock().await;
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
        let path = forge_git::validate_path(root, &file.record.path)?;
        if file.review.is_some() || document.comparison.is_some() {
            ensure!(
                !std::fs::symlink_metadata(&path)?.is_symlink(),
                "cannot open a review target through a symbolic link"
            );
        }
        let path = path
            .to_str()
            .context("source path is not UTF-8")?
            .replace('\\', "/");
        let row = if file.review.is_some() && matches!(&input.location, StatusLocation::Body { .. })
        {
            file.index_preview
                .as_ref()
                .and_then(|preview| preview.review_line(file.section, coordinate))
                .unwrap_or(coordinate.line)
        } else {
            coordinate.line
        };
        let column = if input.action == "open_removed" {
            coordinate.byte_column
        } else {
            input.position().column
        };
        Ok(StatusOpenTarget {
            input,
            id: document.next_id("open")?,
            kind: "open_file",
            path,
            row,
            column,
        })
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
    ) -> Result<()> {
        let document_handle = self.get(id)?;
        let mut document = document_handle.lock().await;
        document.input.remove(view);
        Ok(())
    }

    pub async fn body_snapshot(
        &self,
        id: &DocumentId,
        file: u64,
        generation: u64,
    ) -> Result<FileBodyUpdate> {
        let document_handle = self.get(id)?;
        let document = document_handle.lock().await;
        document._admission.check()?;
        let file = document
            .file
            .get(&file_target(file))
            .context("status body file disappeared")?;
        ensure!(
            file.generation == generation,
            "status body generation changed"
        );
        Ok(FileBodyUpdate {
            file_record: file.source_statistics.map(|_| file.semantic()),
            document: id.clone(),
            file: file.id,
            generation,
            patch: None,
            snapshot: file.body.as_ref().map(|body| body.snapshot()),
            state: file.source_state.state().clone(),
            more: matches!(
                file.source_state.state(),
                BodyState::Deferred | BodyState::Partial
            ),
            syntax_diagnostic: None,
        })
    }

    pub fn get(&self, id: &DocumentId) -> Result<Arc<tokio::sync::Mutex<StatusDocument>>> {
        self.document
            .lock()
            .expect("status document lock")
            .get(id)
            .cloned()
            .context("unknown status document")
    }

    pub(crate) fn update_body_notice(
        &self,
        document: &mut StatusDocument,
        target: &TargetId,
        file: &mut FileTarget,
    ) -> Result<FileBodyUpdate> {
        document._admission.check()?;
        file.body_mut()?;
        if matches!(
            file.source_state.state(),
            BodyState::Ready | BodyState::Unavailable(_) | BodyState::Failed(_)
        ) {
            let patch = if !file.diagnostic_rendered {
                match &file.source_state {
                    crate::document::SourceLoadState::Summary(diagnostic)
                    | crate::document::SourceLoadState::Unavailable(diagnostic)
                    | crate::document::SourceLoadState::Failed(diagnostic) => {
                        let block = label(
                            BlockId(document.next_id("notice")?),
                            &diagnostic.replace(['\n', '\r'], " "),
                            "ForgeMuted",
                            Some(target.clone()),
                        )?;
                        let body = file.body_mut()?;
                        let after = body.block_count();
                        let patch = body.edit(after..after, vec![block])?;
                        file.diagnostic_rendered = true;
                        patch
                    }
                    _ => None,
                }
            } else {
                None
            };
            return body_update(document, file, patch);
        }
        body_update(document, file, None)
    }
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

fn body_update(
    document: &StatusDocument,
    file: &mut FileTarget,
    patch: Option<BufferPatch>,
) -> Result<FileBodyUpdate> {
    let first = patch.as_ref().is_some_and(|patch| patch.base.0 == 0);
    let snapshot = if first {
        Some(file.body_mut()?.snapshot())
    } else {
        None
    };
    Ok(FileBodyUpdate {
        file_record: None,
        document: document.id.clone(),
        file: file.id,
        generation: file.generation,
        snapshot,
        patch: if first { None } else { patch },
        state: file.source_state.state().clone(),
        more: matches!(
            file.source_state.state(),
            BodyState::Deferred | BodyState::Partial
        ),
        syntax_diagnostic: None,
    })
}

#[derive(Serialize)]
pub struct NavigationReply {
    #[serde(rename = "effect")]
    pub(crate) cursor: Option<CursorMove>,
    pub(crate) body: Option<FileBodyUpdate>,
    pub(crate) more: bool,
}

/// Carry a published source-line destination or a body update.
#[derive(Default, Serialize)]
pub struct SourceLineReply {
    /// Body update to install before resolving the destination.
    pub(crate) body: Option<FileBodyUpdate>,
    /// Exact changed row in the current body revision.
    pub(crate) location: Option<StatusLocation>,
    /// Continue the lookup after applying this update.
    pub(crate) more: bool,
}

/// Move the cursor in the addressed Status view and revision.
#[derive(Serialize)]
pub(crate) struct CursorMove {
    pub(crate) document: DocumentId,
    pub(crate) revision: forge_buffer::identity::DocumentRevision,
    pub(crate) view: forge_buffer::identity::ViewId,
    pub(crate) sequence: forge_buffer::identity::InputSequence,
    pub(crate) id: String,
    kind: &'static str,
    pub(crate) location: StatusLocation,
}
