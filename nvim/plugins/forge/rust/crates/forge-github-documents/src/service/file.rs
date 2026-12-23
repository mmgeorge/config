use forge_diff::source::DocumentPair;
use std::{path::PathBuf, sync::Arc, time::Instant};

use crate::error::{Context, Result, ReviewDocumentError, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock, TargetRange, TextPosition, TextRange},
    document::BufferDocument,
    identity::{BlockId, DocumentId, TargetId},
    text::BufferText,
};
use forge_diff::cache::AnalysisHandle;
use forge_diff_view::navigation::FileNavigation;
use forge_git::{RepositoryPath, revision::pinned};
use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::{HighlightedSource, ParseRequest, SyntaxLanguage},
    workers::{WorkBudget, WorkPriority},
};
use serde::Serialize;

use super::{ReviewComparisonIdentity, ReviewSectionKind, ReviewService};

#[derive(Clone, Debug, Serialize)]
pub struct ReviewFileAnalysis {
    pub path: String,
    pub base_commit: String,
    pub head_commit: String,
    pub merge_base: String,
    pub old_blob: Option<String>,
    pub new_blob: Option<String>,
    pub syntax_diagnostic: Option<String>,
    pub more: bool,
}

#[derive(Debug, Serialize)]
pub struct ReviewFileDelivery {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timing: Option<ReviewDiffTiming>,
    #[serde(flatten)]
    pub file: ReviewFileAnalysis,
    pub patch: Option<forge_buffer::patch::BufferPatch>,
}

impl std::ops::Deref for ReviewFileDelivery {
    type Target = ReviewFileAnalysis;
    fn deref(&self) -> &Self::Target {
        &self.file
    }
}

/// Native timings recorded while loading or projecting a PR diff.
#[derive(Clone, Debug, Default, Serialize)]
pub struct ReviewDiffTiming {
    /// PR file path for a file expansion.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    /// Published commit ID for a commit expansion.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub commit: Option<String>,
    /// Microseconds spent acquiring local Git objects.
    pub source_us: u64,
    /// Microseconds spent validating and comparing source bytes.
    pub diff_us: u64,
    /// Microseconds spent analyzing source syntax.
    pub syntax_us: u64,
    /// Microseconds spent preparing and publishing review rows.
    pub projection_us: u64,
}

pub(super) struct LocalMergeBase {
    directory: PathBuf,
    comparison: ReviewComparisonIdentity,
    commit: String,
}

#[derive(Clone)]
pub(crate) struct RetainedFile {
    /// Limit comment anchors if neither exact alignment matches the published sides.
    remote_lines: Option<Arc<[Vec<usize>; 2]>>,
    navigation: Option<FileNavigation>,
    pub commit: Option<String>,
    pub identity: ReviewComparisonIdentity,
    pub summary: ReviewFileAnalysis,
    pub diff: AnalysisHandle,
    pub old_syntax: Option<HighlightedSource>,
    pub new_syntax: Option<HighlightedSource>,
    pub(super) rows: ReviewRows,
    pub(super) target:
        Arc<std::collections::BTreeMap<TargetId, super::thread_projection::ReviewTarget>>,
    pub(super) changes: Arc<std::collections::HashMap<BlockId, forge_buffer::change::ChangeScope>>,
    pub(super) source_anchor: Arc<Vec<forge_buffer::block::SourceAnchor>>,
    pub source_projection: Option<Arc<forge_diff_view::source_projection::SourceDiffProjection>>,
    pub view_revision: u64,
}

/// Track the canonical block range and hold pending rows until the layout can publish them.
#[derive(Clone, Default)]
pub(super) struct ReviewRows {
    pending: Option<Arc<Vec<BufferBlock>>>,
    pub(super) retained_prefix: usize,
    pub(super) published_count: usize,
}

impl ReviewRows {
    /// Keep newly rendered rows until the canonical document accepts them.
    pub(super) fn prepare(&mut self, rows: Vec<BufferBlock>) {
        self.retained_prefix = 0;
        self.pending = Some(Arc::new(rows));
    }

    /// Move a prepared body into the canonical document's splice.
    pub(super) fn take_pending(&mut self) -> Option<Vec<BufferBlock>> {
        self.pending.take().map(Arc::unwrap_or_clone)
    }

    /// Keep a body available when its heading no longer exists in the document.
    pub(super) fn detach(&mut self, rows: Vec<BufferBlock>) {
        self.published_count = 0;
        self.prepare(rows);
    }

    /// Record the newly published range and release any independent preparation rows.
    pub(super) fn publish(&mut self, count: usize) {
        self.pending = None;
        self.retained_prefix = 0;
        self.published_count = count;
    }

    /// Copy just this body into a separate full-reflow capture.
    pub(super) fn capture(
        &self,
        document: Option<&BufferDocument>,
        start: Option<usize>,
    ) -> Result<Vec<BufferBlock>> {
        if let Some(rows) = &self.pending {
            return Ok((**rows).clone());
        }
        if self.published_count == 0 {
            return Ok(Vec::new());
        }
        let document = document.context("published review body lost its document")?;
        let start = start.context("published review body lost its anchor")?;
        Ok(document
            .blocks(document.revision(), start..start + self.published_count)?
            .cloned()
            .collect())
    }
}

pub(super) enum FileViewChange {
    Continuation,
    Declaration { identity: String, expanded: bool },
    Gap(forge_buffer::block::GapExpansion),
    Options(forge_diff_view::view::DiffViewOptions),
}

pub(super) async fn prepare_file_view(
    pool: Arc<forge_syntax::workers::AnalysisPool>,
    mut file: RetainedFile,
    change: FileViewChange,
) -> Result<RetainedFile> {
    let permit = pool
        .reserve(WorkPriority::Foreground, WorkBudget::new(512 * 1024, None))
        .map_err(ReviewDocumentError::AnalysisAdmission)?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let result = (|| {
            match change {
                FileViewChange::Continuation => {
                    ensure!(file.summary.more, "review file has no continuation");
                    project_next(&mut file)?;
                }
                FileViewChange::Gap(request) => {
                    let projection = file
                        .source_projection
                        .as_mut()
                        .context("source projection is missing")?;
                    Arc::make_mut(projection).expand_gap(&request)?;
                    project_current(&mut file)?;
                }
                FileViewChange::Declaration { identity, expanded } => {
                    let projection = file
                        .source_projection
                        .as_mut()
                        .context("source projection is missing")?;
                    Arc::make_mut(projection).declaration(
                        &identity,
                        expanded,
                        forge_diff_view::view::page_limits(),
                    )?;
                    project_current(&mut file)?;
                }
                FileViewChange::Options(options) => {
                    let mut projection = file
                        .source_projection
                        .as_ref()
                        .context("source projection is missing")?
                        .reconfigure(options)?;
                    if !projection.materialized() {
                        projection.demand(forge_diff_view::view::page_limits())?;
                    }
                    file.source_projection = Some(Arc::new(projection));
                    project_current(&mut file)?;
                }
            }
            Ok::<_, ReviewDocumentError>(file)
        })();
        let _ = sender.send(result);
    });
    let result = receiver.await.context("PR source projection worker ended");
    ticket.completed().await;
    result?
}

pub(super) fn publish_file(
    document: &mut crate::review::ReviewDocument,
    mut file: RetainedFile,
) -> Result<ReviewFileDelivery> {
    ensure!(
        document.comparison() == Some(&file.identity),
        "PR comparison changed during source projection"
    );
    let path = file.summary.path.clone();
    let next = document
        .section_revision
        .checked_add(1)
        .context("review section revision exhausted")?;
    let previous = document
        .file
        .get(&path)
        .map_or(0, |file| file.rows.published_count);
    let split = document
        .projected_viewed_progress()
        .filter(|progress| progress.partial(&path))
        .cloned();
    let batched = document.mode == crate::review::ReviewMode::Batched;
    if file.rows.retained_prefix > 0
        && (split.is_some()
            || document
                .projection
                .as_ref()
                .is_none_or(|view| view.block_index(&file_anchor(&path)).is_none()))
    {
        project_current(&mut file)?;
    }
    let patch = match (document.projection.as_mut(), split) {
        (Some(projection), Some(progress)) => split_patch(projection, &file, &progress)?,
        (Some(projection), None) => file_patch(projection, &mut file, previous, batched)?,
        (None, _) => None,
    };
    let summary = file.summary.clone();
    publish_file_targets(document, file);
    document.section_revision = next;
    Ok(ReviewFileDelivery {
        timing: None,
        file: summary,
        patch,
    })
}

/// Replace the file owner and its action entries following successful publication.
pub(super) fn publish_file_targets(
    document: &mut crate::review::ReviewDocument,
    file: RetainedFile,
) {
    let path = file.summary.path.clone();
    if let Some(previous) = document.file.insert(path.clone(), file) {
        for target in previous.target.keys() {
            document.projection_target.remove(target);
        }
    }
    document.projection_target.extend(
        document.file[&path]
            .target
            .iter()
            .map(|(id, target)| (id.clone(), target.clone())),
    );
}

/// Update both placements in one revision without touching draft regions between them.
/// Keep the unsplit rows on the file for later progress changes.
fn split_patch(
    projection: &mut BufferDocument,
    file: &RetainedFile,
    progress: &forge_diff_view::presentation::file_review::ReviewProgress,
) -> Result<Option<forge_buffer::patch::BufferPatch>> {
    let path = &file.summary.path;
    let prefix = section_prefix(path);
    let mut rows = file.rows.capture(None, None)?;
    for block in &mut rows {
        block.metadata.change_scope = file.changes.get(&block.id).cloned();
    }
    use forge_buffer::region::{BlockSpan, Boundary, RegionEdit};
    let mut edits = Vec::new();
    for (suffix, block) in ["", ":review-viewed"]
        .into_iter()
        .zip(progress.split(path, rows))
    {
        let Some(heading) = projection.block_index(&BlockId(format!("{prefix}{suffix}:title")))
        else {
            return Ok(None);
        };
        let Some(end) = projection.block_index(&BlockId(format!("{prefix}{suffix}:deferred")))
        else {
            return Ok(None);
        };
        let start = heading + 1;
        let retained = projection
            .blocks(projection.revision(), start..end)?
            .zip(&block)
            .take_while(|(old, new)| old == new)
            .count();
        if retained < end - start || retained < block.len() {
            let region = BlockSpan {
                start: Boundary::After(BlockId(format!("{prefix}{suffix}:title"))),
                end: Boundary::Before(BlockId(format!("{prefix}{suffix}:deferred"))),
            };
            let first = if retained == 0 {
                region.start.clone()
            } else {
                Boundary::After(block[retained - 1].id.clone())
            };
            edits.extend(region.edits(
                projection,
                vec![RegionEdit {
                    replace: BlockSpan {
                        start: first,
                        end: region.end.clone(),
                    },
                    insert: block.into_iter().skip(retained).collect(),
                }],
            )?);
        }
    }
    Ok(projection.edit_many(edits)?)
}

pub(super) fn file_patch(
    projection: &mut forge_buffer::document::BufferDocument,
    file: &mut RetainedFile,
    previous: usize,
    batched: bool,
) -> Result<Option<forge_buffer::patch::BufferPatch>> {
    let path = &file.summary.path;
    let Some(anchor) = projection.block_index(&file_anchor(path)) else {
        file.rows.published_count = 0;
        return Ok(None);
    };
    let mut changed = file
        .rows
        .take_pending()
        .context("review file body was not prepared")?;
    if batched {
        for block in &mut changed {
            block.metadata.change_scope = file.changes.get(&block.id).cloned();
        }
    }
    let retained = file.rows.retained_prefix;
    ensure!(
        retained <= previous,
        "review continuation lost its published prefix"
    );
    let count = retained + changed.len();
    let patch = projection.splice(anchor + 1 + retained..anchor + 1 + previous, changed)?;
    file.rows.publish(count);
    Ok(patch)
}

/// Identify the heading whose following blocks contain the retained file body.
pub(super) fn file_anchor(path: &str) -> BlockId {
    BlockId(format!("{}:title", section_prefix(path)))
}

impl ReviewService {
    pub async fn read_file_more(
        &self,
        id: &DocumentId,
        path: String,
    ) -> Result<ReviewFileDelivery> {
        self.change_file_view(id, path, FileViewChange::Continuation)
            .await
    }

    pub(super) async fn change_file_view(
        &self,
        id: &DocumentId,
        path: String,
        change: FileViewChange,
    ) -> Result<ReviewFileDelivery> {
        let owner = self.owner(id)?;
        let pool = self
            .analysis
            .clone()
            .context("review analysis service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review file admission is full")?;
        let (sender, receiver) = tokio::sync::oneshot::channel();
        self.spawn(async move {
            let _admission = admission;
            let _projection = owner.section_projection.lock().await;
            let result = async {
                let (work, revision) = {
                    let document = owner.document.lock().expect("review document poisoned");
                    ensure!(
                        !document.file_loading.contains(&path),
                        "review file acquisition is already running"
                    );
                    let file = document
                        .file
                        .get(&path)
                        .context("review file is not acquired")?;
                    (file.clone(), file.view_revision)
                };
                let work = prepare_file_view(pool, work, change).await?;
                let mut document = owner.document.lock().expect("review document poisoned");
                ensure!(
                    document
                        .file
                        .get(&path)
                        .is_some_and(|file| file.view_revision == revision),
                    "review source presentation was superseded"
                );
                publish_file(&mut document, work)
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review source projection task ended")?
    }

    /// Expand a PR file from the local objects for the published comparison.
    pub async fn read_file(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        path: String,
    ) -> Result<ReviewFileDelivery> {
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let diff = self
            .diff
            .clone()
            .context("review diff service is unavailable")?;
        let syntax = self
            .syntax
            .clone()
            .context("review syntax service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review file admission is full")?;
        let (identity, source) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            ensure!(
                !document.file_loading.contains(&path),
                "review file acquisition is already running"
            );
            let identity = document
                .comparison()
                .cloned()
                .context("PR overview omitted immutable comparison identity")?;
            let source = document
                .file_source(&path)
                .cloned()
                .context("file is not in the observed PR page")?;
            document.file_loading.insert(path.clone());
            (identity, Arc::new(source))
        };
        let service = self.clone();
        let rollback = owner.clone();
        let rollback_path = path.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let spawned = self.spawn(async move {
            let _admission = admission;
            let mut timing = ReviewDiffTiming {
                path: Some(path.clone()),
                ..Default::default()
            };
            let observed: Result<RetainedFile> = async {
                let source_started = Instant::now();
                let repository = service
                    .repositories
                    .open(directory.clone())
                    .await?
                    .context("Open a local checkout containing the published PR commits")?;
                let merge_base = {
                    let mut cached = owner.merge_base.lock().await;
                    if let Some(ancestor) = cached.as_ref()
                        && ancestor.directory == directory
                        && ancestor.comparison == identity
                    {
                        ancestor.commit.clone()
                    } else {
                        let ancestor = pinned::merge_base(
                            &service.repositories,
                            Arc::clone(&repository),
                            identity.base_commit.clone(),
                            identity.head_commit.clone(),
                        )
                        .await?;
                        *cached = Some(LocalMergeBase {
                            directory,
                            comparison: identity.clone(),
                            commit: ancestor.clone(),
                        });
                        ancestor
                    }
                };
                let [old, new] = pinned::blobs(
                    &service.repositories,
                    repository,
                    merge_base.clone(),
                    identity.head_commit.clone(),
                    RepositoryPath::new(
                        source
                            .previous_path
                            .as_deref()
                            .unwrap_or(&path)
                            .as_bytes()
                            .to_vec(),
                    )?,
                    RepositoryPath::new(path.as_bytes().to_vec())?,
                )
                .await?;
                timing.source_us = source_started.elapsed().as_micros() as u64;
                ensure!(
                    old.is_none() == (source.status == "added")
                        && new.is_none() == (source.status == "removed"),
                    "Local file presence disagrees with the PR file list. Refresh the pull request"
                );
                let expected = if source.status == "removed" {
                    old.as_ref()
                } else {
                    new.as_ref()
                };
                ensure!(
                    expected.is_some_and(|blob| blob.id == source.blob),
                    "Local file identity disagrees with the PR file list. Refresh the pull request"
                );
                let summary = ReviewFileAnalysis {
                    path: path.clone(),
                    base_commit: identity.base_commit.clone(),
                    head_commit: identity.head_commit.clone(),
                    merge_base,
                    old_blob: old.as_ref().map(|blob| blob.id.clone()),
                    new_blob: new.as_ref().map(|blob| blob.id.clone()),
                    syntax_diagnostic: None,
                    more: false,
                };
                let navigation = owner
                    .workspace
                    .as_ref()
                    .map(|_| FileNavigation::from_paths(path.clone(), path.clone()));
                analyze_with_patch(
                    &diff,
                    &syntax,
                    identity,
                    summary,
                    [
                        old.map_or_else(Vec::new, |blob| blob.bytes),
                        new.map_or_else(Vec::new, |blob| blob.bytes),
                    ],
                    None,
                    Some(source.clone()),
                    navigation,
                    &mut timing,
                )
                .await
            }
            .await;
            let _projection = owner.section_projection.lock().await;
            let result = async {
                let mut observed = observed?;
                let projection_started = Instant::now();
                let options = owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .diff_view
                    .committed();
                if observed
                    .source_projection
                    .as_ref()
                    .is_some_and(|projection| projection.options() != options)
                {
                    observed = prepare_file_view(
                        service
                            .analysis
                            .clone()
                            .context("review analysis unavailable")?,
                        observed,
                        FileViewChange::Options(options),
                    )
                    .await?;
                }
                let mut document = owner.document.lock().expect("review document poisoned");
                document.file_loading.remove(&path);
                ensure!(
                    document.file_source(&path) == Some(source.as_ref()),
                    "PR file list changed during source projection"
                );
                let mut delivery = publish_file(&mut document, observed)?;
                timing.projection_us += projection_started.elapsed().as_micros() as u64;
                delivery.timing = Some(timing);
                Ok(delivery)
            }
            .await;
            if result.is_err() {
                owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .file_loading
                    .remove(&path);
            }
            let _ = sender.send(result);
        });
        if let Err(failure) = spawned {
            rollback
                .document
                .lock()
                .expect("review document poisoned")
                .file_loading
                .remove(&rollback_path);
            return Err(failure);
        }
        receiver.await.context("review file worker ended")?
    }
}

impl crate::review::ReviewDocument {
    pub(crate) fn comparison(&self) -> Option<&ReviewComparisonIdentity> {
        self.section
            .get(&ReviewSectionKind::Overview)?
            .item
            .first()?
            .comparison
            .as_ref()
    }

    pub(super) fn file_source(&self, path: &str) -> Option<&super::ReviewFileSource> {
        self.section
            .get(&ReviewSectionKind::Files)?
            .item
            .iter()
            .find(|item| item.identity == path)?
            .source
            .as_ref()
    }
}

pub(super) async fn analyze_file(
    diff: &Arc<forge_diff::engine::DiffEngine>,
    syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    identity: ReviewComparisonIdentity,
    summary: ReviewFileAnalysis,
    [old_bytes, new_bytes]: [Vec<u8>; 2],
    commit: Option<String>,
    navigation: Option<FileNavigation>,
    timing: &mut ReviewDiffTiming,
) -> Result<RetainedFile> {
    analyze_with_patch(
        diff,
        syntax,
        identity,
        summary,
        [old_bytes, new_bytes],
        commit,
        None,
        navigation,
        timing,
    )
    .await
}

/// Accept a published layout only when every hunk and every intervening
/// unchanged region agrees with the pinned source pair.
fn published_lines(patch: &str, source: &DocumentPair<SourceVersion>) -> Option<[Vec<usize>; 2]> {
    let text = format!("--- a/source\n+++ b/source\n{patch}");
    let parsed = forge_diff::patch::UnifiedPatch::parse(&text).ok()?;
    let [file] = parsed.file.as_slice() else {
        return None;
    };
    if !file.matches_source(source) {
        return None;
    }
    let mut removed = Vec::new();
    let mut added = Vec::new();
    for row in file.hunk.iter().flat_map(|hunk| &hunk.row) {
        match row.coordinates() {
            forge_diff::RowCoordinates::Removed { old_line } => removed.push(old_line),
            forge_diff::RowCoordinates::Added { new_line } => added.push(new_line),
            forge_diff::RowCoordinates::Context { .. } => {}
        }
    }
    Some([removed, added])
}

async fn analyze_with_patch(
    diff: &Arc<forge_diff::engine::DiffEngine>,
    syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    identity: ReviewComparisonIdentity,
    summary: ReviewFileAnalysis,
    [old_bytes, new_bytes]: [Vec<u8>; 2],
    commit: Option<String>,
    remote: Option<Arc<super::ReviewFileSource>>,
    navigation: Option<FileNavigation>,
    timing: &mut ReviewDiffTiming,
) -> Result<RetainedFile> {
    let diff_started = Instant::now();
    let path = summary.path.clone();
    let pool = syntax.pool();
    let permit = pool
        .reserve(
            WorkPriority::Foreground,
            WorkBudget::new(old_bytes.capacity() + new_bytes.capacity(), None),
        )
        .map_err(ReviewDocumentError::AnalysisAdmission)?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let pair = (|| {
            let source = DocumentPair::Both(
                SourceVersion::new(old_bytes, Representation::GitCanonical)?,
                SourceVersion::new(new_bytes, Representation::GitCanonical)?,
            );
            let published = remote
                .as_ref()
                .and_then(|file| file.patch.as_deref())
                .and_then(|text| published_lines(text, &source));
            Ok::<_, ReviewDocumentError>((source, published))
        })();
        let _ = sender.send(pair);
    });
    let source = receiver.await.context("source validation worker ended");
    ticket.completed().await;
    let (source, published) = source??;
    let (mut old_syntax, mut new_syntax) = (None, None);
    let mut summary = summary;
    timing.diff_us += diff_started.elapsed().as_micros() as u64;
    let syntax_started = Instant::now();
    if let Some(language) = SyntaxLanguage::for_path(&path) {
        let (old, new, diagnostic) = forge_diff_view::projection::optional_syntax_pair(
            syntax,
            ParseRequest {
                source: source.old().clone(),
                language,
                priority: WorkPriority::Foreground,
                deadline: None,
            },
            ParseRequest {
                source: source.new_side().clone(),
                language,
                priority: WorkPriority::Foreground,
                deadline: None,
            },
        )
        .await;
        old_syntax = old;
        new_syntax = new;
        if let Some(diagnostic) = diagnostic {
            summary.syntax_diagnostic = Some(diagnostic);
        }
    }
    timing.syntax_us += syntax_started.elapsed().as_micros() as u64;
    let diff_started = Instant::now();
    // GitHub addresses PR comments by the original line diff. Partitioning
    // those edits by declaration can turn unchanged context into a deletion
    // when a function is extracted. Keep syntax for display on both paths.
    let mut analysis = source
        .prepare(diff, [old_syntax.as_ref(), new_syntax.as_ref()])
        .analyze_one(WorkPriority::Foreground)
        .await
        .map_err(ReviewDocumentError::DiffAnalysis)?;
    let mut remote_lines = None;
    if let Some([removed, added]) = published {
        let agrees = |handle: &AnalysisHandle| {
            handle
                .hunks()
                .iter()
                .flat_map(|h| h.old_lines.clone())
                .eq(removed.iter().copied())
                && handle
                    .hunks()
                    .iter()
                    .flat_map(|h| h.new_lines.clone())
                    .eq(added.iter().copied())
        };
        if !agrees(&analysis) {
            let lines = analysis
                .source()
                .clone()
                .prepare(diff, [None, None])
                .analyze_one(WorkPriority::Foreground)
                .await
                .map_err(ReviewDocumentError::DiffAnalysis)?;
            if agrees(&lines) {
                analysis = lines;
            } else {
                remote_lines = Some(Arc::new([removed, added]));
            }
        }
    }
    timing.diff_us += diff_started.elapsed().as_micros() as u64;
    let mut result = RetainedFile {
        remote_lines,
        navigation,
        commit,
        identity,
        summary,
        diff: analysis,
        old_syntax,
        new_syntax,
        rows: ReviewRows::default(),
        target: Arc::default(),
        changes: Arc::default(),
        source_anchor: Arc::default(),
        source_projection: None,
        view_revision: 0,
    };
    let projection_started = Instant::now();
    let permit = pool
        .reserve(WorkPriority::Foreground, WorkBudget::new(512 * 1024, None))
        .map_err(ReviewDocumentError::AnalysisAdmission)?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let projected = project_next(&mut result).map(|()| result);
        let _ = sender.send(projected);
    });
    let projected = receiver.await.context("PR row projection worker ended");
    ticket.completed().await;
    let result = projected??;
    timing.projection_us += projection_started.elapsed().as_micros() as u64;
    Ok(result)
}

pub(crate) fn section_prefix(path: &str) -> String {
    use std::hash::{Hash, Hasher};
    let mut hash = std::hash::DefaultHasher::new();
    path.hash(&mut hash);
    format!("section:Files:{:016x}", hash.finish())
}

/// Get the block identity prefix shared by every diff row of a pull request file.
pub(crate) fn source_prefix(path: &str) -> String {
    use std::hash::{Hash, Hasher};
    let mut hash = std::hash::DefaultHasher::new();
    path.hash(&mut hash);
    format!("file:{:016x}", hash.finish())
}

pub(crate) fn continuation_block(path: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(format!("{}:more", section_prefix(path))),
        text: BufferText::from_rows(vec!["Additional diff rows are available"])?,
        metadata: BlockMetadata {
            target: vec![TargetRange {
                id: TargetId(format!("{}:more", section_prefix(path))),
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition { row: 1, column: 0 },
                },
            }],
            ..Default::default()
        },
    })
}

fn project_next(file: &mut RetainedFile) -> Result<()> {
    if file.source_projection.is_none() {
        file.source_projection = Some(Arc::new(
            forge_diff_view::source_projection::SourceDiffProjection::new(
                file.diff.clone(),
                file.old_syntax.clone(),
                file.new_syntax.clone(),
                Default::default(),
            ),
        ));
    }
    let projection = file
        .source_projection
        .as_mut()
        .expect("initialized source projection");

    let page = Arc::make_mut(projection).prepare(forge_diff_view::view::page_limits())?;
    let start =
        if file.rows.published_count > 0 || file.rows.pending.is_some() && file.commit.is_none() {
            page.start
        } else {
            0
        };
    project_rows(file, start)
}

pub(super) fn project_current(file: &mut RetainedFile) -> Result<()> {
    project_rows(file, 0)
}

/// Extend the published file for an ordinary page or rebuild it after a layout change.
fn project_rows(file: &mut RetainedFile, start: usize) -> Result<()> {
    use forge_diff_view::source_projection::SourceDiffElement;
    let revision = file.identity.head_commit.clone();
    let path = file.summary.path.clone();
    let projection = file
        .source_projection
        .as_ref()
        .context("source projection is missing")?;
    let prefix = match &file.commit {
        Some(commit) => format!("commit:{commit}:{}", source_prefix(&path)),
        None => source_prefix(&path),
    };
    let mut target = std::collections::BTreeMap::new();
    let changes = forge_diff_view::presentation::file_review::RawChangeIndex::new(&file.diff);
    let mut scopes = std::collections::HashMap::new();
    let (overlap, mut block) = projection.render_from(&prefix, start, |element, block| {
        if !block.metadata.gaps.is_empty() {
            // Keep the owner address internal. The empty row has no comment or viewed target.
            target.insert(
                TargetId(block.id.0.clone()),
                super::thread_projection::ReviewTarget::SourceGap {
                    path: path.clone(),
                    commit: file.commit.clone(),
                },
            );
            return Ok(());
        }
        if file.commit.is_none() {
            use forge_buffer::change::{ChangeScope, ChangeTarget};
            scopes.insert(
                block.id.clone(),
                ChangeScope {
                    file: path.clone(),
                    target: match &element {
                        SourceDiffElement::Hunk(group) => changes.group(&group.raw_ids),
                        SourceDiffElement::Row(row) => changes.row(row),
                        SourceDiffElement::Declaration(_) => {
                            let anchor = block
                                .metadata
                                .source_anchor
                                .as_ref()
                                .expect("declaration source bounds");
                            ChangeTarget::Group {
                                ranges: changes.within(anchor),
                            }
                        }
                    },
                },
            );
        }
        let action = match element {
            SourceDiffElement::Hunk(_) => None,
            SourceDiffElement::Row(display) => {
                if let Some(navigation) = &file.navigation {
                    navigation.attach(block, std::slice::from_ref(display));
                }
                file.commit
                    .is_none()
                    .then(|| inline_anchor(&revision, &path, display, file.remote_lines.as_deref()))
                    .flatten()
                    .map(|anchor| super::thread_projection::ReviewTarget::InlineComment { anchor })
            }
            SourceDiffElement::Declaration(signature) => Some(match &file.commit {
                Some(commit) => super::thread_projection::ReviewTarget::CommitSource {
                    commit: commit.clone(),
                    path: path.clone(),
                    declaration: Some(signature.identity.clone()),
                },
                None => super::thread_projection::ReviewTarget::SourceSection {
                    path: path.clone(),
                    identity: signature.identity.clone(),
                },
            }),
        };
        if let Some(action) = action {
            let id = TargetId(block.id.0.clone());
            if target.insert(id.clone(), action).is_some() {
                return Err(forge_buffer::ContractError(
                    "review source target identity collision",
                ));
            }
            block.metadata.target.push(TargetRange {
                id,
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: block.text.row_count(),
                        column: 0,
                    },
                },
            });
        }
        Ok(())
    })?;
    file.summary.more = projection.more();
    if file.summary.more && file.commit.is_none() {
        block.push(continuation_block(&path)?);
        target.insert(
            TargetId(format!("{}:more", section_prefix(&path))),
            super::thread_projection::ReviewTarget::FileMore { path },
        );
    }
    file.view_revision = file
        .view_revision
        .checked_add(1)
        .context("review source presentation revision exhausted")?;
    let anchors = block
        .iter()
        .filter_map(|block| block.metadata.source_anchor.clone());
    if start == 0 {
        if file.commit.is_none() {
            file.source_anchor = Arc::new(anchors.collect());
        }
        file.rows.prepare(block);
        file.target = Arc::new(target);
        file.changes = Arc::new(scopes);
    } else {
        Arc::make_mut(&mut file.source_anchor).extend(anchors);
        if let Some(rows) = file.rows.pending.as_mut() {
            let retained = rows
                .len()
                .checked_sub(1 + overlap)
                .context("missing detached continuation boundary")?;
            let rows = Arc::make_mut(rows);
            rows.truncate(retained);
            rows.extend(block);
        } else {
            let retained = file
                .rows
                .published_count
                .checked_sub(1 + overlap)
                .context("missing review continuation boundary")?;
            file.rows.prepare(block);
            file.rows.retained_prefix = retained;
        }
        let existing = Arc::make_mut(&mut file.target);
        let boundary = match &file.commit {
            Some(commit) => format!("commit:{commit}:more:{}", file.summary.path),
            None => format!("{}:more", section_prefix(&file.summary.path)),
        };
        existing.remove(&TargetId(boundary));
        existing.extend(target);
        Arc::make_mut(&mut file.changes).extend(scopes);
    }
    Ok(())
}

fn inline_anchor(
    revision: &str,
    path: &str,
    display: &forge_diff::DisplayRow,
    remote_lines: Option<&[Vec<usize>; 2]>,
) -> Option<crate::comments::CommentAnchor> {
    use crate::comments::CommentSide;
    use forge_diff::{DisplaySource, RowCoordinates};
    let (line, side) = match display.source {
        DisplaySource::Diff(RowCoordinates::Added { new_line }) => (new_line, CommentSide::Right),
        DisplaySource::Diff(RowCoordinates::Removed { old_line }) => (old_line, CommentSide::Left),
        DisplaySource::Diff(RowCoordinates::Context { .. })
        | DisplaySource::Context(_)
        | DisplaySource::Gap => return None,
    };
    if let Some([left, right]) = remote_lines {
        let valid = match side {
            CommentSide::Left => left,
            CommentSide::Right => right,
        };
        valid.binary_search(&line).ok()?;
    }
    Some(crate::comments::CommentAnchor {
        revision: revision.to_owned(),
        path: path.to_owned(),
        side,
        first_line: (line + 1) as u64,
        last_line: (line + 1) as u64,
    })
}
