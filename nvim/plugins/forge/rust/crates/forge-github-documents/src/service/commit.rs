use std::{collections::BTreeMap, ops::Range, path::PathBuf, sync::Arc, time::Instant};

use crate::error::{Context, Result, ReviewDocumentError, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock, Decoration, TextPosition, TextRange},
    document::BufferDocument,
    identity::{BlockId, DocumentId, TargetId},
    patch::BufferPatch,
    text::BufferText,
};
use forge_git::{
    revision::pinned,
    snapshot::{ChangeKind, PathState},
};

use super::{
    ReviewComparisonIdentity, ReviewService,
    file::{RetainedFile, ReviewDiffTiming, ReviewFileAnalysis, ReviewRows, analyze_file},
    thread_projection::ReviewTarget,
};

/// Patch and native timings for the first expansion of a local commit.
pub struct CommitDiffDelivery {
    /// Buffer changes for the expansion.
    pub patch: Option<forge_buffer::patch::BufferPatch>,
    /// Timing for a newly loaded commit.
    pub timing: Option<ReviewDiffTiming>,
}

#[derive(Clone)]
pub(crate) struct RetainedCommit {
    pub anchor: BlockId,
    file: Vec<CommitFile>,
}

#[derive(Clone)]
enum CommitFile {
    Source {
        status: String,
        file: Box<RetainedFile>,
    },
    Raw(ReviewRows),
}

impl CommitFile {
    fn raw(block: Vec<BufferBlock>) -> Self {
        let mut rows = ReviewRows::default();
        rows.prepare(block);
        Self::Raw(rows)
    }

    fn rows(&self) -> &ReviewRows {
        match self {
            Self::Source { file, .. } => &file.rows,
            Self::Raw(rows) => rows,
        }
    }

    fn rows_mut(&mut self) -> &mut ReviewRows {
        match self {
            Self::Source { file, .. } => &mut file.rows,
            Self::Raw(rows) => rows,
        }
    }

    fn target(&self) -> Option<&Arc<BTreeMap<TargetId, ReviewTarget>>> {
        match self {
            Self::Source { file, .. } => Some(&file.target),
            Self::Raw(_) => None,
        }
    }
}

impl RetainedCommit {
    /// Borrow targets from their individual commit file owners.
    pub(super) fn targets(&self) -> impl Iterator<Item = (&TargetId, &ReviewTarget)> {
        self.file
            .iter()
            .filter_map(CommitFile::target)
            .flat_map(|target| target.iter())
    }

    /// Capture source and raw file bodies independently for a complete document reflow.
    pub(super) fn capture_rows(
        &self,
        projection: Option<&BufferDocument>,
    ) -> Result<Vec<Vec<BufferBlock>>> {
        let mut start = projection
            .and_then(|document| document.block_index(&self.anchor))
            .map(|index| index + 1);
        self.file
            .iter()
            .map(|file| {
                let rows = file.rows().capture(projection, start)?;
                start = start.map(|index| index + file.rows().published_count);
                Ok(rows)
            })
            .collect()
    }

    /// Adopt the new layout or keep the captured rows with their file if the heading vanished.
    pub(super) fn adopt_reflow(
        &mut self,
        counts: Vec<usize>,
        detached: Option<Vec<Vec<BufferBlock>>>,
    ) {
        if let Some(detached) = detached {
            for (file, rows) in self.file.iter_mut().zip(detached) {
                file.rows_mut().detach(rows);
            }
        } else {
            for (file, count) in self.file.iter_mut().zip(counts) {
                file.rows_mut().publish(count);
            }
        }
    }

    /// Keep target actions from unchanged file projections in the document's action table.
    pub(super) fn update_targets(
        &self,
        previous: Option<&Self>,
        targets: &mut BTreeMap<TargetId, ReviewTarget>,
    ) {
        for (index, current) in self.file.iter().enumerate() {
            let Some(current) = current.target() else {
                continue;
            };
            if let Some(prior) = previous.and_then(|previous| previous.file[index].target()) {
                if Arc::ptr_eq(prior, current) {
                    continue;
                }
                for id in prior.keys() {
                    targets.remove(id);
                }
            }
            targets.extend(
                current
                    .iter()
                    .map(|(id, action)| (id.clone(), action.clone())),
            );
        }
    }
}

impl ReviewService {
    /// Expand a published commit from the checkout's local Git objects.
    pub async fn read_commit_diff(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        commit: String,
        anchor: BlockId,
    ) -> Result<CommitDiffDelivery> {
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let comparison = {
            let document = owner.document.lock().expect("review document poisoned");
            if document.commit_view.contains_key(&commit) {
                return Ok(CommitDiffDelivery {
                    patch: None,
                    timing: None,
                });
            }
            document.comparison().cloned()
        };
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review commit admission is full")?;
        let service = self.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        self.spawn(async move {
            let _admission = admission;
            let result = async {
                let mut timing = ReviewDiffTiming {
                    commit: Some(commit.clone()),
                    ..Default::default()
                };
                let started = Instant::now();
                let store = &service.repositories;
                let repository = store
                    .open(directory)
                    .await?
                    .context("Open a local checkout containing the selected commit")?;
                let changes =
                    pinned::commit_changes(store, Arc::clone(&repository), commit.clone()).await?;
                timing.source_us = started.elapsed().as_micros() as u64;
                let mut view = RetainedCommit {
                    anchor,
                    file: Vec::new(),
                };
                if let Some(parent) = changes.parent {
                    let identity = ReviewComparisonIdentity {
                        base_commit: parent.clone(),
                        head_commit: commit.clone(),
                    };
                    if changes.paths.is_empty() {
                        view.file.push(CommitFile::raw(vec![message_block(
                            &commit,
                            "No changed files",
                        )?]));
                    }
                    for record in changes.paths {
                        view.file.push(
                            service
                                .acquire_commit_file(
                                    &repository,
                                    &identity,
                                    record,
                                    owner.workspace.is_some(),
                                    &mut timing,
                                )
                                .await?,
                        );
                    }
                } else {
                    view.file.push(CommitFile::raw(vec![message_block(
                        &commit,
                        "Commit diff unavailable: root commit has no parent",
                    )?]));
                }
                let _projection = owner.section_projection.lock().await;
                let started = Instant::now();
                let options = {
                    let document = owner.document.lock().expect("review document poisoned");
                    if document.commit_view.contains_key(&commit) {
                        return Ok(CommitDiffDelivery {
                            patch: None,
                            timing: None,
                        });
                    }
                    document.diff_view.committed()
                };
                view = prepare_commit_view(
                    service
                        .analysis
                        .clone()
                        .context("review analysis unavailable")?,
                    view,
                    options,
                )
                .await?;
                let mut document = owner.document.lock().expect("review document poisoned");
                ensure!(
                    document.comparison() == comparison.as_ref(),
                    "PR comparison changed during commit projection"
                );
                let patch = publish_commit(&mut document, commit, view)?;
                timing.projection_us += started.elapsed().as_micros() as u64;
                Ok(CommitDiffDelivery {
                    patch,
                    timing: Some(timing),
                })
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver.await.context("review commit task ended")?
    }

    async fn acquire_commit_file(
        &self,
        repository: &Arc<forge_git::repository::RepositoryState>,
        identity: &ReviewComparisonIdentity,
        record: forge_git::snapshot::PathRecord,
        has_workspace: bool,
        timing: &mut ReviewDiffTiming,
    ) -> Result<CommitFile> {
        let store = &self.repositories;
        let PathState::Tracked {
            head,
            index,
            relocation,
        } = record.state
        else {
            crate::error::bail!("Commit comparison returned a non-committed path");
        };
        let old_path = relocation.map_or_else(|| record.path.clone(), |change| change.origin);
        let path = record.path.display_label();
        let navigation = std::str::from_utf8(record.path.raw())
            .ok()
            .filter(|_| has_workspace)
            .map(|path| {
                forge_diff_view::navigation::FileNavigation::from_paths(
                    path.to_owned(),
                    path.to_owned(),
                )
            });
        let commit = &identity.head_commit;
        let parent = &identity.base_commit;
        let status = match record.staged {
            ChangeKind::Added => "added",
            ChangeKind::Deleted => "removed",
            ChangeKind::Renamed => "renamed",
            ChangeKind::Copied => "copied",
            ChangeKind::TypeChanged => "changed",
            ChangeKind::Modified => "modified",
            ChangeKind::Unchanged | ChangeKind::Unmerged => {
                crate::error::bail!("Unexpected change kind in a commit comparison");
            }
        };
        let acquired = if head.mode == 0o160000 || index.mode == 0o160000 {
            Err(ReviewDocumentError::Invalid(
                "Submodule commit IDs".to_owned(),
            ))
        } else {
            let started = Instant::now();
            let [old, new] = pinned::blobs(
                store,
                Arc::clone(repository),
                parent.clone(),
                commit.clone(),
                old_path.clone(),
                record.path.clone(),
            )
            .await?;
            timing.source_us += started.elapsed().as_micros() as u64;
            let summary = ReviewFileAnalysis {
                path: path.clone(),
                base_commit: parent.clone(),
                head_commit: commit.clone(),
                merge_base: parent.clone(),
                old_blob: old.as_ref().map(|blob| blob.id.clone()),
                new_blob: new.as_ref().map(|blob| blob.id.clone()),
                syntax_diagnostic: None,
                more: false,
            };
            analyze_file(
                self.diff
                    .as_ref()
                    .context("review diff service is unavailable")?,
                self.syntax
                    .as_ref()
                    .context("review syntax service is unavailable")?,
                identity.clone(),
                summary,
                [
                    old.map_or_else(Vec::new, |blob| blob.bytes),
                    new.map_or_else(Vec::new, |blob| blob.bytes),
                ],
                Some(commit.clone()),
                navigation.clone(),
                timing,
            )
            .await
        };
        match acquired {
            Ok(mut file) => {
                render_commit_file(&mut file, status)?;
                Ok(CommitFile::Source {
                    status: status.into(),
                    file: Box::new(file),
                })
            }
            Err(failure) => {
                let started = Instant::now();
                let raw = pinned::patch(
                    store,
                    Arc::clone(repository),
                    parent.clone(),
                    commit.clone(),
                    old_path,
                    record.path,
                )
                .await?;
                timing.diff_us += started.elapsed().as_micros() as u64;
                let started = Instant::now();
                let mut fallback = vec![file_block(commit, &path, status)?];
                fallback.push(BufferBlock {
                    id: BlockId(format!("commit:{commit}:fallback:{path}")),
                    text: BufferText::from_rows(
                        format!("Unclassified source changes: {failure}").lines(),
                    )?,
                    metadata: BlockMetadata::default(),
                });
                fallback.extend(diff_blocks(commit, &path, &raw, navigation.as_ref())?);
                timing.projection_us += started.elapsed().as_micros() as u64;
                Ok(CommitFile::raw(fallback))
            }
        }
    }

    pub(super) async fn change_commit_source(
        &self,
        id: &DocumentId,
        commit: String,
        path: String,
        change: super::file::FileViewChange,
    ) -> Result<Option<forge_buffer::patch::BufferPatch>> {
        let owner = self.owner(id)?;
        let pool = self
            .analysis
            .clone()
            .context("review analysis service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review commit admission is full")?;
        let (sender, receiver) = tokio::sync::oneshot::channel();
        self.spawn(async move {
            let _admission = admission;
            let _projection = owner.section_projection.lock().await;
            let result = async {
                let mut view = owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .commit_view
                    .get(&commit)
                    .cloned()
                    .context("commit diff is no longer retained")?;
                let selected = view
                    .file
                    .iter_mut()
                    .find_map(|entry| match entry {
                        CommitFile::Source { file, status } if file.summary.path == path => {
                            Some((file, status))
                        }
                        _ => None,
                    })
                    .context("commit source is no longer retained")?;
                let (selected, status) = selected;
                let mut changed =
                    super::file::prepare_file_view(pool, (**selected).clone(), change).await?;
                render_commit_file(&mut changed, status)?;
                **selected = changed;
                let mut document = owner.document.lock().expect("review document poisoned");
                publish_commit(&mut document, commit, view)
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver.await.context("review commit source task ended")?
    }
}

pub(super) async fn prepare_commit_view(
    pool: Arc<forge_syntax::workers::AnalysisPool>,
    mut view: RetainedCommit,
    options: forge_diff_view::view::DiffViewOptions,
) -> Result<RetainedCommit> {
    for entry in &mut view.file {
        if let CommitFile::Source { file, status } = entry
            && file
                .source_projection
                .as_ref()
                .is_some_and(|projection| projection.options() != options)
        {
            **file = super::file::prepare_file_view(
                pool.clone(),
                (**file).clone(),
                super::file::FileViewChange::Options(options),
            )
            .await?;
            render_commit_file(file, status)?;
        }
    }
    Ok(view)
}

fn render_commit_file(file: &mut RetainedFile, status: &str) -> Result<()> {
    use forge_buffer::block::{ContentLayout, TargetRange};
    let commit = file
        .commit
        .as_ref()
        .context("commit source scope is missing")?;
    let mut rows = file
        .rows
        .take_pending()
        .context("commit file body was not prepared")?;
    for block in &mut rows {
        block.metadata.layout = Some(ContentLayout {
            indent: 6,
            marker: None,
            source_indent: 0,
        });
    }
    let retained = file.rows.retained_prefix;
    if retained == 0 {
        rows.insert(0, file_block(commit, &file.summary.path, status)?);
    }
    if file.summary.more {
        let id = format!("commit:{commit}:more:{}", file.summary.path);
        let target = TargetId(id.clone());
        Arc::make_mut(&mut file.target).insert(
            target.clone(),
            ReviewTarget::CommitSource {
                commit: commit.clone(),
                path: file.summary.path.clone(),
                declaration: None,
            },
        );
        rows.push(BufferBlock {
            id: BlockId(id),
            text: BufferText::from_rows(["Additional diff rows are available"])?,
            metadata: BlockMetadata {
                target: vec![TargetRange {
                    id: target,
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition { row: 1, column: 0 },
                    },
                }],
                ..Default::default()
            },
        });
    }
    file.rows.prepare(rows);
    file.rows.retained_prefix = retained;
    Ok(())
}

/// Replace only the commit ranges newly prepared for a diff option change.
pub(super) fn commit_patches(
    projection: &mut BufferDocument,
    view: &mut RetainedCommit,
) -> Result<Vec<BufferPatch>> {
    let mut patches = Vec::new();
    for (range, rows) in commit_splices(projection, view).into_iter().rev() {
        patches.extend(projection.splice(range, rows)?);
    }
    Ok(patches)
}

fn commit_splices(
    projection: &BufferDocument,
    view: &mut RetainedCommit,
) -> Vec<(Range<usize>, Vec<BufferBlock>)> {
    let Some(anchor) = projection.block_index(&view.anchor) else {
        return Vec::new();
    };
    let mut position = anchor + 1;
    let mut splices: Vec<(Range<usize>, Vec<BufferBlock>)> = Vec::new();
    for file in &mut view.file {
        let body = file.rows_mut();
        let end = position + body.published_count;
        if let Some(rows) = body.take_pending() {
            position += body.retained_prefix;
            body.publish(body.retained_prefix + rows.len());
            if let Some((range, retained)) = splices.last_mut()
                && range.end == position
            {
                range.end = end;
                retained.extend(rows);
            } else {
                splices.push((position..end, rows));
            }
        }
        position = end;
    }
    splices
}

fn publish_commit(
    document: &mut crate::review::ReviewDocument,
    commit: String,
    mut view: RetainedCommit,
) -> Result<Option<BufferPatch>> {
    let next = document
        .section_revision
        .checked_add(1)
        .context("review section revision exhausted")?;
    let projection = document
        .projection
        .as_mut()
        .context("review presentation disappeared")?;
    ensure!(
        projection.block_index(&view.anchor).is_some(),
        "commit presentation anchor disappeared"
    );
    let mut splices = commit_splices(projection, &mut view).into_iter();
    let change = splices.next();
    ensure!(
        splices.next().is_none(),
        "commit expansion prepared unrelated file ranges"
    );
    let patch = match change {
        Some((range, rows)) => projection.splice(range, rows)?,
        None => None,
    };
    view.update_targets(
        document.commit_view.get(&commit),
        &mut document.projection_target,
    );
    document.commit_view.insert(commit, view);
    document.section_revision = next;
    Ok(patch)
}

fn message_block(commit: &str, message: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(format!("commit:{commit}:message")),
        text: BufferText::from_rows([format!("  {message}")])?,
        metadata: BlockMetadata::default(),
    })
}

fn file_block(commit: &str, path: &str, status: &str) -> Result<BufferBlock> {
    let text = format!("  {status}: {path}");
    Ok(BufferBlock {
        id: BlockId(format!("commit:{commit}:file:{path}")),
        text: BufferText::from_rows([text.clone()])?,
        metadata: BlockMetadata {
            decoration: vec![Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column: 2 },
                    end: TextPosition {
                        row: 0,
                        column: text.len(),
                    },
                },
                capture: "ForgeStatusPath".into(),
                priority: 100,
            }],
            ..Default::default()
        },
    })
}

fn diff_blocks(
    commit: &str,
    path: &str,
    patch: &str,
    navigation: Option<&forge_diff_view::navigation::FileNavigation>,
) -> Result<Vec<BufferBlock>> {
    let normalized = patch.replace("\r\n", "\n").replace('\r', "\n");
    let prefix = format!("commit:{commit}:diff:{path}");
    // GitHub supplies only hunks. The parser needs file headers, but the presenter
    // takes the actual path from the commit record and consumes only the hunks.
    let source = format!("--- a/file\n+++ b/file\n{normalized}\n");
    let parsed = normalized
        .starts_with("@@")
        .then(|| forge_diff::patch::UnifiedPatch::parse(&source));
    let patch = match parsed {
        Some(Ok(patch)) => patch,
        _ => {
            return Ok(vec![BufferBlock {
                id: BlockId(prefix),
                text: BufferText::from_rows(normalized.lines())?,
                metadata: BlockMetadata {
                    layout: Some(forge_buffer::block::ContentLayout {
                        indent: 6,
                        marker: None,
                        source_indent: 0,
                    }),
                    ..Default::default()
                },
            }]);
        }
    };
    let presenter = forge_diff_view::presentation::DiffPresenter::new(
        forge_diff_view::presentation::PresentationOptions {
            layout: Some(forge_buffer::block::ContentLayout {
                indent: 6,
                marker: None,
                source_indent: 0,
            }),
            ..Default::default()
        },
    );
    let mut blocks = Vec::new();
    for (index, hunk) in patch.file[0].hunk.iter().enumerate() {
        let (group, rows) = forge_diff_view::presentation::patch_rows(hunk);
        blocks.push(presenter.hunk(BlockId(format!("{prefix}:hunk:{index}")), group.counts)?);
        for (batch, rows) in rows.chunks(128).enumerate() {
            let mut block = presenter.rows(
                BlockId(format!("{prefix}:hunk:{index}:rows:{batch}")),
                rows,
                &group,
                None,
                None,
            )?;
            if let Some(navigation) = navigation {
                navigation.attach(&mut block, rows);
            }
            blocks.push(block);
        }
    }
    Ok(blocks)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn commit_file_splices_leave_other_file_ranges_published() -> Result<()> {
        let row = |id: &str, text: &str| -> Result<BufferBlock> {
            Ok(BufferBlock {
                id: BlockId(id.into()),
                text: BufferText::from_rows([text])?,
                metadata: BlockMetadata::default(),
            })
        };
        let mut document =
            BufferDocument::new(DocumentId("review".into()), vec![row("commit", "commit")?])?;
        let mut view = RetainedCommit {
            anchor: BlockId("commit".into()),
            file: vec![
                CommitFile::raw(vec![row("first", "first")?]),
                CommitFile::raw(vec![row("unchanged", "unchanged")?]),
                CommitFile::raw(vec![row("last", "last")?]),
            ],
        };
        assert_eq!(commit_patches(&mut document, &mut view)?.len(), 1);
        view.file[0]
            .rows_mut()
            .prepare(vec![row("first", "updated")?, row("added", "added")?]);
        view.file[2]
            .rows_mut()
            .prepare(vec![row("last", "updated last")?]);
        assert_eq!(commit_patches(&mut document, &mut view)?.len(), 2);
        let rows = view.capture_rows(Some(&document))?;
        assert_eq!(
            rows[0]
                .iter()
                .map(|block| block.id.0.as_str())
                .collect::<Vec<_>>(),
            ["first", "added"]
        );
        assert_eq!(rows[1][0].text.row(0), Some("unchanged"));
        assert_eq!(rows[2][0].text.row(0), Some("updated last"));
        assert!(
            view.file
                .iter_mut()
                .all(|file| file.rows_mut().take_pending().is_none())
        );
        Ok(())
    }
}
