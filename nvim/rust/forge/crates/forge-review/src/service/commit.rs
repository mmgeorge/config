use std::{path::PathBuf, sync::Arc, time::Instant};

use anyhow::{Context, Result, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock, Decoration, TextPosition, TextRange},
    identity::{BlockId, DocumentId},
    text::BufferText,
};
use forge_git::{
    revision::pinned,
    snapshot::{ChangeKind, PathState},
};

use super::{
    ReviewComparisonIdentity, ReviewService,
    file::{ReviewDiffTiming, ReviewFileAnalysis, analyze_file},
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
    pub file: Vec<CommitFile>,
    pub block: Vec<BufferBlock>,
    pub target: std::collections::BTreeMap<
        forge_buffer::identity::TargetId,
        super::thread_projection::ReviewTarget,
    >,
    pub projected_blocks: usize,
}

#[derive(Clone)]
pub(crate) enum CommitFile {
    Source {
        status: String,
        file: Box<super::file::RetainedFile>,
    },
    Raw(Vec<BufferBlock>),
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
        let diff = self
            .diff
            .clone()
            .context("review diff service is unavailable")?;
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
                    block: Vec::new(),
                    target: Default::default(),
                    projected_blocks: 0,
                };
                if let Some(parent) = changes.parent {
                    let identity = ReviewComparisonIdentity {
                        base_commit: parent.clone(),
                        head_commit: commit.clone(),
                    };
                    if changes.paths.is_empty() {
                        view.file.push(CommitFile::Raw(vec![message_block(
                            &commit,
                            "No changed files",
                        )?]));
                    }
                    for record in changes.paths {
                        view.file.push(
                            service
                                .acquire_commit_file(&repository, &identity, record, &mut timing)
                                .await?,
                        );
                    }
                } else {
                    view.file.push(CommitFile::Raw(vec![message_block(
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
                view = prepare_commit_view(diff.analysis_pool(), view, options).await?;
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
        timing: &mut ReviewDiffTiming,
    ) -> Result<CommitFile> {
        let store = &self.repositories;
        let PathState::Tracked {
            head,
            index,
            relocation,
        } = record.state
        else {
            anyhow::bail!("Commit comparison returned a non-committed path");
        };
        let old_path = relocation.map_or_else(|| record.path.clone(), |change| change.origin);
        let path = record.path.display_label();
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
                anyhow::bail!("Unexpected change kind in a commit comparison");
            }
        };
        let acquired = if head.mode == 0o160000 || index.mode == 0o160000 {
            Err(anyhow::anyhow!("Submodule commit IDs"))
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
                timing,
            )
            .await
        };
        match acquired {
            Ok(file) => Ok(CommitFile::Source {
                status: status.into(),
                file: Box::new(file),
            }),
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
                fallback.extend(diff_blocks(commit, &path, &raw)?);
                timing.projection_us += started.elapsed().as_micros() as u64;
                Ok(CommitFile::Raw(fallback))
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
                        CommitFile::Source { file, .. } if file.summary.path == path => Some(file),
                        _ => None,
                    })
                    .context("commit source is no longer retained")?;
                **selected =
                    super::file::prepare_file_view(pool, (**selected).clone(), change).await?;
                render_commit(&mut view)?;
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
    pool: Arc<forge_diff::workers::AnalysisPool>,
    mut view: RetainedCommit,
    options: forge_diff::view::DiffViewOptions,
) -> Result<RetainedCommit> {
    for entry in &mut view.file {
        if let CommitFile::Source { file, .. } = entry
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
        }
    }
    render_commit(&mut view)?;
    Ok(view)
}

fn render_commit(view: &mut RetainedCommit) -> Result<()> {
    use forge_buffer::{
        block::{ContentLayout, TargetRange},
        identity::TargetId,
    };
    view.block.clear();
    view.target.clear();
    for entry in &view.file {
        match entry {
            CommitFile::Raw(block) => view.block.extend(block.iter().cloned()),
            CommitFile::Source { file, status } => {
                let commit = file
                    .commit
                    .as_ref()
                    .context("commit source scope is missing")?;
                view.block
                    .push(file_block(commit, &file.summary.path, status)?);
                view.block
                    .extend(file.block.iter().cloned().map(|mut block| {
                        block.metadata.layout = Some(ContentLayout {
                            indent: 6,
                            marker: None,
                            source_indent: 0,
                        });
                        block
                    }));
                view.target.extend(
                    file.target
                        .iter()
                        .map(|(id, target)| (id.clone(), target.clone())),
                );
                if file.summary.more {
                    let id = format!("commit:{commit}:more:{}", file.summary.path);
                    let target = TargetId(id.clone());
                    view.target.insert(
                        target.clone(),
                        super::thread_projection::ReviewTarget::CommitSource {
                            commit: commit.clone(),
                            path: file.summary.path.clone(),
                            declaration: None,
                        },
                    );
                    view.block.push(BufferBlock {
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
            }
        }
    }
    Ok(())
}

pub(super) fn commit_patch(
    projection: &mut forge_buffer::document::BufferDocument,
    view: &mut RetainedCommit,
    previous: usize,
) -> Result<Option<forge_buffer::patch::BufferPatch>> {
    view.projected_blocks = 0;
    let Some(anchor) = projection.block_index(&view.anchor) else {
        return Ok(None);
    };
    let patch = projection.splice(anchor + 1..anchor + 1 + previous, view.block.clone())?;
    view.projected_blocks = view.block.len();
    Ok(patch)
}

fn publish_commit(
    document: &mut crate::review::ReviewDocument,
    commit: String,
    mut view: RetainedCommit,
) -> Result<Option<forge_buffer::patch::BufferPatch>> {
    let next = document
        .section_revision
        .checked_add(1)
        .context("review section revision exhausted")?;
    let previous = document
        .commit_view
        .get(&commit)
        .map_or(0, |view| view.projected_blocks);
    let mut projection = document
        .projection
        .clone()
        .context("review presentation disappeared")?;
    ensure!(
        projection.block_index(&view.anchor).is_some(),
        "commit presentation anchor disappeared"
    );
    let patch = commit_patch(&mut projection, &mut view, previous)?;
    if let Some(previous) = document.commit_view.get(&commit) {
        for target in previous.target.keys() {
            document.projection_target.remove(target);
        }
    }
    document.projection_target.extend(
        view.target
            .iter()
            .map(|(id, target)| (id.clone(), target.clone())),
    );
    document.projection = Some(projection);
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

fn diff_blocks(commit: &str, path: &str, patch: &str) -> Result<Vec<BufferBlock>> {
    let normalized = patch.replace("\r\n", "\n").replace('\r', "\n");
    let prefix = format!("commit:{commit}:diff:{path}");
    let encoded_path = serde_json::to_string(path)?;
    let source = format!("--- {encoded_path}\n+++ {encoded_path}\n{normalized}\n");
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
    let presenter = forge_diff::presentation::DiffPresenter::new(
        forge_diff::presentation::PresentationOptions {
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
        let (group, rows) = forge_diff::presentation::patch_rows(hunk);
        blocks.push(presenter.hunk(
            BlockId(format!("{prefix}:hunk:{index}")),
            &group,
            forge_diff::presentation::HunkHeading::Saved(&hunk.header),
        )?);
        for (batch, rows) in rows.chunks(128).enumerate() {
            blocks.push(presenter.rows(
                BlockId(format!("{prefix}:hunk:{index}:rows:{batch}")),
                rows,
                &group,
                None,
                None,
            )?);
        }
    }
    Ok(blocks)
}
