use crate::error::{Result, ensure};
use crate::{BodyState, StatusSection, protocol::*};
use forge_buffer::{
    admission::DocumentAdmission,
    block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange},
    document::BufferDocument,
    identity::{BlockId, DocumentId, DocumentRevision, InputSequence, TargetId, ViewId},
    text::BufferText,
};
use forge_diff::{RawHunkId, cache::AnalysisHandle};
use forge_git::{
    repository::{RepositorySnapshot, RepositoryState},
    snapshot::{ChangeKind, HeadState, LineStats, PathRecord, PathState, WorktreeStamp},
};
use forge_syntax::syntax::HighlightedSource;
use std::collections::HashMap;
use std::sync::{Arc, atomic::AtomicBool};

pub struct StatusDocument {
    pub(crate) id: DocumentId,
    pub(crate) revision: DocumentRevision,
    pub(crate) diff_view: forge_diff_view::view::DiffViewState,
    pub(crate) repository: Arc<RepositoryState>,
    pub(crate) displayed_head: HeadState,
    pub(crate) file: HashMap<TargetId, FileTarget>,
    pub(crate) order: Vec<TargetId>,
    pub(crate) hunk: HashMap<TargetId, HunkTarget>,
    pub(crate) ignored: crate::ignored::IgnoredPathSet,
    pub(crate) input: HashMap<ViewId, InputSequence>,
    pub(crate) sequence: u64,
    pub(crate) context: Option<crate::context::StatusContext>,
    pub(crate) comparison: Option<forge_git::revision::comparison::ComparisonRequest>,
    pub(crate) comparison_label: Option<String>,
    pub(crate) comparison_checkout: Option<String>,
    /// Stash layer associated with an immutable comparison document.
    pub stash: Option<(forge_git::stash::StashTarget, forge_git::stash::StashSide)>,
    pub(crate) local_path: Option<forge_git::RepositoryPath>,
    pub(crate) _admission: DocumentAdmission,
    pub(crate) watch: Option<crate::watcher::Subscription>,
    pub(crate) history: std::collections::VecDeque<crate::selection::SelectionVersion>,
    pub(crate) pending: Vec<u64>,
}

#[derive(Clone)]
pub(crate) struct HunkTarget {
    pub(crate) file: TargetId,
    pub(crate) raw: Vec<RawHunkId>,
    pub(crate) declaration: Option<String>,
}

#[derive(Clone)]
pub(crate) struct DisplayGroupTarget {
    pub(crate) header: BlockId,
    pub(crate) target: TargetId,
}

pub(crate) struct BlockSource {
    pub(crate) start: Option<forge_syntax::source::SourceCoordinate>,
    pub(crate) removals: Vec<(usize, forge_syntax::source::SourceCoordinate)>,
}

pub(crate) struct FileTarget {
    pub(crate) id: u64,
    pub(crate) generation: u64,
    pub(crate) body: Option<BufferDocument>,
    pub(crate) diagnostic_rendered: bool,
    pub(crate) record: PathRecord,
    pub(crate) stamp: WorktreeStamp,
    pub(crate) origin_stamp: Option<WorktreeStamp>,
    pub(crate) source_statistics: Option<LineStats>,
    /// Exact counts for filter preflight, without changing the published file record.
    pub(crate) filter_counts: Option<(u64, u64)>,
    /// Retain a counted worktree source until a whole-file stage confirms its blob.
    pub worktree_count: Option<forge_git::snapshot::WorktreeLineCount>,
    pub(crate) section: StatusSection,
    pub(crate) hunk: Arc<HashMap<RawHunkId, TargetId>>,
    /// Entries this file owns in the document's action target index.
    pub(crate) published_targets: Vec<TargetId>,
    pub(crate) group: HashMap<usize, DisplayGroupTarget>,
    pub(crate) source_row: HashMap<BlockId, BlockSource>,
    /// Owning display heading for changed lines and omitted context.
    pub(crate) row_group: Arc<HashMap<BlockId, TargetId>>,
    /// Canonical changed rows in the published body.
    pub(crate) changed_row: Arc<HashMap<BlockId, forge_diff_view::layout::EditTarget>>,
    pub(crate) source_state: SourceLoadState,
    pub source_view: Option<forge_diff_view::source_diff::SourceDiffView>,
    pub(crate) old_syntax: Option<HighlightedSource>,
    pub(crate) new_syntax: Option<HighlightedSource>,
    pub(crate) index_preview: Option<Arc<crate::mutation::IndexPreview>>,
    pub(crate) review: Option<Arc<crate::review::ReviewFile>>,
    pub(crate) context_requested: bool,
}

pub(crate) enum SourceLoadState {
    Deferred,
    Loading(Arc<AtomicBool>),
    Loaded {
        analysis: AnalysisHandle,
        complete: bool,
    },
    Unavailable(String),
    Summary(String),
    Failed(String),
}

impl SourceLoadState {
    pub(crate) fn state(&self) -> BodyState {
        match self {
            Self::Deferred => BodyState::Deferred,
            Self::Loading(_) => BodyState::Loading,
            Self::Loaded {
                complete: false, ..
            } => BodyState::Partial,
            Self::Loaded { complete: true, .. } | Self::Summary(_) => BodyState::Ready,
            Self::Unavailable(diagnostic) => BodyState::Unavailable(diagnostic.clone()),
            Self::Failed(diagnostic) => BodyState::Failed(diagnostic.clone()),
        }
    }

    pub(crate) fn analysis(&self) -> Option<&AnalysisHandle> {
        match self {
            Self::Loaded { analysis, .. } => Some(analysis),
            _ => None,
        }
    }

    pub(crate) fn loading(&self) -> Option<&Arc<AtomicBool>> {
        match self {
            Self::Loading(active) => Some(active),
            _ => None,
        }
    }

    pub(crate) fn loaded(analysis: AnalysisHandle) -> Self {
        Self::Loaded {
            analysis,
            complete: false,
        }
    }
}

impl FileTarget {
    /// Select the captured Git endpoints independently of the displayed review section.
    pub(crate) fn comparison_source(&self) -> (&PathRecord, StatusSection) {
        if let Some(review) = &self.review
            && self.index_preview.is_none()
        {
            return (review.worktree_source(), StatusSection::Unstaged);
        }
        (&self.record, self.section)
    }

    /// Format a deferred heading and retain exact counts for subsequent file filters.
    pub(crate) fn header_count(&mut self, statistics: LineStats) -> FileCount {
        use forge_diff_view::file_header::{FileSummary, line_count_suffix};
        let suffix = match statistics {
            LineStats::Exact { added, deleted } => {
                self.filter_counts = Some((added, deleted));
                Some(line_count_suffix(added, deleted).into())
            }
            LineStats::Unknown => None,
            LineStats::Lfs => Some(FileSummary::Lfs.chunks()),
        };
        FileCount {
            target: CountTarget {
                id: self.id,
                generation: self.generation,
            },
            stats: statistics,
            suffix,
        }
    }

    pub(crate) fn retain_statistics(&mut self, statistics: LineStats) {
        self.source_statistics = Some(statistics);
        if self.section == StatusSection::Staged {
            self.record.staged_stats = statistics;
        } else {
            self.record.unstaged_stats = statistics;
        }
    }

    pub(crate) fn body_mut(&mut self) -> Result<&mut BufferDocument> {
        match &mut self.body {
            Some(body) => Ok(body),
            slot @ None => Ok(slot.insert(BufferDocument::new(
                DocumentId(format!("body:{}:{}", self.id, self.generation)),
                Vec::new(),
            )?)),
        }
    }

    pub(crate) fn semantic(&self) -> StatusFile {
        StatusFile::from_record(self.id, self.generation, self.section, &self.record)
    }
}

impl StatusFile {
    /// Build a wire heading from the current file or a captured before-image.
    pub(crate) fn from_record(
        id: u64,
        generation: u64,
        section: StatusSection,
        record: &PathRecord,
    ) -> Self {
        let untracked = matches!(record.state, PathState::Untracked);
        let kind = if untracked {
            ChangeKind::Added
        } else if section == StatusSection::Staged {
            record.staged
        } else {
            record.unstaged
        };
        use forge_diff_view::file_header::FileChange;
        let change = match kind {
            ChangeKind::Added => FileChange::Added,
            ChangeKind::Deleted => FileChange::Deleted,
            ChangeKind::Renamed => FileChange::Renamed,
            ChangeKind::Copied => FileChange::Copied,
            ChangeKind::Unmerged => FileChange::Conflicted,
            _ => FileChange::Modified,
        };
        let stats = if section == StatusSection::Staged {
            record.staged_stats
        } else {
            record.unstaged_stats
        };
        let origin = match &record.state {
            PathState::Tracked {
                relocation: Some(relocation),
                ..
            } => Some(relocation.origin.display_label().replace(['\n', '\r'], " ")),
            _ => None,
        };
        let path = record.path.display_label().replace(['\n', '\r'], " ");
        use forge_diff_view::file_header::FileSummary;
        let summary = match stats {
            LineStats::Exact { added, deleted } => FileSummary::Lines { added, deleted },
            LineStats::Lfs => FileSummary::Lfs,
            _ if untracked => FileSummary::New,
            _ => FileSummary::None,
        };
        StatusFile {
            header: change.header(&path, summary),
            id,
            section,
            change: change.name(),
            path,
            origin,
            untracked,
            stats,
            generation,
        }
    }
}

impl StatusDocument {
    /// Gather both sides of each affected path, scanning the ordered inventory for dense selections.
    pub(crate) fn affected_targets<P>(&self, paths: &std::collections::HashSet<P>) -> Vec<TargetId>
    where
        P: std::borrow::Borrow<forge_git::RepositoryPath> + Eq + std::hash::Hash,
    {
        if paths.len() >= self.order.len().div_ceil(8) {
            return self
                .order
                .iter()
                .filter(|id| paths.contains(&self.file[*id].record.path))
                .cloned()
                .collect();
        }
        paths
            .iter()
            .flat_map(|path| self.path_targets(path.borrow()))
            .collect()
    }

    /// Locate a displayed path on both sides without enumerating unrelated files.
    pub(crate) fn path_targets(&self, path: &forge_git::RepositoryPath) -> Vec<TargetId> {
        let mut result = Vec::new();
        for section in [
            StatusSection::Unstaged,
            StatusSection::Staged,
            StatusSection::Conflicted,
            StatusSection::Ignored,
        ] {
            if let Ok(index) = self.path_position(section, path) {
                result.push(self.order[index].clone());
            }
        }
        result
    }

    pub(crate) fn path_position(
        &self,
        section: StatusSection,
        path: &forge_git::RepositoryPath,
    ) -> Result<usize, usize> {
        self.order.binary_search_by(|id| {
            let file = &self.file[id];
            section_rank(file.section)
                .cmp(&section_rank(section))
                .then_with(|| file.record.path.raw().cmp(path.raw()))
        })
    }

    pub(crate) fn section_start(&self, section: StatusSection) -> usize {
        self.order
            .partition_point(|id| section_rank(self.file[id].section) < section_rank(section))
    }

    pub(crate) fn section_files(&self, section: StatusSection) -> impl Iterator<Item = &TargetId> {
        self.order[self.section_start(section)..]
            .iter()
            .take_while(move |id| section_rank(self.file[*id].section) == section_rank(section))
            .filter(move |id| {
                self.file[*id].section == section || section == StatusSection::Unstaged
            })
    }
    pub(crate) fn new(
        id: DocumentId,
        repository: Arc<RepositoryState>,
        snapshot: &RepositorySnapshot,
        admission: DocumentAdmission,
        context: crate::context::StatusContext,
        ignored: crate::ignored::IgnoredPathSet,
    ) -> Result<Self> {
        Self::create(
            id,
            repository,
            snapshot.head.clone(),
            &snapshot.path,
            admission,
            Some(context),
            ignored,
            None,
            None,
            None,
        )
    }

    pub(crate) fn comparison(
        id: DocumentId,
        repository: Arc<RepositoryState>,
        snapshot: &forge_git::revision::comparison::ComparisonSnapshot,
        request: forge_git::revision::comparison::ComparisonRequest,
        admission: DocumentAdmission,
        title: String,
    ) -> Result<Self> {
        let mut document = Self::create(
            id,
            repository,
            HeadState::Detached {
                target: snapshot.commit,
            },
            &snapshot.path,
            admission,
            None,
            Default::default(),
            Some(request),
            Some(title),
            None,
        )?;
        document.comparison_checkout.clone_from(&snapshot.checkout);
        Ok(document)
    }

    pub(crate) fn local(
        id: DocumentId,
        repository: Arc<RepositoryState>,
        snapshot: &RepositorySnapshot,
        path: forge_git::RepositoryPath,
        admission: DocumentAdmission,
        ignored: crate::ignored::IgnoredPathSet,
    ) -> Result<Self> {
        let scoped_paths: Vec<_> = snapshot
            .path
            .iter()
            .filter(|snapshot| snapshot.change.affects(&path))
            .cloned()
            .collect();
        Self::create(
            id,
            repository,
            snapshot.head.clone(),
            &scoped_paths,
            admission,
            None,
            ignored,
            None,
            None,
            Some(path),
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn create(
        id: DocumentId,
        repository: Arc<RepositoryState>,
        displayed_head: HeadState,
        path_snapshots: &[forge_git::snapshot::PathSnapshot],
        admission: DocumentAdmission,
        context: Option<crate::context::StatusContext>,
        ignored: crate::ignored::IgnoredPathSet,
        comparison: Option<forge_git::revision::comparison::ComparisonRequest>,
        comparison_label: Option<String>,
        local_path: Option<forge_git::RepositoryPath>,
    ) -> Result<Self> {
        let mut sequence = 0;
        let (order, file) = inventory(path_snapshots, &ignored, [].into_iter(), &mut sequence)?;
        Ok(Self {
            id,
            revision: DocumentRevision(0),
            diff_view: forge_diff_view::view::DiffViewState::default(),
            repository,
            displayed_head,
            file,
            order,
            hunk: HashMap::new(),
            ignored,
            input: HashMap::new(),
            sequence,
            context,
            comparison,
            comparison_label,
            comparison_checkout: None,
            stash: None,
            local_path,
            _admission: admission,
            watch: None,
            history: Default::default(),
            pending: Vec::new(),
        })
    }

    /// Capture revision and pending operations without projecting any file rows.
    pub(crate) fn empty_delta(&self) -> StatusDelta {
        StatusDelta {
            document: self.id.clone(),
            base: self.revision,
            next: self.revision,
            removed: Vec::new(),
            moved: Vec::new(),
            file: Vec::new(),
            section_edit: Vec::new(),
            pending: self.pending.clone(),
            context: None,
            head: None,
            diff_view: None,
        }
    }

    /// Enable paged counts for the main Status and base-to-index review documents.
    pub(crate) fn cursor_counts(&self) -> bool {
        self.local_path.is_none()
            && self
                .comparison
                .as_ref()
                .is_none_or(|request| request.worktree)
    }

    pub fn snapshot(&self) -> StatusSnapshot {
        let view = if let Some(comparison) = &self.comparison {
            StatusView::Comparison {
                title: self
                    .comparison_label
                    .clone()
                    .unwrap_or_else(|| comparison.reference.clone()),
                path: comparison.path.as_ref().map(|path| path.display_label()),
                worktree: comparison.worktree,
            }
        } else if let Some(path) = &self.local_path {
            StatusView::Local {
                path: path.display_label(),
            }
        } else {
            StatusView::Status
        };
        let head = self.status_head();
        let mut section: Vec<StatusSectionRecord> = Vec::new();
        let mut current: Option<StatusSectionRecord> = None;
        let file: Vec<_> = self
            .order
            .iter()
            .map(|target| self.file[target].semantic())
            .collect();
        for entry in &file {
            let kind = if entry.section == StatusSection::Untracked {
                StatusSection::Unstaged
            } else {
                entry.section
            };
            if current
                .as_ref()
                .is_some_and(|previous| previous.kind != kind)
            {
                section.extend(current.take());
            }
            current
                .get_or_insert_with(|| StatusSectionRecord {
                    kind,
                    file: Vec::new(),
                })
                .file
                .push(entry.id);
        }
        section.extend(current);
        StatusSnapshot {
            cursor_counts: self.cursor_counts(),
            document: self.id.clone(),
            revision: self.revision,
            view,
            diff_view: self.diff_view.committed(),
            head,
            context: self.context.clone(),
            section,
            file,
            pending: self.pending.clone(),
        }
    }

    pub(crate) fn status_head(&self) -> StatusHead {
        match &self.displayed_head {
            HeadState::Unborn { reference } => StatusHead {
                checkout: None,
                state: "unborn",
                reference: Some(String::from_utf8_lossy(reference).into()),
                object: None,
            },
            HeadState::Attached { reference, target } => StatusHead {
                checkout: None,
                state: "attached",
                reference: Some(String::from_utf8_lossy(reference).into()),
                object: Some(target.to_string()),
            },
            HeadState::Detached { target } => StatusHead {
                checkout: self.comparison_checkout.clone(),
                state: "detached",
                reference: None,
                object: Some(target.to_string()),
            },
        }
    }

    pub(crate) fn next_id(&mut self, kind: &str) -> Result<String> {
        self.sequence = next_handle(self.sequence)?;
        Ok(format!("{kind}:{}", self.sequence))
    }
}

fn next_handle(previous: u64) -> Result<u64> {
    ensure!(
        previous < forge_buffer::MAX_COUNTER,
        "status identity exhausted"
    );
    Ok(previous + 1)
}

pub(crate) fn section_rank(section: StatusSection) -> u8 {
    match section {
        StatusSection::Unstaged | StatusSection::Untracked => 0,
        StatusSection::Staged => 1,
        StatusSection::Conflicted => 2,
        StatusSection::Ignored => 3,
    }
}

pub(crate) fn inventory<'a>(
    path_snapshots: &[forge_git::snapshot::PathSnapshot],
    ignored: &crate::ignored::IgnoredPathSet,
    previous: impl Iterator<Item = &'a FileTarget>,
    sequence: &mut u64,
) -> Result<(Vec<TargetId>, HashMap<TargetId, FileTarget>)> {
    let previous: HashMap<_, _> = previous
        .map(|file| {
            (
                (file.section, &file.record.path),
                (file.id, file.generation),
            )
        })
        .collect();
    let mut file = HashMap::new();
    let mut order = Vec::new();
    for section in [
        StatusSection::Unstaged,
        StatusSection::Staged,
        StatusSection::Conflicted,
        StatusSection::Ignored,
    ] {
        let mut selected: Vec<_> = path_snapshots
            .iter()
            .filter(|path| {
                let hidden = ignored.contains(&path.change.path);
                match section {
                    StatusSection::Unstaged => {
                        !hidden
                            && (belongs(&path.change, section)
                                || belongs(&path.change, StatusSection::Untracked))
                    }
                    StatusSection::Ignored => {
                        hidden
                            && (belongs(&path.change, StatusSection::Unstaged)
                                || belongs(&path.change, StatusSection::Untracked))
                    }
                    _ => belongs(&path.change, section),
                }
            })
            .collect();
        selected
            .sort_unstable_by(|left, right| left.change.path.raw().cmp(right.change.path.raw()));
        for path_snapshot in selected {
            let record = &path_snapshot.change;
            let section = if section == StatusSection::Unstaged
                && matches!(record.state, PathState::Untracked)
            {
                StatusSection::Untracked
            } else {
                section
            };
            let (id, generation) = match previous.get(&(section, &record.path)) {
                Some(previous) => *previous,
                None => {
                    *sequence = next_handle(*sequence)?;
                    (*sequence, 1)
                }
            };
            let target = file_target(id);
            order.push(target.clone());
            file.insert(
                target,
                FileTarget {
                    id,
                    generation,
                    body: None,
                    record: record.clone(),
                    stamp: path_snapshot.worktree.clone(),
                    origin_stamp: path_snapshot.origin.clone(),
                    source_statistics: None,
                    filter_counts: None,
                    worktree_count: path_snapshot.worktree_count,
                    published_targets: Vec::new(),
                    diagnostic_rendered: false,
                    source_row: HashMap::new(),
                    changed_row: Arc::default(),
                    row_group: Arc::default(),
                    source_state: SourceLoadState::Deferred,
                    source_view: None,
                    hunk: Arc::default(),
                    group: HashMap::new(),
                    section,
                    old_syntax: None,
                    new_syntax: None,
                    index_preview: None,
                    review: None,
                    context_requested: false,
                },
            );
        }
    }
    Ok((order, file))
}

fn belongs(record: &PathRecord, section: StatusSection) -> bool {
    match section {
        StatusSection::Staged => {
            matches!(record.state, PathState::Tracked { .. })
                && record.staged != ChangeKind::Unchanged
        }
        StatusSection::Unstaged => {
            matches!(record.state, PathState::Tracked { .. })
                && record.unstaged != ChangeKind::Unchanged
        }
        StatusSection::Untracked => matches!(record.state, PathState::Untracked),
        StatusSection::Conflicted => matches!(record.state, PathState::Conflict { .. }),
        StatusSection::Ignored => false,
    }
}

pub(crate) fn label(
    id: BlockId,
    text: &str,
    capture: &str,
    target: Option<TargetId>,
) -> Result<BufferBlock> {
    let range = TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: 0,
            column: text.len(),
        },
    };
    let mut metadata = BlockMetadata::default();
    metadata.decoration.push(Decoration {
        range: range.clone(),
        capture: capture.into(),
        priority: 100,
    });
    if let Some(id) = target {
        metadata.target.push(TargetRange { id, range });
    }
    Ok(BufferBlock {
        id,
        text: BufferText::from_rows([text])?,
        metadata,
    })
}
