use std::{
    collections::{HashMap, HashSet, VecDeque},
    sync::Arc,
};

use forge_diff::{
    edit::{AppliedEdit, EditSelection},
    source::DocumentPair,
};
use forge_git::{
    RepositoryPath,
    content::{ContentSource, WorktreeConversion},
    snapshot::{ChangeKind, LineStats, ObjectState, PathRecord, PathSnapshot, PathState},
    store::RepositoryStore,
    writer::{TargetOutcome, WriteTargetState},
};
use forge_syntax::source::{Representation, SourceCoordinate, SourceSide, SourceVersion};

use crate::{
    StatusSection,
    document::FileTarget,
    error::{Context, Result, ensure},
};

use super::{MutationTarget, PendingMutation, WorktreeMutations, write_action};

#[derive(Clone)]
enum IndexSource {
    Captured(SourceVersion),
    Worktree,
    Head,
}

#[derive(Clone)]
/// Describe a staged or intermediate source before it exists as a Git object.
pub(crate) struct IndexPreview {
    original: PathSnapshot,
    index: IndexSource,
    mode: u32,
    worktree: Option<SourceVersion>,
    head: Option<SourceVersion>,
}

impl IndexPreview {
    /// Preview a partial review as if the intermediate source were the index.
    pub(crate) fn review(
        mut original: PathSnapshot,
        source: DocumentPair<forge_syntax::source::SourceVersion>,
        cursor: SourceVersion,
    ) -> Self {
        let (base, index) = object_state(&original.change);
        let mode = if index.mode == 0 {
            base.mode
        } else {
            index.mode
        };
        // Feed the captured endpoint to the upper side of the virtual index.
        original.change.worktree_mode = (index.mode != 0).then_some(index.mode);
        Self {
            original,
            index: IndexSource::Captured(cursor),
            mode,
            worktree: Some(source.new_side().clone()),
            head: Some(source.old().clone()),
        }
    }

    /// Translate an intermediate-side row to an actual base or captured index row.
    pub(crate) fn review_line(
        &self,
        section: StatusSection,
        coordinate: SourceCoordinate,
    ) -> Option<usize> {
        let IndexSource::Captured(intermediate) = &self.index else {
            return None;
        };
        let endpoint = match (section, coordinate.side) {
            (StatusSection::Staged, SourceSide::New) => self.worktree.as_ref()?,
            (StatusSection::Unstaged, SourceSide::Old) => self.head.as_ref()?,
            _ => return Some(coordinate.line),
        };
        let line = u64::try_from(coordinate.line).ok()?.checked_add(1)?;
        let [first, _] =
            forge_diff::line_mapping::LineMapping::new(intermediate.text(), endpoint.text())
                .translate([line, line])?;
        usize::try_from(first - 1).ok()
    }

    /// Get the source pair when both endpoints of a predicted section are in memory.
    pub(crate) fn captured_sources(
        &self,
        section: StatusSection,
    ) -> Option<DocumentPair<forge_syntax::source::SourceVersion>> {
        let index = match &self.index {
            IndexSource::Captured(source) => source.clone(),
            IndexSource::Head => self.head.clone()?,
            IndexSource::Worktree => self.worktree.clone()?,
        };
        if section == StatusSection::Staged {
            Some(DocumentPair::Both(self.head.clone()?, index))
        } else {
            Some(DocumentPair::Both(index, self.worktree.clone()?))
        }
    }

    /// Build the path snapshot implied by this intermediate index.
    pub(crate) fn record(&self, hash: gix::hash::Kind) -> Result<PathSnapshot> {
        let mut path_snapshot = self.original.clone();
        let (mut head, mut index) = object_state(&path_snapshot.change);
        if head.mode == 0 {
            head.object = gix::ObjectId::null(hash);
        }
        index.mode = self.mode;
        index.object = match &self.index {
            _ if self.mode == 0 => gix::ObjectId::null(hash),
            IndexSource::Captured(source) => {
                gix::objs::compute_hash(hash, gix::objs::Kind::Blob, source.bytes())?
            }
            IndexSource::Head => head.object,
            IndexSource::Worktree => match &self.worktree {
                Some(source) => {
                    gix::objs::compute_hash(hash, gix::objs::Kind::Blob, source.bytes())?
                }
                None => gix::ObjectId::null(hash),
            },
        };
        path_snapshot.change.staged =
            if index == head && !matches!(self.index, IndexSource::Worktree) {
                ChangeKind::Unchanged
            } else if head.mode == 0 {
                ChangeKind::Added
            } else if index.mode == 0 {
                ChangeKind::Deleted
            } else {
                ChangeKind::Modified
            };
        path_snapshot.change.unstaged = if matches!(self.index, IndexSource::Worktree)
            || self
                .captured_sources(StatusSection::Unstaged)
                .is_some_and(|source| source.old().identity() == source.new_side().identity())
        {
            ChangeKind::Unchanged
        } else if path_snapshot
            .change
            .worktree_mode
            .is_none_or(|mode| mode == 0)
        {
            ChangeKind::Deleted
        } else if index.mode == 0 {
            ChangeKind::Added
        } else {
            ChangeKind::Modified
        };
        if index.mode == 0 && head.mode == 0 {
            path_snapshot.change.staged = ChangeKind::Unchanged;
            path_snapshot.change.state = PathState::Untracked;
        } else {
            let relocation = match &path_snapshot.change.state {
                PathState::Tracked { relocation, .. } => relocation.clone(),
                _ => None,
            };
            path_snapshot.change.state = PathState::Tracked {
                head,
                index,
                relocation,
            };
        }
        match self.index {
            IndexSource::Worktree => {
                path_snapshot.change.staged_stats =
                    if self.original.change.staged == ChangeKind::Unchanged {
                        self.original.change.unstaged_stats
                    } else {
                        LineStats::Unknown
                    };
            }
            IndexSource::Head => {
                path_snapshot.change.unstaged_stats = self.original.change.staged_stats;
            }
            IndexSource::Captured(_) => {
                path_snapshot.change.staged_stats = LineStats::Unknown;
                path_snapshot.change.unstaged_stats = LineStats::Unknown;
            }
        }
        Ok(path_snapshot)
    }

    /// Carry a verified worktree count into an equivalent staged preview.
    pub(super) fn reuse_stage_count(&self, file: &FileTarget, path_snapshot: &mut PathSnapshot) {
        let Some(count) = file.worktree_count else {
            return;
        };
        if !matches!(self.index, IndexSource::Worktree)
            || self.original.change.staged != ChangeKind::Unchanged
            || file.stamp != path_snapshot.worktree
        {
            return;
        }
        let (head, _) = object_state(&self.original.change);
        let (previous_head, previous_index) = object_state(&file.record);
        let base = if file.section == StatusSection::Staged {
            previous_head
        } else {
            previous_index
        };
        if base == head || (base.mode == 0 && head.mode == 0) {
            path_snapshot.change.staged_stats = count.statistics;
            path_snapshot.worktree_count = Some(count);
        }
    }

    /// Load the source pair for a section of this intermediate index.
    pub(crate) async fn sources(
        &self,
        store: &RepositoryStore,
        repository: &Arc<forge_git::repository::RepositoryState>,
        section: StatusSection,
    ) -> Result<DocumentPair<SourceVersion>> {
        let index = match &self.index {
            IndexSource::Captured(source) => source.clone(),
            IndexSource::Head => self.head_source(store, repository).await?,
            IndexSource::Worktree => self.worktree_source(store, repository).await?,
        };
        if section == StatusSection::Staged {
            let head = self.head_source(store, repository).await?;
            Ok(DocumentPair::Both(head, index))
        } else {
            let worktree = self.worktree_source(store, repository).await?;
            Ok(DocumentPair::Both(index, worktree))
        }
    }

    async fn head_source(
        &self,
        store: &RepositoryStore,
        repository: &Arc<forge_git::repository::RepositoryState>,
    ) -> Result<SourceVersion> {
        if let Some(source) = &self.head {
            return Ok(source.clone());
        }
        let head = match &self.original.change.state {
            PathState::Tracked { head, .. } if head.mode != 0 && !head.object.is_null() => {
                Some(ContentSource::Object(head.object))
            }
            _ => None,
        };
        Ok(forge_git::content::acquire_source(store, repository, head).await?)
    }

    async fn worktree_source(
        &self,
        store: &RepositoryStore,
        repository: &Arc<forge_git::repository::RepositoryState>,
    ) -> Result<SourceVersion> {
        if let Some(source) = &self.worktree {
            return Ok(source.clone());
        }
        Ok(forge_git::content::acquire_source(
            store,
            repository,
            Some(ContentSource::Worktree {
                path: self.original.change.path.clone(),
                conversion: WorktreeConversion::GitCanonical,
            }),
        )
        .await?)
    }
}

/// Confirmed sources, predicted index entries, and edit transitions for one worktree.
#[derive(Clone, Default)]
pub(super) struct WorktreeIndex {
    /// Current path snapshots confirmed by Git.
    pub(super) confirmed: HashMap<RepositoryPath, PathSnapshot>,
    /// Captured bytes of confirmed index entries.
    pub(super) confirmed_source: HashMap<RepositoryPath, SourceVersion>,
    /// Captured bytes of the HEAD entries.
    pub(super) head_source: HashMap<RepositoryPath, SourceVersion>,
    /// Captured bytes of the worktree entries.
    pub(super) worktree_source: HashMap<RepositoryPath, SourceVersion>,
    /// Index entries visible before the pending writes settle.
    pub(super) index_previews: HashMap<RepositoryPath, Arc<IndexPreview>>,
    /// Recent applied edits for rebasing queued selections.
    pub(super) transition: VecDeque<(RepositoryPath, AppliedEdit)>,
}

impl WorktreeIndex {
    /// Clear captured and predicted entries while keeping their allocations.
    pub(super) fn clear(&mut self) {
        self.confirmed.clear();
        self.clear_sources();
        self.index_previews.clear();
        self.transition.clear();
    }

    /// Drop captured bytes when the confirmed sources change.
    pub(super) fn clear_sources(&mut self) {
        self.confirmed_source.clear();
        self.head_source.clear();
        self.worktree_source.clear();
    }
}

/// Borrow the current sources and writable index previews for prediction.
pub(super) struct IndexPrediction<'mutations> {
    confirmed: &'mutations HashMap<RepositoryPath, PathSnapshot>,
    head_source: &'mutations HashMap<RepositoryPath, SourceVersion>,
    worktree_source: &'mutations HashMap<RepositoryPath, SourceVersion>,
    index_previews: &'mutations mut HashMap<RepositoryPath, Arc<IndexPreview>>,
    transition: &'mutations mut VecDeque<(RepositoryPath, AppliedEdit)>,
}

impl<'mutations> From<&'mutations mut WorktreeIndex> for IndexPrediction<'mutations> {
    fn from(index: &'mutations mut WorktreeIndex) -> Self {
        Self {
            confirmed: &index.confirmed,
            head_source: &index.head_source,
            worktree_source: &index.worktree_source,
            index_previews: &mut index.index_previews,
            transition: &mut index.transition,
        }
    }
}

impl IndexPrediction<'_> {
    /// Apply a selected mutation to the in-memory index preview.
    pub(super) fn apply(&mut self, target: &MutationTarget) -> Result<()> {
        let path = target.path_snapshot.change.path.clone();
        let mut original = self
            .confirmed
            .get(&path)
            .unwrap_or(&target.path_snapshot)
            .clone();
        original.change.staged_stats = target.path_snapshot.change.staged_stats;
        original.change.unstaged_stats = target.path_snapshot.change.unstaged_stats;
        let (head_state, index_state) = object_state(&original.change);
        let previous = self.index_previews.get(&path);
        let mut index_preview = IndexPreview {
            original,
            index: if target.stage {
                IndexSource::Worktree
            } else {
                IndexSource::Head
            },
            mode: if target.stage {
                target.path_snapshot.change.worktree_mode.unwrap_or({
                    if matches!(target.path_snapshot.change.state, PathState::Untracked) {
                        0o100644
                    } else {
                        0
                    }
                })
            } else {
                head_state.mode
            },
            worktree: previous
                .and_then(|previous| previous.worktree.clone())
                .or_else(|| self.worktree_source.get(&path).cloned()),
            head: previous
                .and_then(|previous| previous.head.clone())
                .or_else(|| self.head_source.get(&path).cloned())
                .or_else(|| (head_state.mode == 0).then(empty_index_source)),
        };
        if let Some(source) = &target.source {
            if target.section == StatusSection::Staged {
                index_preview.head = Some(source.old().clone());
                if index_preview.worktree.is_none()
                    && target.path_snapshot.change.unstaged == ChangeKind::Unchanged
                {
                    index_preview.worktree = Some(source.new_side().clone());
                }
            } else {
                index_preview.worktree = Some(source.new_side().clone());
                if index_preview.head.is_none() && head_state == index_state {
                    index_preview.head = Some(source.old().clone());
                }
            }
        }
        if let Some(edit) = &target.edit {
            let applied = edit.apply()?;
            index_preview.index = IndexSource::Captured(applied.after().clone());
            index_preview.mode = if !target.after_exists {
                0
            } else if index_state.mode != 0 {
                index_state.mode
            } else if target.stage {
                target
                    .path_snapshot
                    .change
                    .worktree_mode
                    .unwrap_or(0o100644)
            } else {
                head_state.mode
            };
            self.transition.push_back((path.clone(), applied));
            while self.transition.len() > 128 {
                self.transition.pop_front();
            }
        }
        self.index_previews.insert(path, Arc::new(index_preview));
        Ok(())
    }
}

/// Rebuild a waiting mutation against the latest available index sources.
pub(super) fn replay_pending(
    state: &mut WorktreeMutations,
    pending: &mut PendingMutation,
) -> Result<()> {
    // Replay against confirmed sources and stage only the predictions that can change.
    let mut previews = state.index.index_previews.clone();
    let mut transition = state.index.transition.clone();
    let mut prediction = IndexPrediction {
        confirmed: &state.index.confirmed,
        head_source: &state.index.head_source,
        worktree_source: &state.index.worktree_source,
        index_previews: &mut previews,
        transition: &mut transition,
    };
    let mut retained = Vec::new();
    let hash = state
        .repository
        .as_ref()
        .context("mutation repository missing")?
        .object_hash();
    for mut target in std::mem::take(&mut pending.target) {
        let path = target.path_snapshot.change.path.clone();
        let result = (|| -> Result<bool> {
            let stamp = target.path_snapshot.worktree.clone();
            let staged_stats = target.path_snapshot.change.staged_stats;
            let unstaged_stats = target.path_snapshot.change.unstaged_stats;
            if let Some(preview) = prediction.index_previews.get(&path) {
                target.path_snapshot = preview.record(hash)?;
            } else if let Some(confirmed) = prediction.confirmed.get(&path) {
                target.path_snapshot = confirmed.clone();
            }
            target.path_snapshot.worktree = stamp;
            target.path_snapshot.change.staged_stats = staged_stats;
            target.path_snapshot.change.unstaged_stats = unstaged_stats;
            if let Some(selection) = target.edit.take() {
                let destination = prediction
                    .index_previews
                    .get(&path)
                    .and_then(|preview| match &preview.index {
                        IndexSource::Captured(source) => Some(source),
                        IndexSource::Head => preview.head.as_ref(),
                        IndexSource::Worktree => preview.worktree.as_ref(),
                    })
                    .or_else(|| state.index.confirmed_source.get(&path));
                let selection = if let Some(destination) = destination {
                    rebase(selection, destination, &path, prediction.transition)?
                } else {
                    ensure!(
                        source_matches(
                            selection.before(),
                            &object_state(&target.path_snapshot.change).1,
                            hash,
                        ),
                        "queued edit cannot reuse externally changed index content"
                    );
                    selection
                };
                if selection.is_empty() {
                    return Ok(false);
                }
                target.edit = Some(selection);
            }
            write_action(std::slice::from_ref(&target))?;
            prediction.apply(&target)?;
            Ok(true)
        })();
        match result {
            Ok(true) => retained.push(target),
            result => pending.omitted.push(TargetOutcome {
                path: Some(path),
                state: if result.is_ok() {
                    WriteTargetState::Completed
                } else {
                    WriteTargetState::NotStarted
                },
                diagnostic: result
                    .err()
                    .map(|error| format!("Queued selection cancelled: {error:#}")),
                exit_code: None,
            }),
        }
    }
    pending.target = retained;
    if pending.target.is_empty() {
        return Ok(());
    }
    // Publish the staged predictions only after the queued intent accepts its new sources.
    let intent = pending
        .intent
        .as_mut()
        .context("queued operation already started")?;
    intent.replace_action(write_action(&pending.target)?)?;
    intent.validate_source_snapshots(
        state.head.as_ref().context("mutation HEAD missing")?,
        pending
            .target
            .iter()
            .map(|target| target.path_snapshot.clone())
            .collect::<Vec<_>>(),
    )?;
    state.index.index_previews = previews;
    state.index.transition = transition;
    Ok(())
}

/// Rebase a captured edit or reject a conflict.
pub(super) fn rebase(
    selection: EditSelection,
    destination: &SourceVersion,
    path: &RepositoryPath,
    transition: &VecDeque<(RepositoryPath, AppliedEdit)>,
) -> Result<EditSelection> {
    matching_rebase(selection, destination, path, transition)?
        .context("selected edit conflicts with a newer source version")
}

/// Find a recorded transition path to the destination source.
pub(super) fn matching_rebase(
    selection: EditSelection,
    destination: &SourceVersion,
    path: &RepositoryPath,
    transition: &VecDeque<(RepositoryPath, AppliedEdit)>,
) -> Result<Option<EditSelection>> {
    if selection.before().identity() == destination.identity() {
        return Ok(Some(selection));
    }
    let mut pending = VecDeque::from([selection]);
    let mut visited = HashSet::new();
    let mut failures = Vec::new();
    while let Some(selection) = pending.pop_front() {
        if selection.before().identity() == destination.identity() {
            return Ok(Some(selection));
        }
        if !visited.insert(selection.before().identity()) {
            continue;
        }
        for (transition_path, transition) in transition {
            if transition_path == path {
                match selection.rebase_over(transition) {
                    Ok(next) => pending.push_back(next),
                    Err(
                        forge_diff::edit::EditError::DifferentSource
                        | forge_diff::edit::EditError::Overlap,
                    ) => {}
                    Err(error) => failures.push(crate::StatusError::from(error)),
                }
            }
        }
    }
    match crate::StatusError::combine(failures) {
        Some(error) => Err(error.context("selected edit conflicts with a newer source version")),
        None => Ok(None),
    }
}

/// Check whether captured source bytes match the Git index entry.
pub(super) fn source_matches(
    source: &SourceVersion,
    index: &ObjectState,
    hash: gix::hash::Kind,
) -> bool {
    if index.mode == 0 {
        source.bytes().is_empty()
    } else {
        gix::objs::compute_hash(hash, gix::objs::Kind::Blob, source.bytes())
            .is_ok_and(|object| object == index.object)
    }
}

/// Get the canonical empty source for a missing index entry.
pub(super) fn empty_index_source() -> SourceVersion {
    static EMPTY: std::sync::LazyLock<SourceVersion> =
        std::sync::LazyLock::new(|| SourceVersion::empty(Representation::GitCanonical));
    EMPTY.clone()
}

/// Get the HEAD and index entries represented by a path record.
pub(super) fn object_state(record: &PathRecord) -> (ObjectState, ObjectState) {
    match &record.state {
        PathState::Tracked { head, index, .. } => (head.clone(), index.clone()),
        PathState::Conflict { ours, .. } => (ours.clone(), ours.clone()),
        _ => {
            let absent = ObjectState {
                mode: 0,
                object: gix::ObjectId::null(gix::hash::Kind::Sha1),
            };
            (absent.clone(), absent)
        }
    }
}
