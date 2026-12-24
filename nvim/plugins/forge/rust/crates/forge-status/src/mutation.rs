mod hunk_context;
mod index_preview;

use forge_diff::source::DocumentPair;
use std::{
    collections::{BTreeMap, HashMap, HashSet, VecDeque},
    sync::{Arc, Mutex},
    time::Instant,
};

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{DocumentId, DocumentRevision, TargetId};
use forge_diff::{
    DiffVisibility,
    cache::AnalysisHandle,
    edit::{AppliedEdit, EditDirection, EditSelection},
};
use forge_git::{
    RepositoryPath, WorktreeId,
    mutation::OperationId,
    snapshot::{
        ChangeKind, HeadState, LineStats, PathSnapshot, PathRecord, PathState,
    },
    writer::{
        GitWriteAction, GitWriteIntent, PatchDirection, PatchTarget, WriteTargetState,
        TargetOutcome, WriteOutcome,
    },
};
use forge_syntax::{
    source::SourceVersion,
    syntax::HighlightedSource,
    workers::WorkPriority,
};
use serde::Serialize;
use tokio::sync::{Mutex as AsyncMutex, broadcast, watch};

use crate::{
    FileBodyUpdate, StatusInput, StatusLocation, StatusSection, StatusSelection, StatusService,
    document::{FileTarget, StatusDocument},
    protocol::file_target,
    selection::{SelectedSource, SelectionUnit, SelectionVersion, capture_path, remember},
    source::write_paths,
};

pub(crate) use index_preview::IndexPreview;
use index_preview::{
    IndexPrediction, WorktreeIndex, empty_index_source, matching_rebase, object_state, rebase,
    replay_pending, source_matches,
};

#[derive(Debug, Serialize)]
pub struct StatusUpdate {
    /// Host-local origin for the subscription send timer, never sent to the editor.
    #[serde(skip)]
    pub published_at: Instant,
    pub document: DocumentId,
    pub delta: crate::StatusDelta,
    pub body: Vec<FileBodyUpdate>,
    pub operation_id: u64,
    pub phase: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub origin: Option<crate::protocol::StatusOrigin>,
    pub diagnostic: Vec<String>,
    pub elapsed_us: u128,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub resync: bool,
}

#[derive(Clone, Debug, Serialize)]
pub struct StatusActionAccepted {
    pub operation_id: u64,
    pub update: Arc<StatusUpdate>,
}

/// Ticket for a write admitted by Status.
pub struct StatusOperationTicket(watch::Receiver<Option<Arc<WriteOutcome>>>);

impl StatusOperationTicket {
    /// Wait for settlement and report any recorded write failures.
    pub async fn finish(self) -> Result<Arc<WriteOutcome>> {
        let Self(mut receiver) = self;
        loop {
            if let Some(outcome) = receiver.borrow_and_update().clone() {
                return checked_write_outcome(outcome);
            }
            receiver
                .changed()
                .await
                .context("status write stopped before settlement")?;
        }
    }
}

fn checked_write_outcome(outcome: Arc<WriteOutcome>) -> Result<Arc<WriteOutcome>> {
    if outcome.failures.is_empty() {
        return Ok(outcome);
    }
    let mut failures = outcome.failures.iter().cloned();
    let primary = failures.next().expect("nonempty failure list");
    Err(crate::error::StatusError::WriteFailure {
        primary,
        secondary: failures.collect(),
    })
}

/// Register in-memory mutations by worktree and broadcast Status updates.
pub(crate) struct MutationStore {
    worktrees: Mutex<HashMap<WorktreeId, Arc<AsyncMutex<WorktreeMutations>>>>,
    event: broadcast::Sender<Arc<StatusUpdate>>,
}

impl MutationStore {
    fn worktree_mutations(&self, worktree: &WorktreeId) -> Arc<AsyncMutex<WorktreeMutations>> {
        self.worktrees
            .lock()
            .expect("status mutation registry lock")
            .entry(worktree.clone())
            .or_insert_with(|| Arc::new(AsyncMutex::new(WorktreeMutations::default())))
            .clone()
    }
}

impl Default for MutationStore {
    fn default() -> Self {
        Self {
            worktrees: Mutex::new(HashMap::new()),
            event: broadcast::channel(8).0,
        }
    }
}

/// Track pending writes, confirmed sources, and index previews for one worktree.
#[derive(Default)]
pub(crate) struct WorktreeMutations {
    commit_receivers: BTreeMap<OperationId, watch::Receiver<Option<Arc<WriteOutcome>>>>,
    index: WorktreeIndex,
    pending: VecDeque<PendingMutation>,
    running: bool,
    repository: Option<Arc<forge_git::repository::RepositoryState>>,
    head: Option<HeadState>,
}

impl WorktreeMutations {
    /// Check whether a stage or unstage operation is queued.
    pub(crate) fn has_pending(&self) -> bool {
        !self.pending.is_empty()
    }
}

struct PendingMutation {
    operation: OperationId,
    whole_section: bool,
    intent: Option<GitWriteIntent>,
    target: Vec<MutationTarget>,
    outcome_sender: watch::Sender<Option<Arc<WriteOutcome>>>,
    started: Instant,
    document: DocumentId,
    omitted: Vec<TargetOutcome>,
}

#[derive(Clone)]
struct MutationTarget {
    path_snapshot: PathSnapshot,
    section: StatusSection,
    stage: bool,
    edit: Option<EditSelection>,
    after_exists: bool,
    source: Option<DocumentPair<forge_syntax::source::SourceVersion>>,
}

impl StatusService {
    pub(crate) async fn lock_mutations(
        &self,
        repository: &forge_git::repository::RepositoryState,
    ) -> Result<tokio::sync::OwnedMutexGuard<WorktreeMutations>> {
        let worktree = repository
            .identity
            .worktree
            .as_ref()
            .context("status requires a worktree")?;
        Ok(self.mutation.worktree_mutations(worktree).lock_owned().await)
    }

    pub(crate) async fn register_document(
        &self,
        mut document: StatusDocument,
    ) -> Result<crate::StatusSnapshot> {
        self.writer.reconcile(&document.repository).await?;
        let mutations = if document.comparison.is_none() {
            Some(self.lock_mutations(&document.repository).await?)
        } else {
            None
        };
        if let Some(mutations) = mutations.as_ref().filter(|mutations| mutations.has_pending()) {
            let mut path_snapshots: HashMap<_, _> = document
                .file
                .values()
                .map(|file| (file.record.path.clone(), capture_path(file)))
                .collect();
            let mut ignored = document.ignored.clone();
            for (path, index_preview) in &mutations.index.index_previews {
                if document
                    .local_path
                    .as_ref()
                    .is_none_or(|local| local == path)
                {
                    path_snapshots.insert(
                        path.clone(),
                        index_preview.record(document.repository.object_hash())?,
                    );
                }
            }
            for target in mutations.pending.iter().flat_map(|pending| &pending.target) {
                if target.section == StatusSection::Ignored {
                    ignored.remove(&target.path_snapshot.change.path);
                }
            }
            let context = document.context.clone();
            crate::reconcile::reconcile(
                &mut document,
                mutations
                    .head
                    .as_ref()
                    .context("pending status HEAD missing")?,
                &path_snapshots.into_values().collect::<Vec<_>>(),
                context,
                ignored,
            )?;
            document.pending = mutations
                .pending
                .iter()
                .map(|pending| pending.operation.value())
                .collect();
            for file in document.file.values_mut() {
                file.index_preview = mutations.index.index_previews.get(&file.record.path).cloned();
            }
        }
        let snapshot = document.snapshot();
        let mut documents = self.document.lock().expect("status document lock");
        ensure!(
            !self.closed.load(std::sync::atomic::Ordering::Acquire),
            "status service closed during open"
        );
        ensure!(
            !documents.contains_key(&document.id),
            "status document identity is already open"
        );
        document._admission.check()?;
        documents.insert(document.id.clone(), Arc::new(AsyncMutex::new(document)));
        Ok(snapshot)
    }

    pub(crate) async fn has_pending_mutation(
        &self,
        repository: &forge_git::repository::RepositoryState,
    ) -> bool {
        let mutations = repository.identity.worktree.as_ref().and_then(|worktree| {
            self.mutation
                .worktrees
                .lock()
                .expect("status mutation registry lock")
                .get(worktree)
                .cloned()
        });
        if let Some(mutations) = mutations {
            mutations.lock().await.has_pending()
        } else {
            false
        }
    }

    pub fn subscribe_updates(&self) -> broadcast::Receiver<Arc<StatusUpdate>> {
        self.mutation.event.subscribe()
    }

    /// Capture exact selected raw edits and their inverse for a stash transfer.
    pub(crate) async fn stash_paths(
        &self,
        repository: &Arc<forge_git::repository::RepositoryState>,
        capture: crate::stash::StashCapture,
        stash: Option<&forge_git::stash::StashTarget>,
    ) -> Result<(
        Vec<forge_git::stash::StashPath>,
        HeadState,
        Vec<forge_git::snapshot::PathSnapshot>,
    )> {
        use forge_git::stash::{StashLines, StashPath, StashSide};
        let input = capture.input;
        let handle = self.get(&input.document)?;
        let (mut version, head, side) = {
            let mut document = handle.lock().await;
            document._admission.check()?;
            input.validate()?;
            ensure!(
                Arc::ptr_eq(&document.repository, repository),
                "stash selection belongs to another repository"
            );
            let side = match (stash, &document.stash) {
                (Some(target), Some((source, side))) if target == source => Some(*side),
                (None, None) if document.comparison.is_none() => None,
                _ => crate::error::bail!("stash selection belongs to another source"),
            };
            ensure!(
                input.revision == document.revision,
                "stash selection changed. Select it again."
            );
            ensure!(
                document
                    .input
                    .get(&input.view)
                    .is_none_or(|sequence| *sequence < input.sequence),
                "stash input sequence was already accepted"
            );
            document.input.insert(input.view.clone(), input.sequence);
            (
                SelectionVersion::capture(&document),
                document.displayed_head.clone(),
                side,
            )
        };
        let mut selected = HashMap::new();
        if let Some(selection) = capture.selection {
            for location in selection.target {
                version.select(&location, SelectionUnit::Line, &mut selected)?;
            }
        } else {
            version.select(&input.location, SelectionUnit::Hunk, &mut selected)?;
        }
        ensure!(
            !selected.is_empty(),
            "select files, hunks, or changed lines for the stash"
        );
        crate::source::ensure_non_lfs(
            &self.store,
            repository,
            selected
                .keys()
                .flat_map(|id| version.file[id].path_snapshot.change.source_paths().cloned())
                .collect(),
        )
        .await?;
        let mut path = Vec::new();
        let mut observation = Vec::new();
        for (id, selected) in selected {
            let file = version
                .file
                .get_mut(&id)
                .context("selected stash file expired")?;
            let side = if let Some(side) = side {
                side
            } else {
                match file.section {
                    StatusSection::Staged => StashSide::Staged,
                    StatusSection::Unstaged => StashSide::Unstaged,
                    StatusSection::Untracked => StashSide::Untracked,
                    _ => crate::error::bail!("selected change cannot be stashed"),
                }
            };
            let origin = if selected.whole {
                match &file.path_snapshot.change.state {
                    PathState::Tracked {
                        relocation: Some(relocation),
                        ..
                    } if relocation.kind == ChangeKind::Renamed => Some(relocation.origin.clone()),
                    _ => None,
                }
            } else {
                None
            };
            let lines = if selected.whole {
                None
            } else {
                if selected.requires_comparison(version.visibility) {
                    file.prepare_comparison(self, repository, false).await?;
                }
                let analysis = file
                    .analysis
                    .as_ref()
                    .context("selected stash analysis expired")?;
                let edit = |direction| -> Result<EditSelection> {
                    selected
                        .capture(
                            analysis,
                            file.comparison.as_deref(),
                            version.visibility,
                            direction,
                        )?
                        .context("stash hunk has no edit")
                };
                Some(Box::new(StashLines {
                    source: analysis.source().clone(),
                    forward: edit(EditDirection::Forward)?,
                    reverse: edit(EditDirection::Reverse)?,
                }))
            };
            path.push(StashPath {
                path: file.path_snapshot.change.path.clone(),
                origin,
                side,
                lines,
            });
            observation.push(file.path_snapshot.clone());
        }
        Ok((path, head, observation))
    }

    /// Adopt a confirmed discard only while its base document, HEAD, and repository
    /// generation still match. Otherwise the editor requests a fresh observation.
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
        let mutations = self.lock_mutations(&repository).await?;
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
        Ok(Some(Self::replace_paths(&mut document, &ids, &paths)?))
    }

    /// Publish changed headings and retain their prior identities for queued selections.
    pub(crate) fn replace_paths(
        document: &mut StatusDocument,
        ids: &[TargetId],
        paths: &[PathSnapshot],
    ) -> Result<crate::StatusDelta> {
        let mut history =
            SelectionVersion::capture_files(document, ids.iter().map(|id| &document.file[id]));
        let before: HashMap<_, _> = ids
            .iter()
            .map(|id| (id.clone(), document.file[id].semantic()))
            .collect();
        let mut delta = document.empty_delta();
        let next = document.revision.next()?;
        let (edits, selected) = crate::reconcile::paths(document, ids, paths)?;
        history.introduced = Some(
            selected
                .iter()
                .filter(|id| !before.contains_key(*id))
                .map(|id| document.file[id].id)
                .collect(),
        );
        delta.section_edit = edits;
        delta.removed = before
            .iter()
            .filter(|(id, _)| !document.file.contains_key(*id))
            .map(|(_, f)| f.id)
            .collect();
        delta.file = selected
            .iter()
            .map(|id| (id, document.file[id].semantic()))
            .filter(|(id, f)| before.get(*id) != Some(f))
            .map(|(_, f)| f)
            .collect();
        delta.next = next;
        document.revision = next;
        remember(document, history);
        Ok(delta)
    }

    pub(crate) async fn admit_mutation(
        &self,
        input: StatusInput,
        selection: Option<StatusSelection>,
    ) -> Result<(StatusActionAccepted, StatusOperationTicket)> {
        let started = Instant::now();
        let handle = self.get(&input.document)?;
        let (repository, head, mut version, whole_worktree, ordered) = {
            let mut document = handle.lock().await;
            document._admission.check()?;
            input.validate()?;
            ensure!(
                document.comparison.is_none(),
                "comparison documents are read-only"
            );
            ensure!(
                document
                    .input
                    .get(&input.view)
                    .is_none_or(|sequence| *sequence < input.sequence),
                "status input sequence was already accepted"
            );
            let whole_worktree = selection.is_none()
                && input.revision == document.revision
                && document.local_path.is_none()
                && document.ignored.is_empty()
                && document
                    .section_files(StatusSection::Conflicted)
                    .next()
                    .is_none()
                && document.diff_view.committed().visibility == DiffVisibility::All
                && matches!(
                    (&input.action[..], &input.location),
                    (
                        "stage",
                        StatusLocation::Section {
                            section: StatusSection::Unstaged
                        }
                    ) | (
                        "unstage",
                        StatusLocation::Section {
                            section: StatusSection::Staged
                        }
                    )
                );
            let ordered = if let StatusLocation::Section { section } = input.location
                && whole_worktree
                && document
                    .file
                    .values()
                    .all(|f| f.source_state.analysis().is_none())
            {
                Some(
                    document
                        .section_files(section)
                        .map(|id| {
                            let file = &document.file[id];
                            MutationTarget {
                                path_snapshot: capture_path(file),
                                section: file.section,
                                stage: section == StatusSection::Unstaged,
                                edit: None,
                                source: None,
                                after_exists: if section == StatusSection::Unstaged {
                                    file.record.worktree_mode.is_some()
                                } else {
                                    object_state(&file.record).0.mode != 0
                                },
                            }
                        })
                        .collect::<Vec<_>>(),
                )
            } else {
                None
            };
            let version = if ordered.is_some() {
                SelectionVersion::capture_files(&document, std::iter::empty())
            } else if input.revision == document.revision {
                SelectionVersion::for_input(&document, &input, selection.as_ref())
            } else {
                SelectionVersion::historical(&document, input.revision)?
            };
            document.input.insert(input.view.clone(), input.sequence);
            (
                Arc::clone(&document.repository),
                document.displayed_head.clone(),
                version,
                whole_worktree,
                ordered,
            )
        };
        let mut selected = HashMap::new();
        if let Some(selection) = selection {
            ensure!(
                !selection.target.is_empty(),
                "invalid status selection size"
            );
            for location in selection.target {
                version.select(&location, SelectionUnit::Line, &mut selected)?;
            }
        } else if ordered.is_none() {
            version.select(&input.location, SelectionUnit::DisplayedHunk, &mut selected)?;
        }
        for (id, selection) in &mut selected {
            selection.include_extractions(&version.file[id]);
        }
        // Collapsed whole-file actions need only a Git pathspec. Check attributes
        // when an action would capture, classify or reuse content for prediction.
        let paths: Vec<_> = selected
            .iter()
            .filter(|(id, choice)| {
                !choice.whole
                    || choice.requires_comparison(version.visibility)
                    || version.file[id].analysis.is_some()
            })
            .flat_map(|(id, _)| version.file[id].path_snapshot.change.source_paths().cloned())
            .collect();
        let opaque: HashSet<_> = if paths.is_empty() {
            HashSet::new()
        } else {
            repository
                .lfs_paths(&self.store, paths)
                .await?
                .value
                .into_iter()
                .collect()
        };
        for (id, selected) in &selected {
            let file = version
                .file
                .get_mut(id)
                .context("selected source expired")?;
            if file
                .path_snapshot
                .change
                .source_paths()
                .any(|path| opaque.contains(path))
            {
                ensure!(
                    selected.whole,
                    "Git LFS files can only be staged or unstaged as whole files"
                );
                file.analysis = None;
                continue;
            }
            if selected.requires_comparison(version.visibility) {
                file.prepare_comparison(self, &repository, selected.whole)
                    .await?;
            }
        }
        let worktree = repository
            .identity
            .worktree
            .as_ref()
            .context("status mutation requires a worktree")?;
        let mutations = self.mutation.worktree_mutations(worktree);
        let mut state = mutations.lock().await;
        ensure!(
            !self.closed.load(std::sync::atomic::Ordering::Acquire),
            "status service is closed"
        );
        ensure!(
            state.pending.len() < 64,
            "status operation admission is full"
        );
        if state.pending.is_empty() {
            state.index.clear();
        }
        state.repository = Some(Arc::clone(&repository));
        state.head = Some(head.clone());
        let sorted = ordered.is_some();
        let mut target = ordered.unwrap_or_default();
        for (id, raw) in selected {
            let source = &version.file[&id];
            let stage = input.action == "stage";
            if (stage && source.section == StatusSection::Staged)
                || (!stage && source.section != StatusSection::Staged)
            {
                continue;
            }
            let mut edit = if let Some(analysis) = &source.analysis {
                raw.capture(
                    analysis,
                    source.comparison.as_deref(),
                    version.visibility,
                    if stage {
                        EditDirection::Forward
                    } else {
                        EditDirection::Reverse
                    },
                )?
            } else {
                ensure!(raw.whole, "selected hunk analysis expired");
                None
            };
            if edit.is_some()
                && let Some(preview) = state.index.index_previews.get(&source.path_snapshot.change.path)
                && let Some(pair) =
                    preview
                        .captured_sources(StatusSection::Unstaged)
                        .or_else(|| {
                            preview
                                .captured_sources(StatusSection::Staged)
                                .map(|pair| {
                                    DocumentPair::Both(
                                        pair.new_side().clone(),
                                        pair.new_side().clone(),
                                    )
                                })
                        })
                && let Some(selected) = edit.take()
            {
                edit = Some(rebase(
                    selected,
                    pair.old(),
                    &source.path_snapshot.change.path,
                    &state.index.transition,
                )?);
            }
            let (head, _) = object_state(&source.path_snapshot.change);
            let after_exists = if stage {
                source.path_snapshot.change.worktree_mode.is_some()
                    || edit.as_ref().is_some_and(|edit| {
                        edit.apply()
                            .is_ok_and(|applied| !applied.after().bytes().is_empty())
                    })
            } else {
                head.mode != 0
                    || edit.as_ref().is_some_and(|edit| {
                        edit.apply()
                            .is_ok_and(|applied| !applied.after().bytes().is_empty())
                    })
            };
            target.push(MutationTarget {
                path_snapshot: source.path_snapshot.clone(),
                section: source.section,
                stage,
                edit,
                after_exists,
                source: source
                    .analysis
                    .as_ref()
                    .map(|analysis| analysis.source().clone()),
            });
        }
        // The selected row can already be in the requested section after a prior action.
        // Use the same no-write outcome as a selection whose edits were already applied.
        target.retain(|target| target.edit.as_ref().is_none_or(|edit| !edit.is_empty()));
        if target.is_empty() {
            let delta = self.get(&input.document)?.lock().await.empty_delta();
            let operation = OperationId::from_value(0)?;
            let outcome = Arc::new(WriteOutcome {
                operation,
                target: Vec::new(),
                affected: Vec::new(),
                settled: Some(forge_git::writer::WriteSettlement {
                    generation: repository.generation(),
                    head: head.clone(),
                    path: Vec::new(),
                }),
                settlement_diagnostic: None,
                failures: Vec::new(),
            });
            let (_, receiver) = watch::channel(Some(outcome));
            let update = StatusUpdate {
                document: input.document,
                published_at: Instant::now(),
                delta,
                body: Vec::new(),
                operation_id: 0,
                phase: "noop",
                origin: None,
                diagnostic: Vec::new(),
                elapsed_us: started.elapsed().as_micros(),
                resync: false,
            };
            return Ok((
                StatusActionAccepted {
                    operation_id: 0,
                    update: Arc::new(update),
                },
                StatusOperationTicket(receiver),
            ));
        }
        if !sorted {
            target.sort_by(|left, right| {
                left.path_snapshot
                    .change
                    .path
                    .raw()
                    .cmp(right.path_snapshot.change.path.raw())
            });
        }
        let action = write_action(&target)?;
        let action = if whole_worktree {
            action.for_worktree_section()?
        } else {
            action
        };
        let mut intent = self.writer.reserve(Arc::clone(&repository), action)?;
        intent.validate_source_snapshots(
            &head,
            target
                .iter()
                .map(|target| target.path_snapshot.clone())
                .collect::<Vec<_>>(),
        )?;
        let private_path: Vec<_> = target
            .iter()
            .filter(|target| target.section == StatusSection::Ignored)
            .map(|target| target.path_snapshot.change.path.clone())
            .collect();
        if !private_path.is_empty() {
            let directory = self
                .ignored_directory
                .lock()
                .expect("ignored directory lock")
                .clone()
                .context("Forge ignored-path persistence is unavailable")?;
            let root = repository
                .identity
                .worktree_root
                .clone()
                .context("ignored paths require worktree")?;
            intent.set_settlement_handler(Arc::new(move |outcome| {
                let succeeded = completed_paths(&outcome.target);
                let completed: Vec<_> = private_path
                    .iter()
                    .filter(|path| succeeded.contains(*path))
                    .cloned()
                    .collect();
                let expected = completed.iter().cloned().collect();
                crate::ignored::settle(&directory, &root, &expected, &completed, false)
            }))?;
        }
        let operation = intent.operation();
        self.store.writes.timed_phase(
            operation,
            "status_prediction",
            std::collections::BTreeMap::from([(
                "admission_before_prediction",
                started.elapsed().as_micros(),
            )]),
        );
        let (outcome_sender, receiver) = watch::channel(None);
        // Partial edits can fail. Use a scratch index for those predictions.
        let mut scratch = target
            .iter()
            .any(|t| t.edit.is_some())
            .then(|| state.index.clone());
        let prediction = scratch.as_mut().unwrap_or(&mut state.index);
        if prediction.confirmed.is_empty() {
            prediction.confirmed.reserve(target.len());
        }
        if prediction.index_previews.is_empty() {
            prediction.index_previews.reserve(target.len());
        }
        let affected: HashSet<_> = target
            .iter()
            .map(|target| target.path_snapshot.change.path.clone())
            .collect();
        for source in version.file.values() {
            let Some(analysis) = &source.analysis else {
                continue;
            };
            if analysis.source().display_only() {
                continue;
            }
            let path = &source.path_snapshot.change.path;
            if !affected.contains(path) {
                continue;
            }
            if source.section == StatusSection::Staged {
                prediction
                    .head_source
                    .entry(path.clone())
                    .or_insert_with(|| analysis.source().old().clone());
            } else {
                prediction
                    .worktree_source
                    .entry(path.clone())
                    .or_insert_with(|| analysis.source().new_side().clone());
                let (head, index) = object_state(&source.path_snapshot.change);
                if head == index {
                    prediction
                        .head_source
                        .entry(path.clone())
                        .or_insert_with(|| analysis.source().old().clone());
                }
            }
        }
        for selected in &target {
            prediction
                .confirmed
                .entry(selected.path_snapshot.change.path.clone())
                .or_insert_with(|| selected.path_snapshot.clone());
            if let Some(source) = &selected.source {
                let candidate = if selected.section == StatusSection::Staged {
                    source.new_side()
                } else {
                    source.old()
                };
                let (_, index) =
                    object_state(&prediction.confirmed[&selected.path_snapshot.change.path].change);
                if index.mode == 0 {
                    prediction
                        .confirmed_source
                        .entry(selected.path_snapshot.change.path.clone())
                        .or_insert_with(empty_index_source);
                } else if source_matches(candidate, &index, repository.object_hash()) {
                    prediction
                        .confirmed_source
                        .entry(selected.path_snapshot.change.path.clone())
                        .or_insert_with(|| candidate.clone());
                }
            }
            IndexPrediction::from(&mut *prediction).apply(selected)?;
        }
        if let Some(prediction) = scratch {
            state.index = prediction;
        }
        state.pending.push_back(PendingMutation {
            operation,
            whole_section: whole_worktree,
            intent: Some(intent),
            target,
            outcome_sender,
            started,
            document: input.document.clone(),
            omitted: Vec::new(),
        });
        self.store.writes.phase(operation, "status_update");
        let updates = self
            .publish_mutation_updates(
                &mut state,
                &affected,
                operation,
                Some(&input),
                Vec::new(),
                started,
            )
            .await;
        let update = match updates {
            Ok(updates) => updates
                .into_iter()
                .find(|update| update.document == input.document)
                .unwrap_or_else(|| {
                    Arc::new(recovery_update(
                        &input.document,
                        operation.value(),
                        "accepted",
                        Vec::new(),
                        started,
                    ))
                }),
            Err(error) => Arc::new(recovery_update(
                &input.document,
                operation.value(),
                "accepted",
                vec![format!(
                    "Action accepted, status update requires recovery: {error:#}"
                )],
                started,
            )),
        };
        self.store.writes.phase(operation, "status_queued");
        let launch = !state.running;
        state.running = true;
        drop(state);
        if launch {
            let service = self.clone();
            tokio::spawn(async move {
                service.drain_mutations(mutations).await;
            });
        }
        Ok((
            StatusActionAccepted {
                operation_id: operation.value(),
                update,
            },
            StatusOperationTicket(receiver),
        ))
    }

    async fn publish_mutation_updates(
        &self,
        mutations: &mut WorktreeMutations,
        affected: &HashSet<RepositoryPath>,
        operation: OperationId,
        input: Option<&StatusInput>,
        diagnostic: Vec<String>,
        started: Instant,
    ) -> Result<Vec<Arc<StatusUpdate>>> {
        let phase = if input.is_some() {
            "accepted"
        } else {
            "settled"
        };
        let update_started = Instant::now();
        let mut reconcile_us = 0;
        let repository = mutations
            .repository
            .as_ref()
            .context("mutation repository missing")?;
        let hash = repository.object_hash();
        let documents: Vec<_> = self
            .document
            .lock()
            .expect("status document lock")
            .values()
            .cloned()
            .collect();
        let mut updates = Vec::new();
        for handle in documents {
            let mut document = handle.lock().await;
            if document.repository.identity.worktree != repository.identity.worktree
                || document.comparison.is_some()
            {
                continue;
            }
            if document
                .local_path
                .as_ref()
                .is_some_and(|path| !affected.contains(path))
            {
                continue;
            }
            let origin = input
                .filter(|input| input.document == document.id)
                .map(|input| crate::protocol::StatusOrigin {
                    view: input.view.clone(),
                    sequence: input.sequence,
                });
            if phase == "accepted"
                && let Some(pending) = mutations.pending.back().filter(|p| p.whole_section)
                && let Some(delta) = move_collapsed_section(&mut document, mutations, pending, hash)?
            {
                let update = Arc::new(StatusUpdate {
                    document: document.id.clone(),
                    delta,
                    body: Vec::new(),
                    operation_id: operation.value(),
                    phase,
                    origin,
                    diagnostic: diagnostic.clone(),
                    elapsed_us: started.elapsed().as_micros(),
                    published_at: Instant::now(),
                    resync: false,
                });
                let _ = self.mutation.event.send(Arc::clone(&update));
                updates.push(update);
                continue;
            }
            let previous_ids = document.affected_targets(affected);
            let mut before = SelectionVersion::capture_files(
                &document,
                previous_ids.iter().map(|id| &document.file[id]),
            );
            let revision = document.revision;
            let mut expansion: HashMap<_, _> = previous_ids
                .iter()
                .map(|id| &document.file[id])
                .filter_map(|file| {
                    file.source_view.as_ref().map(|view| {
                        (
                            (file.record.path.clone(), file.section),
                            view.expansion_state(),
                        )
                    })
                })
                .collect();
            let loaded: HashMap<_, _> = previous_ids
                .iter()
                .map(|id| &document.file[id])
                .filter(|file| file.body.is_some())
                .map(|file| {
                    (
                        file.record.path.clone(),
                        file.body
                            .as_ref()
                            .map_or(128, |body| body.row_count().max(128)),
                    )
                })
                .collect();
            let syntax: Vec<_> = previous_ids
                .iter()
                .map(|id| &document.file[id])
                .flat_map(|file| [file.old_syntax.clone(), file.new_syntax.clone()])
                .flatten()
                .collect();
            let mut observation: HashMap<_, _> = previous_ids
                .iter()
                .map(|id| &document.file[id])
                .map(|file| (file.record.path.clone(), capture_path(file)))
                .collect();
            let counted: HashMap<_, _> = previous_ids
                .iter()
                .map(|id| &document.file[id])
                .filter(|file| file.worktree_count.is_some())
                .map(|file| (&file.record.path, file))
                .collect();
            let mut source_statistics = HashMap::new();
            for path in affected {
                if document
                    .local_path
                    .as_ref()
                    .is_some_and(|local| local != path)
                {
                    continue;
                }
                if let Some(preview) = mutations.index.index_previews.get(path) {
                    let mut path_snapshot = preview.record(hash)?;
                    if let Some(previous) = counted.get(path) {
                        preview.reuse_stage_count(previous, &mut path_snapshot);
                    }
                    for section in [StatusSection::Staged, StatusSection::Unstaged] {
                        if section == StatusSection::Staged && path_snapshot.worktree_count.is_some() {
                            continue;
                        }
                        if let Some(source) = preview.captured_sources(section) {
                            let analysis = source
                                .prepare(&self.diff, [None, None])
                                .analyze_one(WorkPriority::Foreground)
                                .await
                                .map_err(|error| {
                                    crate::StatusError::external(
                                        "load predicted line counts",
                                        error,
                                    )
                                })?;
                            let counts = analysis.line_counts();
                            let statistics = LineStats::Exact {
                                added: counts.added,
                                deleted: counts.deleted,
                            };
                            if section == StatusSection::Staged {
                                path_snapshot.change.staged_stats = statistics;
                            } else {
                                path_snapshot.change.unstaged_stats = statistics;
                            }
                            source_statistics.insert((path.clone(), section), statistics);
                        }
                    }
                    observation.insert(path.clone(), path_snapshot);
                } else if let Some(confirmed) = mutations.index.confirmed.get(path) {
                    let mut confirmed = confirmed.clone();
                    if let Some(previous) = observation.get(path) {
                        if confirmed.change.staged_stats == LineStats::Unknown {
                            if let Some(file) = counted.get(path).filter(|file| {
                                file.section == StatusSection::Staged && file.index_preview.is_some()
                            }) {
                                let count = file.worktree_count.expect("counted source");
                                let (head, index) = object_state(&confirmed.change);
                                if head == object_state(&file.record).0
                                    && index.object == count.blob
                                {
                                    confirmed.change.staged_stats = count.statistics;
                                    source_statistics.insert(
                                        (path.clone(), StatusSection::Staged),
                                        count.statistics,
                                    );
                                }
                            } else {
                                confirmed.change.staged_stats = previous.change.staged_stats;
                            }
                        }
                        if confirmed.change.unstaged_stats == LineStats::Unknown {
                            confirmed.change.unstaged_stats = previous.change.unstaged_stats;
                        }
                    }
                    observation.insert(path.clone(), confirmed);
                } else {
                    observation.remove(path);
                }
            }
            for pending in &mutations.pending {
                for target in &pending.target {
                    if target.section == StatusSection::Ignored {
                        document.ignored.remove(&target.path_snapshot.change.path);
                    }
                }
            }
            let head = mutations.head.as_ref().context("mutation HEAD missing")?;
            let changed_head = if &document.displayed_head != head {
                document.displayed_head = head.clone();
                Some(document.status_head())
            } else {
                None
            };
            let reconcile_started = Instant::now();
            let (section_edit, selected) = crate::reconcile::paths(
                &mut document,
                &previous_ids,
                &observation.into_values().collect::<Vec<_>>(),
            )?;
            reconcile_us += reconcile_started.elapsed().as_micros();
            for id in &selected {
                let file = document.file.get_mut(id).expect("reconciled file");
                if let Some(statistics) =
                    source_statistics.get(&(file.record.path.clone(), file.section))
                {
                    file.retain_statistics(*statistics);
                }
            }
            document.pending = mutations
                .pending
                .iter()
                .map(|pending| pending.operation.value())
                .collect();
            let mut body_updates = Vec::new();
            for id in selected.iter().cloned() {
                let std::collections::hash_map::Entry::Occupied(mut entry) =
                    document.file.entry(id)
                else {
                    continue;
                };
                let file = entry.get_mut();
                file.index_preview = mutations.index.index_previews.get(&file.record.path).cloned();
                let Some(index_preview) = &file.index_preview else {
                    if file.section == StatusSection::Staged {
                        file.worktree_count = None;
                    }
                    continue;
                };
                if !loaded.contains_key(&file.record.path) {
                    continue;
                }
                let Some(source) = index_preview.captured_sources(file.section) else {
                    continue;
                };
                if file.source_state.analysis().is_some_and(|analysis| {
                    analysis.source().old().identity() == source.old().identity()
                        && analysis.source().new_side().identity() == source.new_side().identity()
                }) && file.body.is_some()
                {
                    continue;
                }
                let language = crate::source::diff_language(&file.record.path, &source);
                let cached = |source: &SourceVersion| {
                    syntax
                        .iter()
                        .find(|handle| {
                            handle.source_identity() == source.identity()
                                && Some(handle.language()) == language
                        })
                        .cloned()
                };
                let old_syntax = cached(source.old());
                let new_syntax = cached(source.new_side());
                let analysis = source
                    .prepare(&self.diff, [old_syntax.as_ref(), new_syntax.as_ref()])
                    .analyze_one(WorkPriority::Foreground)
                    .await
                    .map_err(|error| {
                        crate::StatusError::external("compare optimistic Status diff", error)
                    })?;
                let (id, mut file) = entry.remove_entry();
                let result = async {
                    replace_body_source(
                        &mut document,
                        &mut file,
                        analysis,
                        [old_syntax, new_syntax],
                    )?;
                    if let Some(expansion) =
                        expansion.remove(&(file.record.path.clone(), file.section))
                    {
                        file.source_view
                            .as_mut()
                            .expect("prepared source view")
                            .restore_expansion(expansion);
                    }
                    if let Some(previous) = before.file.get(&file.id) {
                        preserve_identity(
                            &mut document,
                            &mut file,
                            previous,
                            &mutations.index.transition,
                        )?;
                    }
                    let rows = loaded[&file.record.path];
                    self.render_source_file(&mut document, &id, &mut file, rows)
                        .await
                }
                .await;
                document.file.insert(id, file);
                body_updates.push(result?);
            }
            if document.revision == revision {
                document.revision = document.revision.next()?;
            }
            let whole_section =
                phase == "accepted" && mutations.pending.back().is_some_and(|p| p.whole_section);
            let mut old_side = HashMap::new();
            if whole_section {
                for (&id, prior) in &before.file {
                    old_side
                        .entry(&prior.path_snapshot.change.path)
                        .and_modify(|v| *v = None)
                        .or_insert(Some(id));
                }
            }
            let mut moved = Vec::new();
            let mut retained = HashSet::new();
            let mut introduced = Vec::new();
            let mut changed_files = Vec::new();
            for id in &selected {
                let file = &document.file[id];
                if let Some(prior) = before.file.get(&file.id) {
                    retained.insert(file.id);
                    if prior.generation == file.generation && prior.section == file.section {
                        if prior.path_snapshot.change == file.record {
                            continue;
                        }
                        let current = file.semantic();
                        if crate::protocol::StatusFile::from_record(
                            file.id,
                            prior.generation,
                            prior.section,
                            &prior.path_snapshot.change,
                        ) != current
                        {
                            changed_files.push(current);
                        }
                        continue;
                    }
                } else {
                    introduced.push(file.id);
                    if let Some(Some(old)) = old_side.get(&file.record.path)
                        && !loaded.contains_key(&file.record.path)
                        && can_move_heading(
                            &before.file[old].path_snapshot.change,
                            before.file[old].section,
                            &file.record,
                            file.section,
                        )
                    {
                        moved.push((*old, file.id, file.section));
                        continue;
                    }
                }
                changed_files.push(file.semantic());
            }
            let removed = before
                .file
                .keys()
                .filter(|id| !retained.contains(*id))
                .copied()
                .collect();
            before.introduced = Some(introduced);
            remember(&mut document, before);
            let update = StatusUpdate {
                document: document.id.clone(),
                delta: crate::StatusDelta {
                    moved,
                    document: document.id.clone(),
                    base: revision,
                    next: document.revision,
                    file: changed_files,
                    removed,
                    section: Vec::new(),
                    section_edit,
                    pending: document.pending.clone(),
                    head: changed_head,
                    context: None,
                    diff_view: None,
                },
                body: body_updates,
                operation_id: operation.value(),
                phase,
                origin,
                diagnostic: diagnostic.clone(),
                elapsed_us: started.elapsed().as_micros(),
                published_at: Instant::now(),
                resync: false,
            };
            let update = Arc::new(update);
            let _ = self.mutation.event.send(Arc::clone(&update));
            updates.push(update);
            hunk_context::queue_context(self, &mut document, &selected);
        }
        self.store.writes.timed_phase(
            operation,
            phase,
            std::collections::BTreeMap::from([
                ("view", update_started.elapsed().as_micros()),
                ("reconcile_paths", reconcile_us),
            ]),
        );
        Ok(updates)
    }

    /// Close document admission and collect the outstanding write tickets for editor shutdown.
    pub async fn close_for_editor_exit(&self) -> Vec<(OperationId, StatusOperationTicket)> {
        self.close_all();
        let worktrees: Vec<_> = self
            .mutation
            .worktrees
            .lock()
            .expect("status mutation registry lock")
            .values()
            .cloned()
            .collect();
        let mut tickets = Vec::new();
        for mutations in worktrees {
            let state = mutations.lock().await;
            tickets.extend(
                state
                    .commit_receivers
                    .iter()
                    .map(|(id, rx)| (*id, StatusOperationTicket(rx.clone()))),
            );
            tickets.extend(
                state
                    .pending
                    .iter()
                    .map(|p| (p.operation, StatusOperationTicket(p.outcome_sender.subscribe()))),
            );
        }
        tickets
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
        let mut state = self.lock_mutations(&repository).await?;
        ensure!(
            !self.closed.load(std::sync::atomic::Ordering::Acquire),
            "status service is closed"
        );
        let preceding: Vec<_> = state
            .pending
            .iter()
            .map(|p| StatusOperationTicket(p.outcome_sender.subscribe()))
            .collect();
        let intent = self
            .writer
            .reserve(Arc::clone(&repository), GitWriteAction::Commit { message })?;
        let operation = intent.operation();
        let ticket = self.writer.submit(intent)?;
        let (sender, receiver) = watch::channel(None);
        state.commit_receivers.insert(operation, receiver.clone());
        drop(state);
        let service = self.clone();
        tokio::spawn(async move {
            let result = ticket.finish().await;
            let mut failures = Vec::new();
            // A commit can finish before the preceding Status update is published.
            // Let that publication finish before reconciling the document to the new HEAD.
            for entry in preceding {
                match entry.finish().await {
                    Ok(outcome) => failures.extend(outcome.failures.iter().cloned()),
                    Err(error) => failures.push(Arc::new(forge_git::GitError::external(
                        "preceding Status operation failed",
                        error,
                    ))),
                }
            }
            let mut outcome = match result {
                Ok(outcome) => (*outcome).clone(),
                Err(error) => WriteOutcome {
                    operation,
                    target: Vec::new(),
                    affected: Vec::new(),
                    settled: None,
                    settlement_diagnostic: Some(format!("Git commit failed: {error:#}")),
                    failures: vec![Arc::new(error)],
                },
            };
            outcome.failures.extend(failures);
            service.writer.acknowledge(operation);
            match service.lock_mutations(&repository).await {
                Ok(mut state) => {
                    state.commit_receivers.remove(&operation);
                }
                Err(error) => {
                    outcome.settlement_diagnostic =
                        Some(match outcome.settlement_diagnostic.take() {
                            Some(previous) => format!("{previous}; remove pending commit ticket: {error:#}"),
                            None => format!("remove pending commit ticket: {error:#}"),
                        });
                    outcome
                        .failures
                        .push(Arc::new(forge_git::GitError::external(
                            "remove pending Status commit ticket",
                            error,
                        )));
                }
            }
            sender.send_replace(Some(Arc::new(outcome)));
        });
        StatusOperationTicket(receiver).finish().await
    }

    async fn drain_mutations(&self, mutations: Arc<AsyncMutex<WorktreeMutations>>) {
        loop {
            let (intent, operation, targets, started) = {
                let mut state = mutations.lock().await;
                let Some(pending) = state.pending.front_mut() else {
                    state.running = false;
                    state.index.clear();
                    state.repository = None;
                    state.head = None;
                    return;
                };
                let Some(intent) = pending.intent.take() else {
                    return;
                };
                (
                    intent,
                    pending.operation,
                    pending.target.clone(),
                    pending.started,
                )
            };
            let outcome = match self.writer.submit(intent) {
                Ok(ticket) => match ticket.finish().await {
                    Ok(outcome) => outcome,
                    Err(error) => rejected(operation, &targets, "Git write failed", error),
                },
                Err(error) => rejected(operation, &targets, "Git write admission failed", error),
            };
            let mut state = mutations.lock().await;
            let Some(completed) = state.pending.pop_front() else {
                return;
            };
            let mut outcome = (*outcome).clone();
            outcome.target.extend(completed.omitted.clone());
            let head_changed = outcome
                .settled
                .as_ref()
                .is_some_and(|settled| state.head.as_ref() != Some(&settled.head));
            let mut diagnostic: Vec<_> = outcome
                .target
                .iter()
                .filter_map(|target| target.diagnostic.clone())
                .collect();
            diagnostic.extend(outcome.settlement_diagnostic.clone());
            diagnostic.extend(
                outcome
                    .failures
                    .iter()
                    .map(|failure| format!("{failure:#}")),
            );
            let mut affected: HashSet<_> = targets
                .iter()
                .map(|target| target.path_snapshot.change.path.clone())
                .collect();
            let completed_paths = completed_paths(&outcome.target);
            let settled_paths: HashMap<_, _> = outcome
                .settled
                .iter()
                .flat_map(|settled| &settled.path)
                .map(|record| (&record.change.path, record))
                .collect();
            // A whole-worktree command can observe paths that appeared after prediction.
            for record in settled_paths.values() {
                if affected.insert(record.change.path.clone()) {
                    state
                        .index
                        .confirmed
                        .insert(record.change.path.clone(), (*record).clone());
                }
            }
            for target in &targets {
                let path = &target.path_snapshot.change.path;
                let succeeded = completed_paths.contains(path);
                if succeeded {
                    let source = if let Some(edit) = &target.edit {
                        match edit.apply() {
                            Ok(applied) => Some(applied.after().clone()),
                            Err(error) => {
                                let error = crate::StatusError::from(error);
                                diagnostic.push(format!("apply completed Status edit: {error:#}"));
                                outcome
                                    .failures
                                    .push(Arc::new(forge_git::GitError::external(
                                        "apply completed Status edit",
                                        error,
                                    )));
                                None
                            }
                        }
                    } else {
                        target.source.as_ref().map(|source| {
                            if target.stage {
                                source.new_side().clone()
                            } else {
                                source.old().clone()
                            }
                        })
                    };
                    if let Some(source) = source {
                        state.index.confirmed_source.insert(path.clone(), source);
                    } else {
                        state.index.confirmed_source.remove(path);
                    }
                }
                if let Some(&actual) = settled_paths.get(path) {
                    state.index.confirmed.insert(path.clone(), actual.clone());
                } else if outcome.settled.is_some()
                    && let Some(mut path_snapshot) = state.index.confirmed.get(path).cloned()
                {
                    path_snapshot.change.staged = ChangeKind::Unchanged;
                    path_snapshot.change.unstaged = ChangeKind::Unchanged;
                    let (head, _) = object_state(&path_snapshot.change);
                    path_snapshot.change.state = PathState::Tracked {
                        head: head.clone(),
                        index: head.clone(),
                        relocation: None,
                    };
                    path_snapshot.change.worktree_mode = (head.mode != 0).then_some(head.mode);
                    state.index.confirmed.insert(path.clone(), path_snapshot);
                }
                if !succeeded && let Some(edit) = &target.edit {
                    match edit.apply().and_then(|applied| applied.inverse().apply()) {
                        Ok(inverse) => state.index.transition.push_back((path.clone(), inverse)),
                        Err(error) => {
                            let error = crate::StatusError::from(error);
                            diagnostic.push(format!("prepare Status inverse edit: {error:#}"));
                            outcome
                                .failures
                                .push(Arc::new(forge_git::GitError::external(
                                    "prepare Status inverse edit",
                                    error,
                                )));
                        }
                    }
                }
                if let Some(actual) = state.index.confirmed.get(path) {
                    let (_, index) = object_state(&actual.change);
                    if state.index.confirmed_source.get(path).is_some_and(|source| {
                        !source_matches(
                            source,
                            &index,
                            state
                                .repository
                                .as_ref()
                                .expect("mutation repository")
                                .object_hash(),
                        )
                    }) {
                        state.index.confirmed_source.remove(path);
                    }
                }
            }
            if head_changed {
                diagnostic.push(
                    "HEAD changed while staging. Queued selections require a fresh status view."
                        .into(),
                );
                if let Some(repository) = state.repository.clone() {
                    match repository.observe_inventory(&self.store).await {
                        Ok((observation, _)) => {
                            let documents: Vec<_> = self
                                .document
                                .lock()
                                .expect("status document lock")
                                .values()
                                .cloned()
                                .collect();
                            for handle in documents {
                                let document = handle.lock().await;
                                if document.repository.identity.worktree
                                    == repository.identity.worktree
                                {
                                    affected.extend(
                                        document.file.values().map(|file| file.record.path.clone()),
                                    );
                                }
                            }
                            affected.extend(
                                observation.path.iter().map(|path| path.change.path.clone()),
                            );
                            state.head = Some(observation.head.clone());
                            state.index.confirmed = observation
                                .path
                                .iter()
                                .map(|path| (path.change.path.clone(), path.clone()))
                                .collect();
                            state.index.clear_sources();
                        }
                        Err(error) => {
                            diagnostic
                                .push(format!("HEAD reconciliation requires refresh: {error:#}"));
                            outcome.failures.push(Arc::new(error));
                        }
                    }
                }
            }
            state.index.index_previews.clear();
            let mut pending = std::mem::take(&mut state.pending);
            for mut next in pending.drain(..) {
                affected.extend(
                    next.target
                        .iter()
                        .map(|target| target.path_snapshot.change.path.clone()),
                );
                let result = if outcome.settled.is_none() {
                    Err(crate::error::rejected!(
                        "repository state is unverified, refresh status before further writes"
                    ))
                } else if head_changed {
                    Err(crate::error::rejected!("HEAD changed after selection"))
                } else {
                    replay_pending(&mut state, &mut next)
                };
                if result.is_ok() && !next.target.is_empty() {
                    state.pending.push_back(next);
                    continue;
                }
                let mut cancelled = match result {
                    Ok(()) => WriteOutcome {
                        operation: next.operation,
                        target: Vec::new(),
                        affected: Vec::new(),
                        settled: outcome.settled.clone(),
                        settlement_diagnostic: None,
                        failures: Vec::new(),
                    },
                    Err(error) => (*rejected(
                        next.operation,
                        &next.target,
                        "queued action cancelled",
                        forge_git::GitError::external("status queue", error),
                    ))
                    .clone(),
                };
                cancelled.target.extend(next.omitted);
                let mut update = recovery_update(
                    &next.document,
                    next.operation.value(),
                    "settled",
                    cancelled
                        .target
                        .iter()
                        .filter_map(|target| target.diagnostic.clone())
                        .collect(),
                    next.started,
                );
                update.resync = false;
                let _ = self.mutation.event.send(Arc::new(update));
                drop(next.intent.take());
                self.writer.acknowledge(next.operation);
                next.outcome_sender.send_replace(Some(Arc::new(cancelled)));
            }
            match self
                .publish_mutation_updates(
                    &mut state,
                    &affected,
                    operation,
                    None,
                    diagnostic.clone(),
                    started,
                )
                .await
            {
                Ok(updates)
                    if updates
                        .iter()
                        .any(|update| update.document == completed.document) => {}
                result => {
                    if let Err(error) = result {
                        diagnostic.push(format!("Status reconciliation failed: {error:#}"));
                        outcome
                            .failures
                            .push(Arc::new(forge_git::GitError::external(
                                "reconcile Status views",
                                error,
                            )));
                    }
                    let mut update = recovery_update(
                        &completed.document,
                        operation.value(),
                        "settled",
                        diagnostic,
                        started,
                    );
                    update.resync = self.get(&completed.document).is_ok();
                    let _ = self.mutation.event.send(Arc::new(update));
                }
            }
            self.writer.acknowledge(operation);
            completed.outcome_sender.send_replace(Some(Arc::new(outcome)));
        }
    }
}

/// Check that the destination heading can reuse every base field except the untracked marker.
fn can_move_heading(
    old: &PathRecord,
    from: StatusSection,
    new: &PathRecord,
    to: StatusSection,
) -> bool {
    let fields = |record: &PathRecord, section| match section {
        StatusSection::Staged => (record.staged, record.staged_stats),
        StatusSection::Untracked => (ChangeKind::Added, record.unstaged_stats),
        _ => (record.unstaged, record.unstaged_stats),
    };
    let sole_destination = match (&new.state, to) {
        (PathState::Untracked, StatusSection::Untracked) => from == StatusSection::Staged,
        (PathState::Tracked { .. }, StatusSection::Unstaged) => {
            from == StatusSection::Staged
                && new.staged == ChangeKind::Unchanged
                && new.unstaged != ChangeKind::Unchanged
        }
        (PathState::Tracked { .. }, StatusSection::Staged) => {
            matches!(from, StatusSection::Unstaged | StatusSection::Untracked)
                && new.unstaged == ChangeKind::Unchanged
                && new.staged != ChangeKind::Unchanged
        }
        _ => false,
    };
    sole_destination
        && fields(old, from) == fields(new, to)
        && old.source_paths().eq(new.source_paths())
}

/// Move one ordered section into an empty destination without rebuilding the path inventory.
fn move_collapsed_section(
    doc: &mut StatusDocument,
    mutations: &WorktreeMutations,
    pending: &PendingMutation,
    hash: gix::hash::Kind,
) -> Result<Option<crate::StatusDelta>> {
    let targets = &pending.target;
    if doc.order.len() != targets.len()
        || targets.is_empty()
        || !doc.ignored.is_empty()
        || mutations.head.as_ref() != Some(&doc.displayed_head)
    {
        return Ok(None);
    }
    let stage = targets[0].stage;
    let (from, to) = if stage {
        (StatusSection::Unstaged, StatusSection::Staged)
    } else {
        (StatusSection::Staged, StatusSection::Unstaged)
    };
    // Validate the entire run before retiring any handles. Loaded sources need their diffs rebuilt.
    let mut prepared = Vec::with_capacity(targets.len());
    for (id, target) in doc.order.iter().zip(targets) {
        let file = &doc.file[id];
        if target.path_snapshot.change.path != file.record.path
            || target.stage != stage
            || crate::document::section_rank(file.section) != crate::document::section_rank(from)
            || file.body.is_some()
            || !matches!(file.source_state, crate::document::SourceLoadState::Deferred)
            || file.retained_bytes != 0
            || file.prepared.is_some()
            || file.source_view.is_some()
            || !file.published_targets.is_empty()
        {
            return Ok(None);
        }
        let index_preview = &mutations.index.index_previews[&file.record.path];
        let mut path_snapshot = index_preview.record(hash)?;
        // Resetting to HEAD gives the invisible staged side two identical sources.
        // Record its zero counts without submitting a diff for every unstaged file.
        for side in [StatusSection::Staged, StatusSection::Unstaged] {
            if let Some(pair) = index_preview.captured_sources(side) {
                if pair.old().identity() != pair.new_side().identity() {
                    return Ok(None);
                }
                let zero = LineStats::Exact {
                    added: 0,
                    deleted: 0,
                };
                if side == StatusSection::Staged {
                    path_snapshot.change.staged_stats = zero;
                } else {
                    path_snapshot.change.unstaged_stats = zero;
                }
            }
        }
        let section = if !stage && matches!(path_snapshot.change.state, PathState::Untracked) {
            StatusSection::Untracked
        } else {
            to
        };
        if !can_move_heading(&file.record, file.section, &path_snapshot.change, section) {
            return Ok(None);
        }
        index_preview.reuse_stage_count(file, &mut path_snapshot);
        prepared.push((path_snapshot, section, index_preview));
    }
    let mut delta = doc.empty_delta();
    delta.next = doc.revision.next()?;
    ensure!(
        u64::try_from(targets.len())? <= forge_buffer::MAX_COUNTER - doc.sequence,
        "status identity exhausted"
    );
    let before = SelectionVersion::capture(doc);
    let mut inserted = Vec::with_capacity(targets.len());
    for (slot, (path_snapshot, section, index_preview)) in doc.order.iter_mut().zip(prepared) {
        let mut file = doc.file.remove(slot).expect("prepared section file");
        doc.sequence += 1;
        delta.removed.push(file.id);
        let previous = file.id;
        file.id = doc.sequence;
        file.generation = 1;
        file.section = section;
        file.record = path_snapshot.change;
        file.stamp = path_snapshot.worktree;
        file.origin_stamp = path_snapshot.origin;
        file.index_preview = Some(index_preview.clone());
        file.source_statistics = None;
        file.filter_counts = None;
        file.worktree_count = path_snapshot.worktree_count;
        file.context_requested = false;
        file.diagnostic_rendered = false;
        if file.worktree_count.is_some() {
            delta.file.push(file.semantic());
        } else {
            delta.moved.push((previous, file.id, section));
        }
        inserted.push(file.id);
        *slot = file_target(file.id);
        doc.file.insert(slot.clone(), file);
    }
    delta.section_edit = vec![
        crate::protocol::SectionEdit {
            kind: from,
            start: 0,
            removed: targets.len(),
            file: Vec::new(),
        },
        crate::protocol::SectionEdit {
            kind: to,
            start: 0,
            removed: 0,
            file: inserted,
        },
    ];
    doc.pending = mutations
        .pending
        .iter()
        .map(|p| p.operation.value())
        .collect();
    delta.pending.clone_from(&doc.pending);
    doc.revision = delta.next;
    remember(doc, before);
    Ok(Some(delta))
}

/// Index confirmed successes without treating rejected or unstarted targets as completed.
fn completed_paths(targets: &[forge_git::writer::TargetOutcome]) -> HashSet<&RepositoryPath> {
    targets
        .iter()
        .filter(|target| target.state == WriteTargetState::Completed)
        .filter_map(|target| target.path.as_ref())
        .collect()
}

fn recovery_update(
    document: &DocumentId,
    operation_id: u64,
    phase: &'static str,
    diagnostic: Vec<String>,
    started: Instant,
) -> StatusUpdate {
    StatusUpdate {
        document: document.clone(),
        published_at: Instant::now(),
        delta: crate::StatusDelta {
            diff_view: None,
            moved: Vec::new(),
            document: document.clone(),
            base: DocumentRevision(0),
            next: DocumentRevision(0),
            removed: Vec::new(),
            file: Vec::new(),
            section: Vec::new(),
            section_edit: Vec::new(),
            pending: Vec::new(),
            head: None,
            context: None,
        },
        body: Vec::new(),
        operation_id,
        phase,
        origin: None,
        diagnostic,
        elapsed_us: started.elapsed().as_micros(),
        resync: true,
    }
}

fn preserve_identity(
    document: &mut StatusDocument,
    file: &mut FileTarget,
    previous: &SelectedSource,
    transition: &VecDeque<(RepositoryPath, AppliedEdit)>,
) -> Result<()> {
    let (Some(before), Some(after)) = (&previous.analysis, file.source_state.analysis()) else {
        return Ok(());
    };
    let direction = if file.section == StatusSection::Staged {
        EditDirection::Reverse
    } else {
        EditDirection::Forward
    };
    let destination = if direction == EditDirection::Reverse {
        after.source().new_side()
    } else {
        after.source().old()
    };
    let mut correspondence = HashMap::new();
    let mut failures = Vec::new();
    let mut next = Vec::new();
    for hunk in after.hunks() {
        match EditSelection::capture(after, &[hunk.id], direction) {
            Ok(selection) => next.push((hunk.id, selection)),
            Err(error) => failures.push(crate::StatusError::from(error)),
        }
    }
    for raw in before.hunks() {
        let selected = match EditSelection::capture(before, &[raw.id], direction) {
            Ok(selected) => selected,
            Err(error) => {
                failures.push(crate::StatusError::from(error));
                continue;
            }
        };
        let selected = match matching_rebase(selected, destination, &file.record.path, transition) {
            Ok(Some(selected)) => selected,
            Ok(None) => continue,
            Err(error) => {
                failures.push(error);
                continue;
            }
        };
        if selected.is_empty() {
            continue;
        }
        if let Some((next, _)) = next
            .iter()
            .find(|(_, candidate)| selected.same_edit(candidate))
        {
            correspondence.insert(raw.id, *next);
            if let Some(target) = previous.hunk.get(&raw.id) {
                Arc::make_mut(&mut file.hunk).insert(*next, target.clone());
                file.published_targets.push(target.clone());
                document.hunk.insert(
                    target.clone(),
                    crate::document::HunkTarget {
                        declaration: None,
                        file: file_target(file.id),
                        raw: vec![*next],
                    },
                );
            }
        }
    }
    let Some(source_view) = &file.source_view else {
        return crate::StatusError::combine(failures).map_or(Ok(()), Err);
    };
    for (index, group) in source_view.full_groups().enumerate() {
        for (identity, raw) in &previous.group {
            let mapped: Option<HashSet<_>> = raw
                .iter()
                .map(|raw| correspondence.get(raw).copied())
                .collect();
            if mapped.is_some_and(|mapped| {
                mapped.len() == group.raw_ids.len()
                    && group.raw_ids.iter().all(|raw| mapped.contains(raw))
            }) {
                file.group.insert(index, identity.clone());
                file.published_targets.push(identity.target.clone());
                document.hunk.insert(
                    identity.target.clone(),
                    crate::document::HunkTarget {
                        file: file_target(file.id),
                        raw: group.raw_ids.clone(),
                        declaration: None,
                    },
                );
                break;
            }
        }
    }
    crate::StatusError::combine(failures).map_or(Ok(()), Err)
}

fn replace_body_source(
    document: &mut StatusDocument,
    file: &mut FileTarget,
    analysis: AnalysisHandle,
    [old_syntax, new_syntax]: [Option<HighlightedSource>; 2],
) -> Result<()> {
    let previous_view = file.source_view.take();
    reset_body(document, file)?;
    let counts = analysis.line_counts();
    file.retain_statistics(LineStats::Exact {
        added: counts.added,
        deleted: counts.deleted,
    });
    file.old_syntax = old_syntax;
    file.new_syntax = new_syntax;
    file.source_view = Some(match previous_view {
        Some(previous) => previous.replace_source(
            analysis.clone(),
            file.old_syntax.clone(),
            file.new_syntax.clone(),
        ),
        None => forge_diff_view::source_diff::SourceDiffView::new(
            analysis.clone(),
            file.old_syntax.clone(),
            file.new_syntax.clone(),
            Default::default(),
        ),
    });
    file.source_state = crate::document::SourceLoadState::loaded(analysis);
    Ok(())
}

fn reset_body(document: &mut StatusDocument, file: &mut FileTarget) -> Result<()> {
    if file.body.is_some() {
        file.generation = file
            .generation
            .checked_add(1)
            .context("body generation exhausted")?;
    }
    document.retained_bytes = document.retained_bytes.saturating_sub(file.retained_bytes);
    file.retained_bytes = 0;
    file.body = None;
    file.source_view = None;
    file.source_statistics = None;
    file.filter_counts = None;
    file.hunk = Arc::default();
    file.published_targets.clear();
    file.group.clear();
    file.source_row.clear();
    file.changed_row = Arc::default();
    file.row_group = Arc::default();
    file.source_state = crate::document::SourceLoadState::Deferred;
    file.diagnostic_rendered = false;
    file.context_requested = false;
    document
        .hunk
        .retain(|_, hunk| hunk.file != file_target(file.id));
    Ok(())
}

fn rejected(
    operation: OperationId,
    target: &[MutationTarget],
    operation_name: &str,
    error: forge_git::GitError,
) -> Arc<WriteOutcome> {
    let error = Arc::new(error.context(operation_name));
    let diagnostic = format!("{error:#}");
    Arc::new(WriteOutcome {
        operation,
        target: target
            .iter()
            .map(|target| TargetOutcome {
                path: Some(target.path_snapshot.change.path.clone()),
                state: WriteTargetState::NotStarted,
                diagnostic: Some(diagnostic.clone()),
                exit_code: None,
            })
            .collect(),
        affected: target
            .iter()
            .map(|target| target.path_snapshot.change.path.clone())
            .collect(),
        settled: None,
        settlement_diagnostic: None,
        failures: vec![error],
    })
}

fn write_action(target: &[MutationTarget]) -> Result<GitWriteAction> {
    if let Some(first) = target.first()
        && target
            .iter()
            .all(|t| t.edit.is_none() && t.stage == first.stage)
    {
        let mut path = Vec::with_capacity(target.len());
        path.extend(target.iter().flat_map(|target| write_paths(&target.path_snapshot.change)));
        return Ok(if first.stage {
            GitWriteAction::Stage { path }
        } else {
            GitWriteAction::Unstage { path }
        });
    }
    let mut action = Vec::new();
    for target in target {
        let path = target.path_snapshot.change.path.clone();
        if let Some(selection) = &target.edit {
            let applied = selection.apply()?;
            let analysis =
                DocumentPair::Both(selection.before().clone(), applied.after().clone()).exact();
            let selected = analysis.hunks().iter().map(|hunk| hunk.id).collect();
            let before_exists = object_state(&target.path_snapshot.change).1.mode != 0;
            action.push(GitWriteAction::Patch {
                direction: PatchDirection::Index {
                    before_exists,
                    after_exists: target.after_exists,
                },
                target: PatchTarget {
                    scoped: None,
                    path,
                    analysis,
                    selected,
                },
            });
        } else {
            let path = write_paths(&target.path_snapshot.change).collect();
            action.push(if target.stage {
                GitWriteAction::Stage { path }
            } else {
                GitWriteAction::Unstage { path }
            });
        }
    }
    ensure!(
        !action.is_empty(),
        "status operation has no remaining changes"
    );
    Ok(if action.len() == 1 {
        action.pop().expect("one action")
    } else {
        GitWriteAction::Batch { action }
    })
}
