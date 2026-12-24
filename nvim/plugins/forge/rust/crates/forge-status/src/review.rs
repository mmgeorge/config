use std::{
    collections::{BTreeMap, HashMap},
    fs::{self, OpenOptions},
    path::{Path, PathBuf},
    sync::Arc,
};

use base64::{Engine, engine::general_purpose::STANDARD};
use forge_diff::{DiffVisibility, edit::EditDirection};
use forge_git::{
    RepositoryPath,
    repository::RepositoryState,
    revision::comparison::ComparisonObservation,
    snapshot::{PathSnapshot, PathRecord, PathState},
};
use forge_syntax::source::SourceVersion;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::{
    StatusDelta, StatusInput, StatusSection, StatusSelection, StatusService,
    document::StatusDocument,
    error::{Context, Result, bail, ensure},
    mutation::IndexPreview,
    selection::{SelectionUnit, SelectionVersion, resolve_position},
    protocol::{SectionEdit, file_target},
};

type ReviewPaths = HashMap<RepositoryPath, Arc<ReviewFile>>;
type SavedMarks = BTreeMap<String, SavedMark>;

#[derive(Clone, Eq, PartialEq, Deserialize, Serialize)]
struct ReviewIdentity {
    base: String,
    base_mode: u32,
    index: String,
    index_mode: u32,
    origin: Option<String>,
}

impl ReviewIdentity {
    fn new(record: &PathRecord) -> Result<Self> {
        let PathState::Tracked {
            head,
            index,
            relocation,
        } = &record.state
        else {
            bail!("branch review path has no captured index state");
        };
        Ok(Self {
            base: head.object.to_string(),
            base_mode: head.mode,
            index: index.object.to_string(),
            index_mode: index.mode,
            origin: relocation
                .as_ref()
                .map(|relocation| STANDARD.encode(relocation.origin.raw())),
        })
    }
}

#[derive(Clone, Eq, PartialEq, Deserialize, Serialize)]
struct SavedMark {
    identity: ReviewIdentity,
    intermediate: Option<Arc<str>>,
}

/// Identifies the saved progress and sources represented by one displayed path.
pub(crate) struct ReviewFile {
    original: PathSnapshot,
    worktree_source: PathRecord,
    saved: Option<SavedMark>,
    partial: Option<Arc<IndexPreview>>,
}

impl ReviewFile {
    pub(crate) fn worktree_stamp(&self) -> &forge_git::snapshot::WorktreeStamp {
        &self.original.worktree
    }

    pub(crate) fn worktree_source(&self) -> &PathRecord {
        &self.worktree_source
    }

    fn source_record(original: &PathRecord) -> PathRecord {
        let mut source = original.clone();
        if let PathState::Tracked { head, index, .. } = &mut source.state {
            source.worktree_mode = (index.mode != 0).then_some(index.mode);
            *index = head.clone();
        }
        source.unstaged = source.staged;
        source.staged = forge_git::snapshot::ChangeKind::Unchanged;
        source
    }

    /// Get the captured base and saved file identities before rebuilding the review.
    pub(crate) fn original_record(&self) -> &PathRecord {
        &self.original.change
    }

    fn index_snapshot(&self, hash: gix::hash::Kind) -> Result<PathSnapshot> {
        if let Some(partial) = &self.partial {
            return partial.record(hash);
        }
        let mut index_preview = self.original.clone();
        if self.saved.is_none() {
            // Move the heading to Unviewed without substituting a worktree source.
            std::mem::swap(&mut index_preview.change.staged, &mut index_preview.change.unstaged);
            std::mem::swap(
                &mut index_preview.change.staged_stats,
                &mut index_preview.change.unstaged_stats,
            );
            index_preview.analysis.swap(0, 1);
        }
        Ok(index_preview)
    }
}

impl StatusService {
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
            _ => bail!("invalid branch review action"),
        };
        let document_handle = self.get(&input.document)?;
        let mut document = document_handle.lock().await;
        ensure!(
            document
                .comparison
                .as_ref()
                .is_some_and(|view| view.worktree),
            "viewed state requires a branch index comparison"
        );
        resolve_position(&document, &input)?;
        let forge_git::snapshot::HeadState::Detached { target: base } = &document.displayed_head
        else {
            bail!("comparison has no resolved base");
        };
        let repository = Arc::clone(&document.repository);
        let generation = repository.generation();
        let checkout = document
            .comparison_checkout
            .as_deref()
            .context("comparison has no checkout")?;
        let destination_file = storage_path(&repository, *base, checkout);
        ensure!(
            current_checkout(&repository)? == checkout,
            "checkout changed; refresh the comparison"
        );
        let mut selected = HashMap::<_, crate::selection::ChangeSelection>::new();
        if let (crate::StatusLocation::File { id }, None) = (&input.location, &selection) {
            // A file heading doesn't need a copy of the loaded body's row and hunk targets.
            ensure!(
                document.file.contains_key(&file_target(*id)),
                "selected file expired"
            );
            selected.entry(*id).or_default().whole = true;
        } else {
            let version = SelectionVersion::for_input(&document, &input, selection.as_ref());
            if let Some(selection) = &selection {
                for location in &selection.target {
                    version.select(location, SelectionUnit::Line, &mut selected)?;
                }
            } else {
                version.select(&input.location, SelectionUnit::DisplayedHunk, &mut selected)?;
            }
        }

        let mut changes = HashMap::new();
        let mut expected = BTreeMap::new();
        for (id, selected) in selected {
            let file = &document.file[&file_target(id)];
            if file.section == destination {
                continue;
            }
            let path = &file.record.path;
            let key = STANDARD.encode(path.raw());
            let current = file
                .review
                .as_ref()
                .context("missing captured review file")?;
            let original = &current.original;
            let identity = ReviewIdentity::new(&original.change)?;
            expected.insert(key, (identity.clone(), current.saved.clone()));
            let (mark, partial) = if selected.whole {
                (
                    (destination == StatusSection::Staged).then_some(SavedMark {
                        identity,
                        intermediate: None,
                    }),
                    None,
                )
            } else {
                // Apply the existing status selection to the virtual index, not the Git index.
                let analysis = file
                    .source_state
                    .analysis()
                    .context("selected diff is no longer loaded")?;
                let (source, _) = crate::source::sources(
                    &self.store,
                    &repository,
                    current.worktree_source(),
                    StatusSection::Unstaged,
                )
                .await?;
                let visible_endpoint = if file.section == StatusSection::Staged {
                    (analysis.source().old(), source.old())
                } else {
                    (analysis.source().new_side(), source.new_side())
                };
                ensure!(
                    visible_endpoint.0.identity() == visible_endpoint.1.identity(),
                    "selected source changed; refresh the comparison"
                );
                let direction = if destination == StatusSection::Staged {
                    EditDirection::Forward
                } else {
                    EditDirection::Reverse
                };
                let comparison = file.source_view.as_ref().and_then(|view| view.comparison());
                let edit = selected
                    .capture(
                        analysis,
                        comparison.map(Arc::as_ref),
                        DiffVisibility::All,
                        direction,
                    )?
                    .context("selected review scope expired")?;
                if edit.is_empty() {
                    continue;
                }
                let cursor = edit.apply()?.after().clone();
                if cursor.identity() == source.old().identity() {
                    (None, None)
                } else {
                    let intermediate = (cursor.identity() != source.new_side().identity())
                        .then(|| Arc::from(cursor.text()));
                    let partial = intermediate.is_some().then(|| {
                        Arc::new(IndexPreview::review(original.clone(), source, cursor))
                    });
                    (
                        Some(SavedMark {
                            identity,
                            intermediate,
                        }),
                        partial,
                    )
                }
            };
            let next = Arc::new(ReviewFile {
                worktree_source: current.worktree_source.clone(),
                original: original.clone(),
                saved: mark,
                partial,
            });
            let index_preview = next.index_snapshot(repository.object_hash())?;
            changes.insert(path.clone(), (next, index_preview));
        }

        // Publish only after the sources have loaded and the changes have been prepared.
        document._admission.check()?;
        ensure!(
            repository.generation() == generation,
            "review source was invalidated"
        );
        let mut delta = document.empty_delta();
        if !changes.is_empty() {
            let revision = document.revision.next()?;
            let touched: Vec<_> = changes
                .iter()
                .map(|(path, (review, _))| (STANDARD.encode(path.raw()), Arc::clone(review)))
                .collect();
            let checkout = checkout.to_owned();
            tokio::task::spawn_blocking(move || {
                save(
                    &destination_file,
                    &expected,
                    touched
                        .iter()
                        .map(|(key, review)| (key.clone(), review.saved.clone())),
                    || {
                        verify_checkout_and_worktree(
                            &repository,
                            &checkout,
                            &touched,
                            &input.action,
                        )
                    },
                )
            })
            .await
            .map_err(|error| {
                crate::StatusError::external("save branch review progress", error)
            })??;
            let paths = changes.keys().collect::<std::collections::HashSet<_>>();
            let previous = document.affected_targets(&paths);
            if previous.len() == changes.len()
                && previous.iter().all(|id| {
                    let f = &document.file[id];
                    f.index_preview.is_none() && changes[&f.record.path].0.partial.is_none()
                })
            {
                move_complete(&mut document, &previous, &changes, destination, &mut delta);
            } else {
                let observation = changes
                    .values()
                    .map(|(_, path)| path.clone())
                    .collect::<Vec<_>>();
                let old_ids: Vec<_> = previous.iter().map(|id| document.file[id].id).collect();
                let (edits, targets) =
                    crate::reconcile::paths(&mut document, &previous, &observation)?;
                delta.section_edit = edits;
                delta.removed = old_ids
                    .into_iter()
                    .filter(|id| !document.file.contains_key(&file_target(*id)))
                    .collect();
                for target in targets {
                    let file = document
                        .file
                        .get_mut(&target)
                        .expect("reconciled review target");
                    let review = &changes[&file.record.path].0;
                    file.review = Some(Arc::clone(review));
                    file.index_preview = review.partial.clone();
                    delta.file.push(file.semantic());
                }
            }
            document.revision = revision;
            delta.next = revision;
        }
        document.input.insert(input.view, input.sequence);
        Ok(delta)
    }

    /// Restore saved progress for paths whose content still matches the comparison.
    pub(crate) async fn restore_review(
        &self,
        repository: &Arc<RepositoryState>,
        observation: &mut ComparisonObservation,
    ) -> Result<ReviewPaths> {
        let checkout = observation
            .checkout
            .as_deref()
            .context("comparison has no checkout")?;
        let marks = load(&storage_path(repository, observation.commit, checkout))?;
        let mut published = HashMap::new();
        for path_snapshot in &mut observation.path {
            let path = path_snapshot.change.path.clone();
            let mut mark = marks.get(&STANDARD.encode(path.raw()));
            if let Some(saved) = mark
                && saved.identity != ReviewIdentity::new(&path_snapshot.change)?
            {
                mark = None;
            }
            let partial =
                if let Some(intermediate) = mark.and_then(|mark| mark.intermediate.as_ref()) {
                    let (source, _) = crate::source::sources(
                        &self.store,
                        repository,
                        &ReviewFile::source_record(&path_snapshot.change),
                        StatusSection::Unstaged,
                    )
                    .await?;
                    let cursor = SourceVersion::new(
                        intermediate.as_bytes().to_vec(),
                        source.old().identity().representation,
                    )
                    .map_err(|error| {
                        crate::StatusError::external("load branch review source", error)
                    })?;
                    Some(Arc::new(IndexPreview::review(
                        path_snapshot.clone(),
                        source,
                        cursor,
                    )))
                } else {
                    None
                };
            let mark = Arc::new(ReviewFile {
                worktree_source: ReviewFile::source_record(&path_snapshot.change),
                original: path_snapshot.clone(),
                saved: mark.cloned(),
                partial,
            });
            *path_snapshot = mark.index_snapshot(repository.object_hash())?;
            published.insert(path, mark);
        }
        Ok(published)
    }
}

/// Attach restored source versions to the headings that represent them.
pub(crate) fn attach(document: &mut StatusDocument, mark: &ReviewPaths) {
    for file in document.file.values_mut() {
        file.review = mark.get(&file.record.path).cloned();
        file.index_preview = file.review.as_ref().and_then(|mark| mark.partial.clone());
    }
}

fn move_complete(
    doc: &mut StatusDocument,
    previous: &[forge_buffer::identity::TargetId],
    changes: &HashMap<RepositoryPath, (Arc<ReviewFile>, PathSnapshot)>,
    destination: StatusSection,
    delta: &mut StatusDelta,
) {
    // Splice coordinates refer to the caller's base revision, not the partially moved list.
    let mut edits = Vec::new();
    for id in previous {
        let file = &doc.file[id];
        let from = doc
            .path_position(file.section, &file.record.path)
            .expect("ordered review file");
        let to = doc
            .path_position(destination, &file.record.path)
            .expect_err("single review section");
        edits.push((from, to, id.clone()));
        delta.section_edit.push(SectionEdit {
            kind: file.section,
            start: from - doc.section_start(file.section),
            removed: 1,
            file: vec![],
        });
    }
    edits.sort_by_key(|(from, _, _)| *from);
    for (_, to, id) in &edits {
        delta.section_edit.push(SectionEdit {
            kind: destination,
            start: *to - doc.section_start(destination),
            removed: 0,
            file: vec![doc.file[id].id],
        });
    }
    delta
        .section_edit
        .sort_by_key(|edit| (crate::document::section_rank(edit.kind), edit.start));
    for (from, _, _) in edits.iter().rev() {
        doc.order.remove(*from);
    }
    for (_, _, id) in edits {
        let path = &doc.file[&id].record.path;
        let insert = doc
            .path_position(destination, path)
            .expect_err("vacant review destination");
        let (review, path_snapshot) = &changes[path];
        let file = doc.file.get_mut(&id).expect("review file");
        file.section = destination;
        file.record = path_snapshot.change.clone();
        file.review = Some(Arc::clone(review));
        if let Some(stats) = file.source_statistics {
            file.retain_statistics(stats);
        }
        delta.file.push(file.semantic());
        doc.order.insert(insert, id);
    }
}

fn storage_path(repository: &RepositoryState, base: gix::ObjectId, checkout: &str) -> PathBuf {
    let checkout = Sha256::digest(checkout.as_bytes());
    repository
        .identity
        .git_directory
        .join("forge-branch-review")
        .join(format!("{base}-{checkout:x}-index.json"))
}

fn current_checkout(repository: &RepositoryState) -> Result<String> {
    let local = gix::open(&repository.identity.git_directory)
        .map_err(|error| crate::StatusError::external("open branch review checkout", error))?;
    Ok(forge_git::revision::comparison::checkout_identity(&local)?)
}

fn verify_checkout_and_worktree(
    repository: &RepositoryState,
    checkout: &str,
    touched: &[(String, Arc<ReviewFile>)],
    action: &str,
) -> Result<()> {
    let local = gix::open(&repository.identity.git_directory)
        .map_err(|error| crate::StatusError::external("open branch review checkout", error))?;
    ensure!(
        forge_git::revision::comparison::checkout_identity(&local)? == checkout,
        "checkout changed, refresh the comparison"
    );
    let root = local.workdir().context("missing working tree")?;
    for (_, review) in touched {
        let record = review.original_record();
        let PathState::Tracked {
            index: captured, ..
        } = &record.state
        else {
            bail!("branch review path has no captured index state");
        };
        let (reason, current_stamp) = if captured.mode != 0 && captured.object.is_null() {
            ("missing_object_id", None)
        } else {
            let stamp = forge_git::snapshot::read_worktree_stamp(root, &record.path)?;
            if stamp == review.original.worktree {
                continue;
            }
            ("worktree_stamp_mismatch", Some(stamp))
        };
        tracing::error!(
            target: "forge::record",
            event_name = "status.review.worktree_rejected",
            operation = action,
            error_code = reason,
            "path={:?} checkout={checkout:?} mode={:o} object={} captured={:?} current={current_stamp:?}",
            record.path.display_label(), captured.mode, captured.object, review.original.worktree,
        );
        bail!("reviewed working file changed or is unavailable, refresh the comparison");
    }
    Ok(())
}

fn load(path: &Path) -> Result<SavedMarks> {
    let metadata = match fs::symlink_metadata(path) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(BTreeMap::new()),
        Err(error) => return Err(error.into()),
    };
    ensure!(
        metadata.is_file() && !metadata.file_type().is_symlink(),
        "branch review store is not a regular file"
    );
    serde_json::from_slice(&fs::read(path)?).context("invalid branch review progress")
}

fn save(
    path: &Path,
    expected: &BTreeMap<String, (ReviewIdentity, Option<SavedMark>)>,
    updates: impl IntoIterator<Item = (String, Option<SavedMark>)>,
    verify: impl FnOnce() -> Result<()>,
) -> Result<()> {
    let directory = path
        .parent()
        .context("branch review store has no directory")?;
    fs::create_dir_all(directory)?;
    let lock = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path.with_extension("lock"))?;
    lock.try_lock()
        .context("branch review progress update lock is held")?;
    let mut marks = load(path)?;
    for (key, mark) in updates {
        let (identity, prior) = &expected[&key];
        ensure!(
            marks.get(&key).filter(|saved| &saved.identity == identity) == prior.as_ref(),
            "branch review changed in another view; refresh the comparison"
        );
        if let Some(mark) = mark {
            marks.insert(key, mark);
        } else {
            marks.remove(&key);
        }
    }
    verify()?;
    crate::ignored::publish(path, &serde_json::to_vec(&marks)?)
}
