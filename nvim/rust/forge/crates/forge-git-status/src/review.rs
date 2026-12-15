use std::{
    collections::{BTreeMap, HashMap},
    fs::{self, OpenOptions},
    path::{Path, PathBuf},
    sync::Arc,
};

use base64::{Engine, engine::general_purpose::STANDARD};
use forge_diff::{edit::EditDirection, visibility::DiffVisibility};
use forge_git::{
    RepositoryPath,
    content::{ContentRequest, ContentResult, ContentSource, WorktreeConversion},
    repository::RepositoryState,
    revision::comparison::ComparisonObservation,
    snapshot::{ChangeKind, ObservedPath, PathState},
};
use forge_syntax::source::SourceVersion;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::{
    StatusInput, StatusSection, StatusSelection, StatusService, StatusSnapshot,
    document::StatusDocument,
    error::{Context, Result, bail, ensure},
    mutation::{ProjectedIndex, SelectionUnit, SelectionVersion},
    protocol::file_target,
    selection::observed,
    service::resolve_position,
};

type ReviewPaths = HashMap<RepositoryPath, Arc<ReviewFile>>;

#[derive(Clone, Copy, Eq, PartialEq, Deserialize, Serialize)]
enum WorktreeIdentity {
    Bytes([u8; 32]),
    Missing,
}

#[derive(Clone, Eq, PartialEq, Deserialize, Serialize)]
struct SavedMark {
    worktree: WorktreeIdentity,
    mode: Option<u32>,
    intermediate: Option<Arc<str>>,
}

type SavedMarks = BTreeMap<String, SavedMark>;

/// Identifies the saved progress and sources represented by one displayed path.
pub(crate) struct ReviewFile {
    original: ObservedPath,
    saved: SavedMark,
    partial: Option<Arc<ProjectedIndex>>,
}

impl ReviewFile {
    /// Get the original comparison record when the entire path is viewed.
    pub(crate) fn whole_record(&self) -> Option<&forge_git::snapshot::PathRecord> {
        self.partial.is_none().then_some(&self.original.change)
    }

    fn project(&self, hash: gix::hash::Kind, original: &ObservedPath) -> Result<ObservedPath> {
        if let Some(partial) = &self.partial {
            return partial.record(hash);
        }
        let mut projected = original.clone();
        projected.change.staged = projected.change.unstaged;
        projected.change.staged_stats = projected.change.unstaged_stats;
        projected.change.unstaged = ChangeKind::Unchanged;
        projected.analysis = Default::default();
        if let PathState::Tracked { index, .. } = &mut projected.change.state {
            index.mode = projected.change.worktree_mode.unwrap_or(0);
            index.object = match self.saved.worktree {
                WorktreeIdentity::Bytes(identity) => {
                    gix::objs::compute_hash(hash, gix::objs::Kind::Blob, &identity)?
                }
                WorktreeIdentity::Missing => gix::ObjectId::null(hash),
            };
        }
        Ok(projected)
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
    ) -> Result<StatusSnapshot> {
        let destination = match input.action.as_str() {
            "viewed" => StatusSection::Staged,
            "unviewed" => StatusSection::Unstaged,
            _ => bail!("invalid branch review action"),
        };
        let owner = self.get(&input.document)?;
        let mut document = owner.lock().await;
        ensure!(
            document
                .comparison
                .as_ref()
                .is_some_and(|view| view.worktree),
            "viewed state requires a worktree comparison"
        );
        resolve_position(&document, &input)?;
        let forge_git::snapshot::HeadState::Detached { target: base } = &document.observed_head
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
        let version = SelectionVersion::for_input(&document, &input, selection.as_ref());
        let mut selected = HashMap::new();
        if let Some(selection) = &selection {
            for location in &selection.target {
                version.select(location, SelectionUnit::Line, &mut selected)?;
            }
        } else {
            version.select(&input.location, SelectionUnit::DisplayedHunk, &mut selected)?;
        }

        let saved = load(&destination_file)?;
        let mut changes = HashMap::new();
        for (id, selected) in selected {
            let file = &document.file[&file_target(id)];
            if file.section == destination {
                continue;
            }
            let path = &file.record.path;
            let key = STANDARD.encode(path.raw());
            let current = file.review.as_ref();
            let original = current.map_or_else(|| observed(file), |mark| mark.original.clone());
            let worktree = self.review_worktree_identity(&repository, path).await?;
            ensure!(
                current.is_none_or(|mark| mark.saved.worktree == worktree),
                "reviewed file changed; refresh the comparison"
            );
            let persisted = saved.get(&key).filter(|mark| {
                mark.worktree == worktree && mark.mode == original.change.worktree_mode
            });
            ensure!(
                persisted == current.map(|mark| &mark.saved),
                "branch review changed in another view; refresh the comparison"
            );
            let mode = original.change.worktree_mode;
            let mark = if selected.whole {
                (destination == StatusSection::Staged).then(|| {
                    Arc::new(ReviewFile {
                        original: original.clone(),
                        saved: SavedMark {
                            worktree,
                            mode,
                            intermediate: None,
                        },
                        partial: None,
                    })
                })
            } else {
                // Apply the existing status selection to the virtual index, not the Git index.
                let analysis = file
                    .projection
                    .analysis()
                    .context("selected diff is no longer loaded")?;
                let (source, _) = crate::source::sources(
                    &self.store,
                    &repository,
                    &original.change,
                    StatusSection::Unstaged,
                )
                .await?;
                let visible_endpoint = if file.section == StatusSection::Staged {
                    (&analysis.source().old, &source.old)
                } else {
                    (&analysis.source().new, &source.new)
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
                if cursor.identity() == source.old.identity() {
                    None
                } else {
                    let intermediate = (cursor.identity() != source.new.identity())
                        .then(|| Arc::from(cursor.text()));
                    let partial = intermediate.is_some().then(|| {
                        Arc::new(ProjectedIndex::review(original.clone(), source, cursor))
                    });
                    Some(Arc::new(ReviewFile {
                        original: original.clone(),
                        saved: SavedMark {
                            worktree,
                            mode,
                            intermediate,
                        },
                        partial,
                    }))
                }
            };
            let projected = match &mark {
                Some(mark) => mark.project(repository.object_hash(), &original)?,
                None => original,
            };
            changes.insert(path.clone(), (mark, projected));
        }

        // Publish only after all source reads and projections succeed.
        document._admission.check()?;
        ensure!(
            repository.generation() == generation,
            "review source was invalidated"
        );
        if !changes.is_empty() {
            let revision = document.revision.next()?;
            let updated: Vec<_> = changes
                .iter()
                .map(|(path, (mark, _))| {
                    (
                        STANDARD.encode(path.raw()),
                        mark.as_ref().map(|mark| mark.saved.clone()),
                    )
                })
                .collect();
            let checkout = checkout.to_owned();
            tokio::task::spawn_blocking(move || {
                save(&destination_file, &saved, updated, || {
                    ensure!(
                        current_checkout(&repository)? == checkout,
                        "checkout changed; refresh the comparison"
                    );
                    Ok(())
                })
            })
            .await
            .map_err(|error| {
                crate::StatusError::external("save branch review progress", error)
            })??;
            let paths = changes.keys().collect::<std::collections::HashSet<_>>();
            let previous = document.affected_targets(&paths);
            let observation = changes
                .values()
                .map(|(_, path)| path.clone())
                .collect::<Vec<_>>();
            let (_, targets) = crate::reconcile::paths(&mut document, &previous, &observation)?;
            for target in targets {
                let file = document
                    .file
                    .get_mut(&target)
                    .expect("reconciled review target");
                file.review = changes[&file.record.path].0.clone();
                file.projected = file.review.as_ref().and_then(|mark| mark.partial.clone());
            }
            document.revision = revision;
        }
        document.input.insert(input.view, input.sequence);
        Ok(document.snapshot())
    }

    /// Restore saved progress for paths whose content still matches the comparison.
    pub(crate) async fn project_review(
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
        for observed in &mut observation.path {
            let path = observed.change.path.clone();
            let Some(mark) = marks.get(&STANDARD.encode(path.raw())) else {
                continue;
            };
            if mark.mode != observed.change.worktree_mode
                || mark.worktree != self.review_worktree_identity(repository, &path).await?
            {
                continue;
            }
            let partial = if let Some(intermediate) = &mark.intermediate {
                let (source, _) = crate::source::sources(
                    &self.store,
                    repository,
                    &observed.change,
                    StatusSection::Unstaged,
                )
                .await?;
                let cursor = SourceVersion::new(
                    intermediate.as_bytes().to_vec(),
                    source.old.identity().representation,
                )
                .map_err(|error| {
                    crate::StatusError::external("load branch review source", error)
                })?;
                Some(Arc::new(ProjectedIndex::review(
                    observed.clone(),
                    source,
                    cursor,
                )))
            } else {
                None
            };
            let mark = Arc::new(ReviewFile {
                original: observed.clone(),
                saved: mark.clone(),
                partial,
            });
            *observed = mark.project(repository.object_hash(), observed)?;
            published.insert(path, mark);
        }
        Ok(published)
    }

    async fn review_worktree_identity(
        &self,
        repository: &Arc<RepositoryState>,
        path: &RepositoryPath,
    ) -> Result<WorktreeIdentity> {
        let acquired = repository
            .content_with_identity(
                &self.store,
                ContentRequest {
                    source: ContentSource::Worktree {
                        path: path.clone(),
                        conversion: WorktreeConversion::Raw,
                    },
                    expected: None,
                },
            )
            .await?
            .value;
        if let Some(identity) = acquired.identity {
            return Ok(WorktreeIdentity::Bytes(identity.content_hash));
        }
        if matches!(acquired.content, ContentResult::Missing) {
            return Ok(WorktreeIdentity::Missing);
        }
        if let ContentResult::Failed(error) = acquired.content {
            return Err(error.into());
        }
        bail!("reviewed file has no verifiable worktree bytes")
    }
}

/// Attach restored source versions to the headings that represent them.
pub(crate) fn attach(document: &mut StatusDocument, mark: &ReviewPaths) {
    for file in document.file.values_mut() {
        file.review = mark.get(&file.record.path).cloned();
        file.projected = file.review.as_ref().and_then(|mark| mark.partial.clone());
    }
}

fn storage_path(repository: &RepositoryState, base: gix::ObjectId, checkout: &str) -> PathBuf {
    let checkout = Sha256::digest(checkout.as_bytes());
    repository
        .identity
        .git_directory
        .join("forge-branch-review")
        .join(format!("{base}-{checkout:x}.json"))
}

fn current_checkout(repository: &RepositoryState) -> Result<String> {
    let local = gix::open(&repository.identity.git_directory)
        .map_err(|error| crate::StatusError::external("open branch review checkout", error))?;
    Ok(forge_git::revision::comparison::checkout_identity(&local)?)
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
    expected: &SavedMarks,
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
        .context("another owner is updating branch review progress")?;
    let mut marks = load(path)?;
    for (key, mark) in updates {
        ensure!(
            marks.get(&key) == expected.get(&key),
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
