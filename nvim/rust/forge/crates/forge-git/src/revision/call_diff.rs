//! Immutable source namespaces for Call Diff.

use std::{collections::BTreeMap, sync::Arc};

use forge_syntax::{source::SourceVersion, syntax::SyntaxLanguage};
use gix::{
    ObjectId,
    index::entry::{Flags, Mode, Stage},
};

use crate::{
    content::{ContentRequest, ContentResult, ContentSource, SourceUnavailable, WorktreeConversion},
    error::{Context, Result, ensure},
    read_pool::ReadCancellation,
    repository::{RepositorySnapshot, RepositoryState},
    revision::comparison::checkout_identity,
    snapshot::{
        ChangeKind, HeadState, IndexStamp, PathState, WorktreeStamp, read_head, read_index_stamp,
        read_worktree_stamp,
    },
    store::RepositoryStore,
};

/// Pin both sides of a comparison for graph analysis and definition jumps.
pub struct Snapshot {
    /// Regular files from the resolved base commit, excluding conflicted paths.
    pub base: BTreeMap<String, ObjectId>,
    /// Regular files in the reviewed index, working tree or head commit.
    pub index: BTreeMap<String, ObjectId>,
    /// Pair old paths with new paths using Git evidence or a unique moved blob.
    pub renames: BTreeMap<String, String>,
    /// Paths whose contents could not participate in analysis.
    pub diagnostics: Vec<String>,
    store: Arc<RepositoryStore>,
    repository: Arc<RepositoryState>,
    identity: Identity,
}

impl Snapshot {
    /// Resolve repository-relative project paths against the active worktree.
    /// Bare comparisons use the Git directory as their virtual root.
    pub fn root(&self) -> &std::path::Path {
        let identity = &self.repository.identity;
        identity.worktree_root.as_deref().unwrap_or(&identity.git_directory)
    }

    /// Return the checkout captured by a working comparison, including unborn HEAD.
    pub fn status_head(&self) -> Option<&HeadState> {
        match &self.identity {
            Identity::Worktree { observed, .. } => Some(&observed.head),
            _ => None,
        }
    }

    /// Compare HEAD with the combined staged, unstaged and untracked sources.
    pub async fn status(
        store: Arc<RepositoryStore>,
        repository: Arc<RepositoryState>,
    ) -> Result<Self> {
        let mut observed = repository.comparison_snapshot(&store).await?;
        let worker = Arc::clone(&repository);
        let captured = store
            .read(Arc::clone(&repository), 0, move |mut local, cancellation| {
                local.objects.ignore_replacements = true;
                let mut files = Files::default();
                if let HeadState::Attached { target, .. } | HeadState::Detached { target } =
                    &observed.head
                {
                    files.base = commit_files(&local, *target, &mut files.diagnostics, &cancellation)?;
                }
                if observed.index.index.is_some() {
                    collect_index(
                        &local,
                        &mut files.base,
                        &mut files.index,
                        &mut files.diagnostics,
                        &cancellation,
                    )?;
                }
                let sources = files.overlay(&mut local, &worker, &observed, &cancellation)?;
                observed.path.retain(|entry| {
                    std::str::from_utf8(entry.change.path.raw()).is_ok_and(supported)
                });
                files.pair_moves();
                Ok((files, observed, sources))
            })
            .await?;
        let (files, observed, sources) = captured.value;
        Ok(Self {
            base: files.base,
            index: files.index,
            renames: files.renames,
            diagnostics: files.diagnostics,
            store,
            repository,
            identity: Identity::Worktree { observed: Arc::new(observed), sources },
        })
    }

    /// Compare two resolved commits without consulting the index or checkout.
    pub async fn commits(
        store: Arc<RepositoryStore>,
        repository: Arc<RepositoryState>,
        base: ObjectId,
        head: ObjectId,
    ) -> Result<Self> {
        let files = store
            .read(Arc::clone(&repository), 0, move |mut local, cancellation| {
                local.objects.ignore_replacements = true;
                let mut files = Files::default();
                files.base = commit_files(&local, base, &mut files.diagnostics, &cancellation)?;
                files.index = commit_files(&local, head, &mut files.diagnostics, &cancellation)?;
                files.pair_moves();
                Ok(files)
            })
            .await?
            .value;
        Ok(Self {
            base: files.base,
            index: files.index,
            renames: files.renames,
            diagnostics: files.diagnostics,
            store,
            repository,
            identity: Identity::Commits,
        })
    }

    /// Capture all paths, including dependencies outside a single-file review.
    pub async fn capture(
        store: Arc<RepositoryStore>,
        repository: Arc<RepositoryState>,
        commit: ObjectId,
        index_stamp: IndexStamp,
        checkout: String,
    ) -> Result<Self> {
        let identity = Arc::new(ComparisonIdentity {
            index_stamp,
            checkout,
        });
        let worker = Arc::clone(&identity);
        let captured = store
            .read(
                Arc::clone(&repository),
                worker.checkout.len(),
                move |mut local, cancellation| {
                    local.objects.ignore_replacements = true;
                    worker.verify(&local, &cancellation)?;
                    let mut index = BTreeMap::new();
                    let mut diagnostics = Vec::new();
                    let mut base = commit_files(&local, commit, &mut diagnostics, &cancellation)?;
                    if worker.index_stamp.index.is_some() {
                        collect_index(
                            &local,
                            &mut base,
                            &mut index,
                            &mut diagnostics,
                            &cancellation,
                        )?;
                    }
                    worker.verify(&local, &cancellation)?;
                    Ok((base, index, diagnostics))
                },
            )
            .await?;
        let (base, index, diagnostics) = captured.value;
        Ok(Self {
            base,
            index,
            diagnostics,
            store,
            repository,
            renames: BTreeMap::new(),
            identity: Identity::Branch(identity),
        })
    }

    /// Check the admitted index and checkout before publishing or following a link.
    pub async fn verify(&self) -> Result<()> {
        let identity = match &self.identity {
            Identity::Commits => return Ok(()),
            Identity::Worktree { observed, .. } => {
                let observed = Arc::clone(observed);
                self.store
                    .read(Arc::clone(&self.repository), 0, move |local, cancellation| {
                        let root = local.workdir().context("Status requires a worktree")?;
                        for entry in &observed.path {
                            cancellation.check()?;
                            ensure!(
                                read_worktree_stamp(root, &entry.change.path)? == entry.worktree,
                                "Working tree changed. Refresh to reload Call Diff."
                            );
                        }
                        ensure!(
                            read_head(&local)? == observed.head
                                && read_index_stamp(&local.index_path(), &mut || cancellation.check())?
                                    == observed.index,
                            "HEAD or index changed. Refresh to reload Call Diff."
                        );
                        Ok(())
                    })
                    .await?;
                return Ok(());
            }
            Identity::Branch(identity) => Arc::clone(identity),
        };
        self.store
            .read(Arc::clone(&self.repository), 0, move |local, cancellation| {
                identity.verify(&local, &cancellation)
            })
            .await?;
        Ok(())
    }

    /// Read canonical text by the blob ID captured for the requested side.
    pub async fn read(&self, blob: ObjectId) -> Result<SourceVersion> {
        if let Identity::Worktree { sources, .. } = &self.identity
            && let Some(source) = sources.get(&blob)
        {
            return Ok(source.clone());
        }
        let request = ContentRequest {
            source: ContentSource::Object(blob),
            expected: None,
        };
        match self.repository.content(&self.store, request).await?.value {
            ContentResult::Ready(content) => Ok(content.source),
            ContentResult::Failed(error) => Err(error),
            failure => {
                Err(SourceUnavailable(format!("Cannot read blob {blob}: {failure:?}")).into())
            }
        }
    }
}

enum Identity {
    Branch(Arc<ComparisonIdentity>),
    Worktree {
        observed: Arc<RepositorySnapshot>,
        sources: BTreeMap<ObjectId, SourceVersion>,
    },
    Commits,
}

struct ComparisonIdentity {
    index_stamp: IndexStamp,
    checkout: String,
}

impl ComparisonIdentity {
    fn verify(&self, local: &gix::Repository, cancellation: &ReadCancellation) -> Result<()> {
        let index = read_index_stamp(&local.index_path(), &mut || cancellation.check())?;
        ensure!(
            index == self.index_stamp && checkout_identity(local)? == self.checkout,
            "Branch comparison changed. Refresh to reload Call Diff."
        );
        Ok(())
    }
}

#[derive(Default)]
struct Files {
    base: BTreeMap<String, ObjectId>,
    index: BTreeMap<String, ObjectId>,
    renames: BTreeMap<String, String>,
    diagnostics: Vec<String>,
}

impl Files {
    /// Retain working bytes under their canonical Git hash without writing objects.
    fn overlay(
        &mut self,
        local: &mut gix::Repository,
        repository: &RepositoryState,
        observed: &RepositorySnapshot,
        cancellation: &ReadCancellation,
    ) -> Result<BTreeMap<ObjectId, SourceVersion>> {
        let mut sources = BTreeMap::new();
        for entry in &observed.path {
            cancellation.check()?;
            let change = &entry.change;
            let Ok(path) = std::str::from_utf8(change.path.raw()) else {
                self.diagnostics.push(format!("Non-UTF-8 working path {:?}", change.path.raw()));
                continue;
            };
            match &change.state {
                PathState::Conflict { .. } | PathState::Ignored => continue,
                PathState::Tracked { relocation, .. } => {
                    if let Some(moved) = relocation
                        && moved.kind == ChangeKind::Renamed
                        && let Ok(origin) = std::str::from_utf8(moved.origin.raw())
                    {
                        self.renames.insert(origin.to_owned(), path.to_owned());
                    }
                    // A staged deletion can have a newly created file at the same path.
                    if change.unstaged == ChangeKind::Unchanged
                        && change.staged != ChangeKind::Deleted
                    {
                        continue;
                    }
                }
                PathState::Untracked => {}
            }
            if !supported(path) {
                continue;
            }
            self.index.remove(path);
            if !matches!(entry.worktree, WorktreeStamp::File(_)) {
                continue;
            }
            let request = ContentRequest {
                source: ContentSource::Worktree {
                    path: change.path.clone(),
                    conversion: WorktreeConversion::GitCanonical,
                },
                expected: None,
            };
            let content = crate::content::acquire(local, repository, request, &mut || cancellation.check())?;
            match content {
                ContentResult::Ready(file) => {
                    let blob = gix::objs::compute_hash(
                        local.object_hash(),
                        gix::objs::Kind::Blob,
                        file.source.bytes(),
                    )?;
                    self.index.insert(path.to_owned(), blob);
                    sources.insert(blob, file.source);
                }
                failure => {
                    self.base.remove(path);
                    self.diagnostics.push(format!("Cannot read {path}: {failure:?}"));
                }
            }
        }
        Ok(sources)
    }

    /// Pair only unique exact moves when Git has no explicit rename evidence.
    fn pair_moves(&mut self) {
        self.renames.retain(|old, new| {
            self.base.contains_key(old) && self.index.contains_key(new) && !self.index.contains_key(old)
                && !project_metadata(old) && !project_metadata(new)
        });
        let mut removed = BTreeMap::new();
        for (path, blob) in &self.base {
            if !self.index.contains_key(path) && !self.renames.contains_key(path) && !project_metadata(path) {
                removed.entry(blob).and_modify(|item| *item = None).or_insert(Some(path));
            }
        }
        if removed.is_empty() {
            return;
        }
        let destinations: std::collections::BTreeSet<_> = self.renames.values().collect();
        let mut added = BTreeMap::new();
        for (path, blob) in &self.index {
            if removed.contains_key(blob) && !self.base.contains_key(path) && !destinations.contains(path)
                && !project_metadata(path)
            {
                added.entry(blob).and_modify(|item| *item = None).or_insert(Some(path));
            }
        }
        for (blob, path) in added {
            if let (Some(Some(old)), Some(new)) = (removed.remove(blob), path) {
                self.renames.insert(old.clone(), new.clone());
            }
        }
    }
}

/// Avoid retaining unrelated working files such as untracked binary assets.
fn supported(path: &str) -> bool {
    SyntaxLanguage::for_path(path).is_some_and(forge_syntax::syntax::call_graph::supported)
        || project_metadata(path)
}

/// Keep manifests and lockfiles at every workspace depth alongside source blobs.
fn project_metadata(path: &str) -> bool {
    let name = path.rsplit_once('/').map_or(path, |(_, name)| name);
    matches!(
        name,
        "Cargo.toml" | "Cargo.lock" | "package.json" | "package-lock.json"
            | "npm-shrinkwrap.json" | "pnpm-lock.yaml" | "yarn.lock"
    ) || (name.ends_with(".json") && (name.starts_with("tsconfig") || name.starts_with("jsconfig")))
}

/// Read regular files for a pinned commit on the current repository worker.
fn commit_files(
    local: &gix::Repository,
    commit: ObjectId,
    diagnostics: &mut Vec<String>,
    cancellation: &ReadCancellation,
) -> Result<BTreeMap<String, ObjectId>> {
    let tree = local.find_commit(commit)?.tree_id()?.detach();
    let mut files = BTreeMap::new();
    collect_tree(local, tree, String::new(), &mut files, diagnostics, cancellation)?;
    Ok(files)
}

/// Reopen the index because its mtime can stay unchanged across replacements.
fn collect_index(
    local: &gix::Repository,
    base: &mut BTreeMap<String, ObjectId>,
    index: &mut BTreeMap<String, ObjectId>,
    diagnostics: &mut Vec<String>,
    cancellation: &ReadCancellation,
) -> Result<()> {
    let entries = local.open_index()?;
    let mut conflict = None;
    for entry in entries.entries() {
        cancellation.check()?;
        let raw = entry.path(&entries);
        let Ok(path) = std::str::from_utf8(raw) else {
            diagnostics.push(format!("Non-UTF-8 index path {raw:?}"));
            continue;
        };
        if !entry.mode.is_sparse() && !supported(path) {
            continue;
        }
        if entry.stage() != Stage::Unconflicted {
            // A missing stage-zero entry for a conflict cannot establish a deletion.
            if conflict != Some(path) {
                conflict = Some(path);
                base.remove(path);
                diagnostics.push(format!("Unmerged index path {path}"));
            }
            continue;
        }
        if entry.flags.contains(Flags::INTENT_TO_ADD) {
            continue;
        }
        if entry.mode.is_sparse() {
            collect_tree(
                local,
                entry.id,
                path.to_owned(),
                index,
                diagnostics,
                cancellation,
            )?;
        } else if matches!(entry.mode, Mode::FILE | Mode::FILE_EXECUTABLE) {
            index.insert(path.to_owned(), entry.id);
        }
    }
    Ok(())
}

/// Walk directory objects directly, including the subtrees of sparse index entries.
fn collect_tree(
    local: &gix::Repository,
    root: ObjectId,
    prefix: String,
    files: &mut BTreeMap<String, ObjectId>,
    diagnostics: &mut Vec<String>,
    cancellation: &ReadCancellation,
) -> Result<()> {
    let mut pending = vec![(root, prefix)];
    while let Some((id, prefix)) = pending.pop() {
        cancellation.check()?;
        let tree = local.find_tree(id)?;
        for entry in tree.iter() {
            cancellation.check()?;
            let entry = entry?;
            let Ok(name) = std::str::from_utf8(entry.filename()) else {
                diagnostics.push(format!("Non-UTF-8 tree path {prefix}{:?}", entry.filename()));
                continue;
            };
            if entry.mode().is_tree() {
                pending.push((entry.object_id(), format!("{prefix}{name}/")));
            } else if entry.mode().is_blob() && supported(name) {
                files.insert(format!("{prefix}{name}"), entry.object_id());
            }
        }
    }
    Ok(())
}
