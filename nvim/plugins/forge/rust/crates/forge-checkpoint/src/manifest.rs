use crate::error::{Context, Result};
use crate::objects::ObjectStore;
use forge_git::checkpoint::{BaseFile, CheckoutRule};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
};

type ResolvedFileMap = BTreeMap<String, ResolvedFile>;

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Stores one override relative to the checkpoint's existing Git tree.
pub struct CheckpointFile {
    /// Repository-relative path.
    pub path: String,
    /// Immutable Forge content identity.
    pub object_id: String,
    /// File kind and executable mode using Git's representation.
    pub mode: u32,
    /// Windows directory link kind, absent from Git modes and older checkpoints.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub directory_link: bool,
}

impl CheckpointFile {
    pub(super) fn identity(&self) -> (&str, u32, bool) {
        (&self.object_id, self.mode, self.directory_link)
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Retains a Git baseline and complete overrides without changing Git history or staging.
pub struct CheckpointRecord {
    /// Immutable record identity, independent of capture time and staging.
    pub id: String,
    /// Session that owns this record.
    pub session_id: String,
    /// Canonical working-tree root.
    pub workspace: String,
    /// Commit at capture time, or UNBORN.
    pub head: String,
    /// Existing root tree, absent for an unborn repository.
    pub tree: Option<String>,
    /// Forge-owned Git storage and physical-file overrides backed by native blob identities.
    pub retained: Option<RetainedSources>,
    /// Changed or new file contents only.
    pub file: Vec<CheckpointFile>,
    /// Baseline paths absent from this checkpoint.
    pub deleted: Vec<String>,
    /// Non-default checkout conversion sampled for baseline paths.
    pub checkout: BTreeMap<String, CheckoutRule>,
    /// LFS paths, binary files detected during raw capture, locked sources and special files.
    #[serde(default)]
    pub excluded: BTreeSet<String>,
    /// Time at which capture completed.
    pub created_at_ms: i64,
}

/// Resolves native objects independently of live refs, index entries, and Git pruning.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RetainedSources {
    /// Leased object repository for the tree and all referenced blobs.
    pub repository: PathBuf,
    /// Git-backed overrides, with their physical mode and checkout recipe.
    pub files: BTreeMap<String, BaseFile>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub(super) enum Content {
    Stored(String),
    Git(BaseFile),
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub(super) struct ResolvedFile {
    pub source: Content,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub directory_link: bool,
    pub mode: u32,
}

impl CheckpointRecord {
    /// Find worktree paths to compare with this checkpoint without capturing new objects.
    pub fn worktree_paths_to_compare(
        &self,
        workspace: &Path,
        data_root: &Path,
    ) -> Result<BTreeSet<String>> {
        let mut paths: BTreeSet<_> = self.file.iter().map(|file| file.path.clone()).collect();
        paths.extend(self.deleted.iter().cloned());
        if let Some(retained) = &self.retained {
            paths.extend(retained.files.keys().cloned());
            let signature = forge_git::checkpoint::signature(workspace, &mut || Ok(()))?;
            let sources =
                forge_git::checkpoint::sources(workspace, &signature, &mut || Ok(()))?;
            paths.extend(sources.capture_paths);
            paths.extend(sources.missing);
            if self.tree != sources.tree {
                let previous =
                    forge_git::checkpoint::tree_files(self.git_root(), self.tree.as_deref())?;
                for path in previous.keys().chain(sources.base.keys()) {
                    if previous.get(path).map(|file| (&file.object_id, file.mode))
                        != sources
                            .base
                            .get(path)
                            .map(|file| (&file.object_id, file.mode))
                    {
                        paths.insert(path.clone());
                    }
                }
            }
            paths.retain(|path| !sources.excluded.contains(path));
        } else {
            let workspace = dunce::canonicalize(workspace)?;
            let data_root = dunce::canonicalize(data_root)?;
            let mut directories = vec![workspace.clone()];
            while let Some(directory) = directories.pop() {
                for entry in std::fs::read_dir(directory)? {
                    let entry = entry?;
                    let path = entry.path();
                    if path == data_root || entry.file_name() == ".git" {
                        continue;
                    }
                    let kind = entry.file_type()?;
                    if kind.is_dir() {
                        directories.push(path);
                    } else if kind.is_file() || kind.is_symlink() {
                        let relative = path.strip_prefix(&workspace)?;
                        let relative = relative.to_str().context("worktree path is not UTF-8")?;
                        paths.insert(relative.replace('\\', "/"));
                    }
                }
            }
        }
        paths.retain(|path| !self.excluded.contains(path));
        Ok(paths)
    }

    /// Locate the repository that owns this record's immutable Git sources.
    pub(super) fn git_root(&self) -> &Path {
        self.retained
            .as_ref()
            .map_or_else(|| Path::new(&self.workspace), |r| r.repository.as_path())
    }

    /// Select changed paths using content identities without loading whole file contents.
    pub fn changed_paths(&self, other: &Self) -> Result<Vec<String>> {
        let (before, after) = self.resolve_pair(other)?;
        self.compare_paths(other, &before, &after)
    }

    /// Compare only retained evidence, independent of the current worktree's attributes.
    pub fn captured_changes(&self, other: &Self) -> Result<Vec<String>> {
        let mut before = self.resolved_metadata()?;
        let mut after = other.resolved_metadata()?;
        before.retain(|path, _| !other.excluded.contains(path));
        after.retain(|path, _| !self.excluded.contains(path));
        self.compare_paths(other, &before, &after)
    }

    fn compare_paths(
        &self,
        other: &Self,
        before: &ResolvedFileMap,
        after: &ResolvedFileMap,
    ) -> Result<Vec<String>> {
        let mut changed = Vec::new();
        for path in before.keys().chain(after.keys()).collect::<BTreeSet<_>>() {
            let left = before.get(path);
            let right = after.get(path);
            if left == right {
                continue;
            }
            if let (Some(left), Some(right)) = (left, right)
                && left.mode == right.mode
                && left.directory_link == right.directory_link
                && left.digest(self.git_root())? == right.digest(other.git_root())?
            {
                continue;
            }
            changed.push(path.clone());
        }
        Ok(changed)
    }

    pub(super) fn resolve_pair(&self, other: &Self) -> Result<(ResolvedFileMap, ResolvedFileMap)> {
        let mut before = self.resolved_metadata()?;
        let mut after = other.resolved_metadata()?;
        let paths = before.keys().chain(after.keys()).cloned().collect();
        let mut excluded = forge_git::checkpoint::lfs_paths(Path::new(&self.workspace), &paths)?;
        if self.workspace != other.workspace {
            excluded.extend(forge_git::checkpoint::lfs_paths(
                Path::new(&other.workspace),
                &paths,
            )?);
        }
        before.retain(|path, _| !other.excluded.contains(path) && !excluded.contains(path));
        after.retain(|path, _| !self.excluded.contains(path) && !excluded.contains(path));
        Ok((before, after))
    }

    fn resolved_metadata(&self) -> Result<ResolvedFileMap> {
        let mut files = forge_git::checkpoint::tree_files(self.git_root(), self.tree.as_deref())?
            .into_iter()
            .map(|(path, mut file)| {
                file.checkout = self.checkout.get(&path).cloned().unwrap_or_default();
                let mode = file.mode;
                (
                    path,
                    ResolvedFile {
                        source: Content::Git(file),
                        directory_link: false,
                        mode,
                    },
                )
            })
            .collect::<BTreeMap<_, _>>();
        for path in &self.deleted {
            files.remove(path);
        }
        for file in &self.file {
            files.insert(
                file.path.clone(),
                ResolvedFile {
                    source: Content::Stored(file.object_id.clone()),
                    directory_link: file.directory_link,
                    mode: file.mode,
                },
            );
        }
        if let Some(retained) = &self.retained {
            for (path, file) in &retained.files {
                files.insert(
                    path.clone(),
                    ResolvedFile {
                        source: Content::Git(file.clone()),
                        directory_link: false,
                        mode: file.mode,
                    },
                );
            }
        }
        files.retain(|path, _| !self.excluded.contains(path));
        Ok(files)
    }

    /// Compares resolved content independently of session IDs, Git history, and staging.
    pub fn equivalent(&self, other: &Self, objects: &ObjectStore) -> Result<bool> {
        let (left, right) = self.resolve_pair(other)?;
        if !left.keys().eq(right.keys()) {
            return Ok(false);
        }
        for (path, file) in &left {
            let other_file = &right[path];
            if file.mode != other_file.mode || file.directory_link != other_file.directory_link {
                return Ok(false);
            }
            if file == other_file {
                continue;
            }
            let identity = |file: &ResolvedFile, root: &Path| -> Result<String> {
                match &file.source {
                    Content::Stored(identity) => Ok(identity.clone()),
                    Content::Git(base) => objects.baseline_identity(root, base),
                }
            };
            if identity(file, self.git_root())? != identity(other_file, other.git_root())? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Retrieves one captured source, including clean files supplied by the Git baseline.
    pub fn read(&self, objects: &ObjectStore, path: &str) -> Result<Option<Vec<u8>>> {
        if self.excluded.contains(path)
            || forge_git::checkpoint::lfs_paths(
                Path::new(&self.workspace),
                &BTreeSet::from([path.to_owned()]),
            )?
            .contains(path)
        {
            return Ok(None);
        }
        Ok(self.captured_file(objects, path)?.map(|(_, bytes)| bytes))
    }

    /// Load a captured mode and working bytes without consulting the live checkout.
    /// Exclusion means the original is unknown, so it cannot establish a creation.
    pub fn captured_file(&self, objects: &ObjectStore, path: &str) -> Result<Option<(u32, Vec<u8>)>> {
        if self.excluded.contains(path) {
            return Err(crate::CheckpointError::Rejected(format!("excluded checkpoint path: {path}")));
        }
        if let Some(file) = self.file.iter().find(|file| file.path == path) {
            return Ok(Some((file.mode, objects.get(&file.object_id)?)));
        }
        if let Some(source) = self.retained.as_ref().and_then(|r| r.files.get(path)) {
            return Ok(Some((source.mode, forge_git::checkpoint::read_blob(self.git_root(), source)?)));
        }
        if self.deleted.iter().any(|deleted| deleted == path) {
            return Ok(None);
        }
        let Some(mut file) =
            forge_git::checkpoint::tree_file(self.git_root(), self.tree.as_deref(), path)?
        else {
            return Ok(None);
        };
        file.checkout = self.checkout.get(path).cloned().unwrap_or_default();
        Ok(Some((file.mode, forge_git::checkpoint::read_blob(self.git_root(), &file)?)))
    }
}

impl ResolvedFile {
    /// Compare content rather than its storage representation without retaining blob-sized buffers.
    fn digest(&self, root: &Path) -> Result<String> {
        use sha2::{Digest, Sha256};
        match &self.source {
            Content::Stored(identity) => Ok(identity.clone()),
            Content::Git(file) if file.mode == 0o160000 => {
                Ok(crate::digest(file.object_id.as_bytes()))
            }
            Content::Git(file) => {
                let mut digest = Sha256::new();
                forge_git::checkpoint::write_blob(root, file, &mut digest)?;
                Ok(hex::encode(digest.finalize()))
            }
        }
    }
    pub(super) fn read(&self, objects: &ObjectStore, root: &Path) -> Result<Vec<u8>> {
        match &self.source {
            Content::Stored(identity) => objects.get(identity),
            Content::Git(file) if file.mode == 0o160000 => {
                Ok(format!("Subproject commit {}\n", file.object_id).into_bytes())
            }
            Content::Git(file) => forge_git::checkpoint::read_blob(root, file)
                .context("checkpoint baseline content is unavailable"),
        }
    }
}
