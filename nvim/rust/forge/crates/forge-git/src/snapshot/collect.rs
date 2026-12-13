use std::{
    collections::HashMap,
    ffi::OsString,
    fs::{self, File, Metadata},
    io::{self, Read, Seek, SeekFrom},
    path::{Path, PathBuf},
    time::{Instant, SystemTime},
};

use crate::error::{Context, Result, ensure};

use crate::{
    RepositoryIdentity, RepositoryPath,
    reader::{StatusEnumeration, StatusReader},
    validate_path,
};

use super::{ObservationTiming, PathRecord};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum HeadState {
    Unborn {
        reference: Vec<u8>,
    },
    Attached {
        reference: Vec<u8>,
        target: gix::ObjectId,
    },
    Detached {
        target: gix::ObjectId,
    },
}

#[derive(Clone, Debug, Eq, PartialEq)]
/// Detects ordinary filesystem changes without claiming to identify exact content bytes.
pub struct MetadataStamp {
    pub length: u64,
    pub modified: SystemTime,
    pub created: Option<SystemTime>,
    pub readonly: bool,
    #[cfg(unix)]
    pub device: u64,
    #[cfg(unix)]
    pub inode: u64,
    #[cfg(unix)]
    pub changed_seconds: i64,
    #[cfg(unix)]
    pub changed_nanoseconds: i64,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum WorktreeStamp {
    Unobserved,
    Missing,
    File(MetadataStamp),
    Directory(MetadataStamp),
    Symlink {
        metadata: MetadataStamp,
        target: PathBuf,
    },
    Other(MetadataStamp),
}

#[derive(Clone, Debug, Eq, PartialEq)]
/// Reuses the stored Git checksum without rereading index contents.
pub struct IndexFileStamp {
    pub name: OsString,
    pub length: u64,
    pub checksum_tail: Vec<u8>,
    pub modified_without_checksum: Option<SystemTime>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
/// Include the main index and every shared-index backing file in its directory.
pub struct IndexStamp {
    pub index: Option<IndexFileStamp>,
    pub shared: Vec<IndexFileStamp>,
}

#[derive(Clone, Debug)]
pub struct ObservedPath {
    pub change: PathRecord,
    pub worktree: WorktreeStamp,
    pub origin: Option<WorktreeStamp>,
    pub analysis: [Option<super::PreparedAnalysis>; 2],
    pub worktree_count: Option<super::WorktreeLineCount>,
}

impl PartialEq for ObservedPath {
    fn eq(&self, other: &Self) -> bool {
        // Cache admission does not change the repository state being compared.
        self.change == other.change
            && self.worktree == other.worktree
            && self.origin == other.origin
    }
}

impl Eq for ObservedPath {}

pub(crate) struct CollectedObservation {
    pub head: HeadState,
    pub index: IndexStamp,
    pub provider: crate::reader::StatusProvider,
    pub path: Vec<ObservedPath>,
    pub timing: ObservationTiming,
}

struct PathStamp {
    worktree: WorktreeStamp,
    origin: Option<WorktreeStamp>,
}

enum CollectionMode<'cache> {
    Display(
        &'cache forge_diff::cache::AnalysisStore,
        &'cache super::LineStatsCache,
        bool,
    ),
    Verified,
    IndexConfirmation,
    Comparison,
}

pub(crate) fn collect_observation(
    repository: &gix::Repository,
    identity: &RepositoryIdentity,
    analysis: &forge_diff::cache::AnalysisStore,
    counts: &super::LineStatsCache,
    skip_line_stats: bool,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<CollectedObservation> {
    collect_with(
        repository,
        identity,
        CollectionMode::Display(analysis, counts, skip_line_stats),
        check,
        |check| StatusReader::status_native(repository, check),
    )
}

pub(crate) fn collect_comparison(
    repository: &gix::Repository,
    identity: &RepositoryIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<CollectedObservation> {
    collect_with(
        repository,
        identity,
        CollectionMode::Comparison,
        check,
        |check| StatusReader::status_comparison(repository, check),
    )
}

fn collect_with(
    repository: &gix::Repository,
    identity: &RepositoryIdentity,
    mode: CollectionMode<'_>,
    check: &mut dyn FnMut() -> Result<()>,
    mut status: impl FnMut(&mut dyn FnMut() -> Result<()>) -> Result<StatusEnumeration>,
) -> Result<CollectedObservation> {
    let collection_started = Instant::now();
    let verify_metadata = matches!(mode, CollectionMode::Verified | CollectionMode::Comparison);
    let sample_metadata = verify_metadata || matches!(mode, CollectionMode::IndexConfirmation);
    let (analysis, counts, skip_line_stats) = match mode {
        CollectionMode::Display(analysis, counts, skip) => (Some(analysis), Some(counts), skip),
        CollectionMode::Verified
        | CollectionMode::Comparison
        | CollectionMode::IndexConfirmation => (None, None, true),
    };
    check()?;
    let root = identity
        .worktree_root
        .as_ref()
        .context("observation requires a worktree")?;
    let phase_started = Instant::now();
    let head = read_head(repository)?;
    let index = read_index_stamp(&identity.index, check)?;
    let head_and_index_ms = phase_started.elapsed().as_millis();
    let phase_started = Instant::now();
    let initial = status(check)?;
    let initial_status_ms = phase_started.elapsed().as_millis();
    let phase_started = Instant::now();
    let mut path = Vec::with_capacity(initial.path.len());
    let stamp = if !sample_metadata {
        initial
            .path
            .iter()
            .map(|change| PathStamp {
                worktree: WorktreeStamp::Unobserved,
                origin: rename_origin(change).map(|_| WorktreeStamp::Unobserved),
            })
            .collect()
    } else {
        read_path_stamps(root, initial.path.iter(), check)?
    };
    for (change, stamp) in initial.path.into_iter().zip(stamp) {
        path.push(ObservedPath {
            analysis: Default::default(),
            change,
            worktree: stamp.worktree,
            origin: stamp.origin,
            worktree_count: None,
        });
    }
    let initial_metadata_ms = phase_started.elapsed().as_millis();
    let phase_started = Instant::now();
    // Display inventory may age while files are edited. Exact worktree validation
    // belongs to verified observations and mutation preconditions, not opening a view.
    let verification_status_ms = if verify_metadata {
        let verified = status(check)?;
        if initial.provider != verified.provider {
            return Err(crate::GitError::StatusProviderChangedDuringObservation);
        }
        if path.len() != verified.path.len()
            || !path
                .iter()
                .zip(&verified.path)
                .all(|(initial, verified)| initial.change == *verified)
        {
            return Err(crate::GitError::StatusChangedDuringObservation);
        }
        phase_started.elapsed().as_millis()
    } else {
        0
    };
    let phase_started = Instant::now();
    let line_stats_detail = super::stats::collect(
        repository,
        identity,
        &mut path,
        analysis,
        counts,
        skip_line_stats,
        check,
    )?;
    let line_stats_ms = phase_started.elapsed().as_millis();
    if !sample_metadata {
        // Line statistics stamp only the worktree files whose text they read. A deletion, a binary
        // file, or a submodule would stay unobserved, and a document reconciling against an
        // unobserved path must assume its worktree side changed on every refresh.
        for observed in &mut path {
            let staged_only = matches!(observed.change.state, super::PathState::Tracked { .. })
                && observed.change.unstaged == super::ChangeKind::Unchanged;
            if staged_only || observed.worktree != WorktreeStamp::Unobserved {
                continue;
            }
            check()?;
            observed.worktree = read_worktree_stamp(root, &observed.change.path)?;
        }
    }
    let phase_started = Instant::now();
    if verify_metadata {
        let stamp = read_path_stamps(root, path.iter().map(|observed| &observed.change), check)?;
        for (observed, stamp) in path.iter().zip(stamp) {
            check()?;
            if observed.worktree != stamp.worktree {
                return Err(crate::GitError::WorktreeMetadataChangedDuringObservation);
            }
            if observed.origin != stamp.origin {
                return Err(crate::GitError::RenameOriginChangedDuringObservation);
            }
        }
    }
    let verification_metadata_ms = phase_started.elapsed().as_millis();
    let phase_started = Instant::now();
    if index != read_index_stamp(&identity.index, check)? {
        return Err(crate::GitError::IndexChangedDuringObservation);
    }
    if head != read_head(repository)? {
        return Err(crate::GitError::HeadChangedDuringObservation);
    }
    check()?;
    let identity_verification_ms = phase_started.elapsed().as_millis();
    Ok(CollectedObservation {
        head,
        index,
        provider: initial.provider,
        path,
        timing: ObservationTiming {
            head_and_index_ms,
            initial_status_ms,
            initial_metadata_ms,
            verification_status_ms,
            line_stats_ms,
            line_stats_detail,
            verification_metadata_ms,
            identity_verification_ms,
            collection_total_ms: collection_started.elapsed().as_millis(),
            ..ObservationTiming::default()
        },
    })
}

fn read_path_stamps<'a>(
    root: &Path,
    path: impl Iterator<Item = &'a PathRecord>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<PathStamp>> {
    // The cache belongs to this metadata pass, never to content acquisition or write authorization.
    let root = dunce::canonicalize(root).context("resolve worktree root")?;
    let mut directories = HashMap::new();
    directories.insert(PathBuf::new(), Some(root.clone()));
    let mut stamp = |path: &RepositoryPath| -> Result<WorktreeStamp> {
        let relative = PathBuf::from(crate::resolve_argument(path)?);
        let parent = relative.parent().context("missing worktree parent")?;
        if !directories.contains_key(parent) {
            let mut prefix = PathBuf::new();
            for component in parent.components() {
                let std::path::Component::Normal(name) = component else {
                    crate::error::bail!("repository path escapes worktree");
                };
                let previous = prefix.clone();
                prefix.push(name);
                if directories.contains_key(&prefix) {
                    continue;
                }
                let resolved = if let Some(base) = &directories[&previous] {
                    let absolute = base.join(name);
                    match fs::symlink_metadata(&absolute) {
                        Ok(_) => {
                            let resolved = dunce::canonicalize(absolute)
                                .context("resolve repository path parent")?;
                            ensure!(
                                resolved.starts_with(&root),
                                "repository path parent escapes worktree"
                            );
                            ensure!(
                                resolved.is_dir(),
                                "repository path parent is not a directory"
                            );
                            Some(resolved)
                        }
                        Err(error) if error.kind() == io::ErrorKind::NotFound => None,
                        Err(error) => return Err(error).context("inspect repository path parent"),
                    }
                } else {
                    None
                };
                directories.insert(prefix.clone(), resolved);
            }
        }
        match &directories[parent] {
            Some(directory) => worktree_stamp_at(
                &directory.join(relative.file_name().context("missing worktree filename")?),
            ),
            None => Ok(WorktreeStamp::Missing),
        }
    };
    let stamps: Vec<_> = path
        .map(|change| {
            check()?;
            Ok(PathStamp {
                worktree: stamp(&change.path)?,
                origin: rename_origin(change).map(&mut stamp).transpose()?,
            })
        })
        .collect::<Result<_>>()?;
    // Detect a parent that was replaced after a sibling populated the cache.
    for (relative, expected) in &directories {
        check()?;
        let current = match dunce::canonicalize(root.join(relative)) {
            Ok(directory) => Some(directory),
            Err(error) if error.kind() == io::ErrorKind::NotFound => None,
            Err(error) => return Err(error).context("verify repository path parent"),
        };
        if current != *expected {
            return Err(crate::GitError::WorktreeMetadataChangedDuringObservation);
        }
    }
    Ok(stamps)
}

/// Select the observation contract after a write. Only successful root index commands
/// may confirm the display without requiring the working tree to stay unchanged.
#[derive(Clone, Copy)]
pub(crate) enum SettlementScope<'a> {
    Paths(&'a [RepositoryPath]),
    Worktree,
    ConfirmIndex,
}

pub(crate) fn collect_affected(
    repository: &gix::Repository,
    identity: &RepositoryIdentity,
    scope: SettlementScope<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<CollectedObservation> {
    let (paths, mode) = match scope {
        SettlementScope::Paths(paths) => (Some(paths), CollectionMode::Verified),
        SettlementScope::Worktree => (None, CollectionMode::Verified),
        SettlementScope::ConfirmIndex => (None, CollectionMode::IndexConfirmation),
    };
    let selected = paths
        .filter(|paths| !crate::reader::prefer_literal_paths(paths))
        .map(|paths| paths.iter().collect::<std::collections::HashSet<_>>());
    collect_with(repository, identity, mode, check, |check| {
        if let Some(paths) = paths
            && selected.is_none()
        {
            return StatusReader::status_paths(repository, paths, check);
        }
        let mut enumeration = StatusReader::worktree_paths(repository, check)?;
        if let Some(selected) = &selected {
            enumeration
                .path
                .retain(|record| selected.contains(&record.path));
        }
        Ok(enumeration)
    })
}

pub(crate) fn read_head(repository: &gix::Repository) -> Result<HeadState> {
    let head = repository.head().context("read observation HEAD")?;
    let reference = head.referent_name().map(|name| name.as_bstr().to_vec());
    match (reference, head.id().map(|object| object.detach())) {
        (Some(reference), None) => Ok(HeadState::Unborn { reference }),
        (Some(reference), Some(target)) => Ok(HeadState::Attached { reference, target }),
        (None, Some(target)) => Ok(HeadState::Detached { target }),
        (None, None) => crate::error::bail!("HEAD has neither a reference nor an object"),
    }
}

pub(crate) fn read_index_stamp(
    index: &Path,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<IndexStamp> {
    let index_file = read_index_file(index, check)?;
    let directory = index.parent().context("index has no parent directory")?;
    let mut shared_path = Vec::new();
    for entry in fs::read_dir(directory).context("enumerate shared indexes")? {
        check()?;
        let entry = entry.context("read shared index directory entry")?;
        let name = entry.file_name();
        if let Some(hash) = name.as_encoded_bytes().strip_prefix(b"sharedindex.")
            && matches!(hash.len(), 40 | 64)
            && hash.iter().all(u8::is_ascii_hexdigit)
        {
            shared_path.push(entry.path());
        }
    }
    shared_path.sort_unstable();
    let mut shared = Vec::with_capacity(shared_path.len());
    for path in shared_path {
        shared.push(
            read_index_file(&path, check)?
                .context("shared index disappeared during observation")?,
        );
    }
    Ok(IndexStamp {
        index: index_file,
        shared,
    })
}

fn read_index_file(
    path: &Path,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Option<IndexFileStamp>> {
    check()?;
    let mut file = match File::open(path) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error).context("open observation index"),
    };
    let initial = file.metadata().context("inspect observation index")?;
    ensure!(initial.is_file(), "observation index is not a regular file");
    let length = initial.len();
    let tail_length = length.min(32) as usize;
    file.seek(SeekFrom::End(-(tail_length as i64)))?;
    let mut checksum_tail = vec![0; tail_length];
    file.read_exact(&mut checksum_tail)?;
    check()?;
    let has_checksum = checksum_tail.len() >= 20
        && checksum_tail[checksum_tail.len() - 20..]
            .iter()
            .any(|byte| *byte != 0);
    ensure!(
        metadata_stamp(&initial)? == metadata_stamp(&file.metadata()?)?
            && metadata_stamp(&initial)? == metadata_stamp(&fs::metadata(path)?)?,
        "index changed while reading its stamp"
    );
    Ok(Some(IndexFileStamp {
        name: path
            .file_name()
            .context("index has no filename")?
            .to_os_string(),
        length,
        checksum_tail,
        modified_without_checksum: if has_checksum {
            None
        } else {
            Some(initial.modified()?)
        },
    }))
}

pub(crate) fn read_worktree_stamp(root: &Path, path: &RepositoryPath) -> Result<WorktreeStamp> {
    let path = validate_path(root, path)?;
    worktree_stamp_at(&path)
}

/// Inspect the leaf of a path whose parent has already been resolved inside the worktree.
pub(crate) fn worktree_stamp_at(path: &Path) -> Result<WorktreeStamp> {
    let metadata = match fs::symlink_metadata(path) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(WorktreeStamp::Missing),
        Err(error) => return Err(error).context("inspect observed worktree path"),
    };
    let stamp = metadata_stamp(&metadata)?;
    Ok(if metadata.is_symlink() {
        WorktreeStamp::Symlink {
            metadata: stamp,
            target: fs::read_link(path)?,
        }
    } else if metadata.is_file() {
        WorktreeStamp::File(stamp)
    } else if metadata.is_dir() {
        WorktreeStamp::Directory(stamp)
    } else {
        WorktreeStamp::Other(stamp)
    })
}

pub(crate) fn metadata_stamp(metadata: &Metadata) -> Result<MetadataStamp> {
    #[cfg(unix)]
    use std::os::unix::fs::MetadataExt;
    Ok(MetadataStamp {
        length: metadata.len(),
        modified: metadata
            .modified()
            .context("read observation modification time")?,
        created: metadata.created().ok(),
        readonly: metadata.permissions().readonly(),
        #[cfg(unix)]
        device: metadata.dev(),
        #[cfg(unix)]
        inode: metadata.ino(),
        #[cfg(unix)]
        changed_seconds: metadata.ctime(),
        #[cfg(unix)]
        changed_nanoseconds: metadata.ctime_nsec(),
    })
}

fn rename_origin(change: &PathRecord) -> Option<&RepositoryPath> {
    match &change.state {
        super::PathState::Tracked {
            relocation: Some(relocation),
            ..
        } if relocation.kind == super::ChangeKind::Renamed => Some(&relocation.origin),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::init_repository;

    #[cfg(unix)]
    #[test]
    fn stamps_reject_retargeted_parent_before_publication() {
        use std::os::unix::fs::symlink;
        let fixture = tempfile::tempdir().unwrap();
        let outside = tempfile::tempdir().unwrap();
        let root = fixture.path();
        init_repository(root);
        fs::create_dir(root.join("inside")).unwrap();
        fs::write(root.join("inside/a"), "one").unwrap();
        fs::write(root.join("inside/b"), "two").unwrap();
        let (_, shared) = crate::identity::discover_repository(root).unwrap().unwrap();
        let status =
            StatusReader::status_native(&shared.to_thread_local(), &mut || Ok(())).unwrap();
        let mut calls = 0;
        let result = read_path_stamps(root, status.path.iter(), &mut || {
            calls += 1;
            if calls == 2 {
                fs::rename(root.join("inside"), root.join("original"))?;
                symlink(outside.path(), root.join("inside"))?;
            }
            Ok(())
        });
        assert!(result.is_err());
    }

    #[test]
    fn worktree_change_after_status_rejects_the_observation() {
        let fixture = tempfile::tempdir().unwrap();
        let root = fixture.path();
        init_repository(root);
        fs::write(root.join("untracked"), "before").unwrap();
        for number in 0..128 {
            fs::write(root.join(format!("other-{number}")), "unchanged").unwrap();
        }
        let (identity, shared) = crate::identity::discover_repository(root).unwrap().unwrap();
        let local = shared.to_thread_local();
        let mut calls = 0;
        let result = collect_with(
            &local,
            &identity,
            CollectionMode::Verified,
            &mut || Ok(()),
            |check| {
                let status = StatusReader::status_native(&local, check)?;
                calls += 1;
                if calls == 2 {
                    fs::write(root.join("untracked"), "after and longer")?;
                }
                Ok(status)
            },
        );
        assert!(
            result
                .err()
                .unwrap()
                .to_string()
                .contains("worktree metadata changed")
        );
    }

    #[test]
    fn root_index_confirmation_enumerates_once_and_rejects_a_changed_index() {
        let fixture = tempfile::tempdir().unwrap();
        let root = fixture.path();
        init_repository(root);
        fs::write(root.join("tracked"), "new").unwrap();
        let (identity, shared) = crate::identity::discover_repository(root).unwrap().unwrap();
        let local = shared.to_thread_local();
        for change_index in [false, true] {
            let mut calls = 0;
            let observed = collect_with(
                &local,
                &identity,
                CollectionMode::IndexConfirmation,
                &mut || Ok(()),
                |check| {
                    calls += 1;
                    let status = StatusReader::worktree_paths(&local, check)?;
                    if change_index {
                        crate::test_support::stage(root, &["tracked"]);
                    }
                    Ok(status)
                },
            );
            assert_eq!(calls, 1);
            if change_index {
                assert!(
                    observed
                        .err()
                        .unwrap()
                        .to_string()
                        .contains("index changed")
                );
            } else {
                assert!(matches!(
                    observed.unwrap().path[0].worktree,
                    WorktreeStamp::File(_)
                ));
            }
        }
    }
}
