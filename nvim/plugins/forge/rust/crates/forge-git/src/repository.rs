use std::{
    sync::{
        Arc, Mutex,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};

use crate::{
    RepositoryIdentity,
    revision::branches::BranchCache,
    snapshot::{SnapshotTiming, collect_status},
    store::RepositoryStore,
};

const STATUS_SCAN_ATTEMPTS: usize = 3;

#[derive(Clone, Copy)]
enum SnapshotKind {
    Display,
    Inventory,
}

/// Identifies concurrent repository changes that require collecting fresh read inputs.
pub fn can_retry_snapshot(failure: &crate::GitError) -> bool {
    matches!(
        failure.kind(),
        crate::GitError::StatusProviderChangedDuringScan
            | crate::GitError::StatusChangedDuringScan
            | crate::GitError::WorktreeMetadataChangedDuringScan
            | crate::GitError::RenameOriginChangedDuringScan
            | crate::GitError::IndexChangedDuringScan
            | crate::GitError::HeadChangedDuringScan
            | crate::GitError::SnapshotInvalidated
            | crate::GitError::RepositoryReadSupersededByInvalidation
            | crate::GitError::ContentAcquisitionInvalidated
            | crate::GitError::ConfigurationChangedDuringCanonicalConversion
            | crate::GitError::IndexChangedDuringCanonicalConversion
            | crate::GitError::AttributesChangedDuringCanonicalConversion
            | crate::GitError::WorktreeChangedBeforeContentAcquisition
            | crate::GitError::WorktreeChangedDuringContentAcquisition
            | crate::GitError::WorktreePathChangedDuringContentAcquisition
            | crate::GitError::WorktreeChangedDuringConversion
    )
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct RepositoryGeneration(u64);

/// Owns one shared Git handle and the generation used to reject superseded read results.
pub struct RepositoryState {
    pub identity: RepositoryIdentity,
    repository: Mutex<RepositoryHandle>,
    generation: AtomicU64,
    status_scan: tokio::sync::Mutex<()>,
    status_refresh: tokio::sync::Mutex<()>,
    pub(crate) branches: Mutex<BranchCache>,
    pub(crate) line_stats: crate::snapshot::LineStatsCache,
}

struct RepositoryHandle {
    repository: gix::ThreadSafeRepository,
    generation: RepositoryGeneration,
}

/// Repository state and timings from one worktree scan.
#[derive(Clone, Debug)]
pub struct RepositorySnapshot {
    pub generation: RepositoryGeneration,
    pub worktree: crate::WorktreeId,
    pub head: crate::snapshot::HeadState,
    pub index: crate::snapshot::IndexStamp,
    pub provider: crate::reader::StatusProvider,
    pub path: Vec<crate::snapshot::PathSnapshot>,
    pub timing: SnapshotTiming,
}

impl RepositoryState {
    /// Serialize document refreshes so subscribers to one watch event cannot
    /// invalidate each other's repository generation mid-read.
    pub async fn begin_status_refresh(&self) -> tokio::sync::MutexGuard<'_, ()> {
        self.status_refresh.lock().await
    }

    /// Returns the repository's object format without reopening configuration or reading files.
    pub fn object_hash(&self) -> gix::hash::Kind {
        self.repository
            .lock()
            .expect("repository handle lock")
            .repository
            .to_thread_local()
            .object_hash()
    }

    /// Acquires the generation's handle, reopening invalidated state on a blocking worker.
    /// Reopen failures preserve the previous handle but never expose it as current.
    pub(crate) fn local_repository(&self) -> Result<gix::Repository> {
        let mut handle = self.repository.lock().expect("repository handle lock");
        let generation = self.generation();
        // gix retains its shared index when the replacement index's timestamp does not increase.
        if handle.generation != generation {
            let options = handle.repository.to_thread_local().open_options().clone();
            let repository = gix::open_opts(&self.identity.git_directory, options)
                .context("reopen invalidated Git repository")?;
            *handle = RepositoryHandle {
                repository: repository.into_sync(),
                generation,
            };
        }
        Ok(handle.repository.to_thread_local())
    }

    pub(crate) fn new(identity: RepositoryIdentity, repository: gix::ThreadSafeRepository) -> Self {
        Self {
            identity,
            repository: Mutex::new(RepositoryHandle {
                repository,
                generation: RepositoryGeneration(0),
            }),
            generation: AtomicU64::new(0),
            status_scan: tokio::sync::Mutex::new(()),
            status_refresh: tokio::sync::Mutex::new(()),
            branches: Mutex::new(BranchCache::default()),
            line_stats: crate::snapshot::LineStatsCache::default(),
        }
    }

    pub fn generation(&self) -> RepositoryGeneration {
        RepositoryGeneration(self.generation.load(Ordering::Acquire))
    }

    pub fn invalidate(&self) -> Result<RepositoryGeneration> {
        let mut branches = self.branches.lock().expect("branch cache lock");
        let previous = self
            .generation
            .try_update(Ordering::AcqRel, Ordering::Acquire, |generation| {
                generation.checked_add(1)
            })
            .ok()
            .context("repository generation exhausted")?;
        let previous_branches = branches.current.take();
        self.line_stats.invalidate();
        drop(branches);
        drop(previous_branches);
        Ok(RepositoryGeneration(previous + 1))
    }

    /// Scan status paths and compute line counts when available.
    pub async fn status_with_counts(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<RepositorySnapshot> {
        self.scan_status(store, SnapshotKind::Display).await
    }

    /// Scan status paths and metadata without loading blobs for line counts.
    pub async fn status_paths(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<RepositorySnapshot> {
        self.scan_status(store, SnapshotKind::Inventory).await
    }

    /// Serialize status scans and retry concurrent changes. Mutations still
    /// need to validate the captured sources.
    async fn scan_status(
        self: &Arc<Self>,
        store: &RepositoryStore,
        kind: SnapshotKind,
    ) -> Result<RepositorySnapshot> {
        let started = Instant::now();
        let _scan = self.status_scan.lock().await;
        let queue_wait_ms = started.elapsed().as_millis();
        let mut transient = None;
        let mut retry_ms = 0;
        let mut attempt_count = 1;
        loop {
            let attempt_started = Instant::now();
            let generation = self.generation();
            let result = self.snapshot_for(store, kind).await.and_then(|snapshot| {
                if snapshot.generation != generation || generation != self.generation() {
                    return Err(crate::GitError::SnapshotInvalidated);
                }
                ensure!(
                    Some(&snapshot.worktree) == self.identity.worktree.as_ref(),
                    "snapshot belongs to another worktree"
                );
                Ok(snapshot)
            });
            match result {
                Ok(mut snapshot) => {
                    snapshot.timing.queue_wait_ms = queue_wait_ms;
                    snapshot.timing.attempt_count = attempt_count;
                    snapshot.timing.retry_ms = retry_ms;
                    snapshot.timing.retry_reason = transient.map(|failure: crate::GitError| {
                        failure.chain().map(ToString::to_string).collect::<Vec<_>>().join(": ")
                    });
                    snapshot.timing.overall_ms = started.elapsed().as_millis();
                    return Ok(snapshot);
                }
                Err(failure) if attempt_count < STATUS_SCAN_ATTEMPTS && can_retry_snapshot(&failure) => {
                    retry_ms += attempt_started.elapsed().as_millis();
                    transient = Some(failure);
                    attempt_count += 1;
                    tokio::task::yield_now().await;
                }
                Err(failure) => return Err(failure),
            }
        }
    }

    pub async fn snapshot(self: &Arc<Self>, store: &RepositoryStore) -> Result<RepositorySnapshot> {
        self.snapshot_for(store, SnapshotKind::Display).await
    }

    /// Reject a worktree path whose metadata no longer identifies the captured version.
    pub async fn verify_worktree_stamp(
        self: &Arc<Self>,
        store: &RepositoryStore,
        path: crate::RepositoryPath,
        expected: crate::snapshot::WorktreeStamp,
    ) -> Result<()> {
        let worker = Arc::clone(self);
        store
            .read(
                Arc::clone(self),
                path.retained_bytes(),
                move |_, cancellation| {
                    cancellation.check()?;
                    let root = worker
                        .identity
                        .worktree_root
                        .as_deref()
                        .context("missing worktree")?;
                    let stamp = crate::snapshot::read_worktree_stamp(root, &path)?;
                    ensure!(stamp == expected, "captured worktree source changed");
                    Ok(())
                },
            )
            .await?;
        Ok(())
    }

    /// Count only the requested changed sides on a shared blocking worker. Worktree counts
    /// carry the sampled stamp so the caller can reject a replacement since inventory.
    pub async fn count_headers(
        self: &Arc<Self>,
        store: &RepositoryStore,
        mut paths: Vec<crate::snapshot::PathSnapshot>,
    ) -> Result<RepositoryRead<Vec<crate::snapshot::PathSnapshot>>> {
        use crate::snapshot::{
            ChangeKind, PathState, WorktreeStamp, collect_line_stats, read_worktree_stamp,
        };
        ensure!(paths.len() <= 100, "line count page exceeds 100 files");
        let worker = Arc::clone(self);
        let generation = self.generation();
        let skip = store.diagnostic_skip_line_stats.load(Ordering::Relaxed);
        store
            .read(
                Arc::clone(self),
                std::mem::size_of_val(paths.as_slice()),
                move |local, cancellation| {
                    let mut check = || {
                        cancellation.check()?;
                        if worker.generation() != generation {
                            return Err(crate::GitError::SnapshotInvalidated);
                        }
                        Ok(())
                    };
                    let root = worker
                        .identity
                        .worktree_root
                        .as_ref()
                        .context("missing worktree")?;
                    collect_line_stats(
                        &local,
                        &worker.identity,
                        &mut paths,
                        None,
                        Some(&worker.line_stats),
                        skip,
                        &mut check,
                    )?;
                    for path in &mut paths {
                        if path.worktree == WorktreeStamp::Unchecked
                            && (path.change.unstaged != ChangeKind::Unchanged
                                || matches!(path.change.state, PathState::Untracked))
                        {
                            path.worktree = read_worktree_stamp(root, &path.change.path)?;
                        }
                    }
                    Ok(paths)
                },
            )
            .await
    }

    async fn snapshot_for(
        self: &Arc<Self>,
        store: &RepositoryStore,
        kind: SnapshotKind,
    ) -> Result<RepositorySnapshot> {
        ensure!(
            self.identity.worktree.is_some(),
            "snapshot requires a worktree"
        );
        let worker = Arc::clone(self);
        let analysis = Arc::clone(&store.analysis);
        let skip_line_stats = store.diagnostic_skip_line_stats.load(Ordering::Relaxed);
        let generation = self.generation();
        let result = store
            .read(
                Arc::clone(self),
                size_of::<Arc<Self>>(),
                move |local, cancellation| {
                    let started = Instant::now();
                    let mut check = || {
                        cancellation.check()?;
                        if worker.generation() != generation {
                            return Err(crate::GitError::SnapshotInvalidated);
                        }
                        ensure!(
                            started.elapsed() < Duration::from_secs(30),
                            "snapshot exceeded 30-second deadline"
                        );
                        Ok(())
                    };
                    let mut collected = collect_status(
                        &local,
                        &worker.identity,
                        &analysis,
                        &worker.line_stats,
                        skip_line_stats || matches!(kind, SnapshotKind::Inventory),
                        &mut check,
                    )?;
                    for path in &mut collected.path {
                        for prepared in path.analysis.iter_mut().flatten() {
                            prepared.generation = Some(generation);
                        }
                    }
                    Ok(RepositorySnapshot {
                        generation,
                        worktree: worker
                            .identity
                            .worktree
                            .clone()
                            .context("snapshot lost worktree identity")?,
                        head: collected.head,
                        index: collected.index,
                        provider: collected.provider,
                        path: collected.path,
                        timing: collected.timing,
                    })
                },
            )
            .await?;
        Ok(result.value)
    }
}

/// Tags a read with its repository generation for the caller's final generation check.
pub struct RepositoryRead<Output> {
    pub generation: RepositoryGeneration,
    pub value: Output,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::GitError;

    #[test]
    fn snapshot_retry_uses_typed_errors() {
        let transient = [
            GitError::StatusProviderChangedDuringScan,
            GitError::StatusChangedDuringScan,
            GitError::WorktreeMetadataChangedDuringScan,
            GitError::RenameOriginChangedDuringScan,
            GitError::IndexChangedDuringScan,
            GitError::HeadChangedDuringScan,
            GitError::SnapshotInvalidated,
            GitError::RepositoryReadSupersededByInvalidation,
            GitError::ContentAcquisitionInvalidated,
            GitError::ConfigurationChangedDuringCanonicalConversion,
            GitError::IndexChangedDuringCanonicalConversion,
            GitError::AttributesChangedDuringCanonicalConversion,
            GitError::WorktreeChangedBeforeContentAcquisition,
            GitError::WorktreeChangedDuringContentAcquisition,
            GitError::WorktreePathChangedDuringContentAcquisition,
            GitError::WorktreeChangedDuringConversion,
        ];
        for failure in transient {
            assert!(
                can_retry_snapshot(&failure),
                "{} should request a retry",
                failure
            );
        }

        let contextual = GitError::WorktreeMetadataChangedDuringScan
            .context("repository scan did not stabilize after three attempts");
        assert!(can_retry_snapshot(&contextual));

        let formerly_classified_by_message =
            GitError::Rejected("worktree metadata changed during scan".into());
        assert!(!can_retry_snapshot(
            &formerly_classified_by_message
        ));
        assert!(!can_retry_snapshot(&GitError::Rejected(
            "unrelated failure".into()
        )));
    }
}
