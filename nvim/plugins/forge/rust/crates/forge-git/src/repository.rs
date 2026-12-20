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
    completion::RevisionState,
    snapshot::{ObservationId, ObservationTiming, RepositoryObservation, collect_observation},
    store::RepositoryStore,
};

const OBSERVATION_ATTEMPTS: usize = 3;

#[derive(Clone, Copy)]
enum SnapshotKind {
    Display,
    Inventory,
    Comparison,
}

/// Identifies concurrent repository changes that require collecting fresh read inputs.
pub fn transient_observation_failure(failure: &crate::GitError) -> bool {
    matches!(
        failure.kind(),
        crate::GitError::StatusProviderChangedDuringObservation
            | crate::GitError::StatusChangedDuringObservation
            | crate::GitError::WorktreeMetadataChangedDuringObservation
            | crate::GitError::RenameOriginChangedDuringObservation
            | crate::GitError::IndexChangedDuringObservation
            | crate::GitError::HeadChangedDuringObservation
            | crate::GitError::SnapshotInvalidated
            | crate::GitError::RepositoryReadSupersededByInvalidation
            | crate::GitError::ContentAcquisitionInvalidated
            | crate::GitError::ObservationInvalidated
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
    observation: Mutex<ObservationState>,
    observation_collection: tokio::sync::Mutex<()>,
    status_refresh: tokio::sync::Mutex<()>,
    pub(crate) revision: Mutex<RevisionState>,
    pub(crate) line_stats: crate::snapshot::LineStatsCache,
}

struct RepositoryHandle {
    repository: gix::ThreadSafeRepository,
    generation: RepositoryGeneration,
}

#[derive(Default)]
struct ObservationState {
    requested: u64,
    current: Option<Arc<RepositoryObservation>>,
}

#[derive(Clone, Copy)]
struct ObservationRequest {
    id: ObservationId,
    generation: RepositoryGeneration,
}

#[derive(Clone, Debug)]
pub struct RepositorySnapshot {
    pub generation: RepositoryGeneration,
    pub worktree: crate::WorktreeId,
    pub head: crate::snapshot::HeadState,
    pub index: crate::snapshot::IndexStamp,
    pub provider: crate::reader::StatusProvider,
    pub path: Vec<crate::snapshot::ObservedPath>,
    pub timing: ObservationTiming,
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
            observation: Mutex::new(ObservationState::default()),
            observation_collection: tokio::sync::Mutex::new(()),
            status_refresh: tokio::sync::Mutex::new(()),
            revision: Mutex::new(RevisionState::default()),
            line_stats: crate::snapshot::LineStatsCache::default(),
        }
    }

    pub fn generation(&self) -> RepositoryGeneration {
        RepositoryGeneration(self.generation.load(Ordering::Acquire))
    }

    pub fn invalidate(&self) -> Result<RepositoryGeneration> {
        let mut observation = self
            .observation
            .lock()
            .expect("repository observation lock");
        let mut revision = self.revision.lock().expect("repository revision lock");
        let previous = self
            .generation
            .try_update(Ordering::AcqRel, Ordering::Acquire, |generation| {
                generation.checked_add(1)
            })
            .ok()
            .context("repository generation exhausted")?;
        let previous_observation = observation.current.take();
        let previous_revision = revision.current.take();
        self.line_stats.invalidate();
        drop(revision);
        drop(observation);
        drop(previous_observation);
        drop(previous_revision);
        Ok(RepositoryGeneration(previous + 1))
    }

    /// Collects and adopts a full status observation without holding the state lock during I/O.
    ///
    /// Retry detected HEAD, index, and content changes up to three times.
    /// Display inventory uses a single status scan; later edits appear on refresh.
    /// Concurrent callers collect in sequence so independent documents cannot supersede each other.
    /// Invalidation prevents adoption of an older result. Native checks use a
    /// 30-second cooperative deadline. Filesystem waits can outlive that deadline. Accepted metadata
    /// is not an exact content precondition for a later mutation.
    pub async fn observe(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<Arc<RepositoryObservation>> {
        let (observation, _) = self.observe_with_timing(store).await?;
        Ok(observation)
    }

    /// Collects and adopts an observation while reporting queue, retry, Git, and filesystem costs.
    pub async fn observe_with_timing(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<(Arc<RepositoryObservation>, ObservationTiming)> {
        self.observe_for(store, SnapshotKind::Display).await
    }

    /// Enumerate status paths and sample metadata without reading blobs for header counts.
    pub async fn observe_inventory(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<(Arc<RepositoryObservation>, ObservationTiming)> {
        self.observe_for(store, SnapshotKind::Inventory).await
    }

    async fn observe_for(
        self: &Arc<Self>,
        store: &RepositoryStore,
        kind: SnapshotKind,
    ) -> Result<(Arc<RepositoryObservation>, ObservationTiming)> {
        let started = Instant::now();
        let _collection = self.observation_collection.lock().await;
        let queue_wait_ms = started.elapsed().as_millis();
        let mut transient = None;
        let mut retry_ms = 0;
        for attempt in 0..OBSERVATION_ATTEMPTS {
            let attempt_started = Instant::now();
            let result = async {
                let request = self.begin_observation()?;
                let snapshot = self.snapshot_for(store, kind).await?;
                if snapshot.generation != request.generation {
                    return Err(crate::GitError::ObservationInvalidated);
                }
                let mut timing = snapshot.timing;
                let observation = self.adopt(RepositoryRead {
                    generation: snapshot.generation,
                    value: RepositoryObservation {
                        id: request.id,
                        generation: snapshot.generation,
                        worktree: snapshot.worktree,
                        head: snapshot.head,
                        index: snapshot.index,
                        provider: snapshot.provider,
                        path: snapshot.path,
                    },
                })?;
                timing.queue_wait_ms = queue_wait_ms;
                timing.attempt_count = attempt + 1;
                timing.retry_ms = retry_ms;
                timing.retry_reason = transient.as_ref().map(|failure: &crate::GitError| {
                    failure
                        .chain()
                        .map(ToString::to_string)
                        .collect::<Vec<_>>()
                        .join(": ")
                });
                timing.overall_ms = started.elapsed().as_millis();
                Ok((observation, timing))
            }
            .await;
            match result {
                Ok(observation) => return Ok(observation),
                Err(failure)
                    if attempt + 1 < OBSERVATION_ATTEMPTS
                        && transient_observation_failure(&failure) =>
                {
                    retry_ms += attempt_started.elapsed().as_millis();
                    transient = Some(failure);
                    tokio::task::yield_now().await;
                }
                Err(failure) => return Err(failure),
            }
        }
        Err(transient
            .expect("transient observation failure recorded")
            .context("repository observation did not stabilize after three attempts"))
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
        mut paths: Vec<crate::snapshot::ObservedPath>,
    ) -> Result<RepositoryRead<Vec<crate::snapshot::ObservedPath>>> {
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
                        if path.worktree == WorktreeStamp::Unobserved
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

    /// Collects a detached per-path comparison without rename coalescing or line statistics.
    ///
    /// Preserves the current display observation and rejects concurrent invalidation or
    /// collection beyond the shared 30-second snapshot deadline.
    pub async fn comparison_snapshot(
        self: &Arc<Self>,
        store: &RepositoryStore,
    ) -> Result<RepositorySnapshot> {
        self.snapshot_for(store, SnapshotKind::Comparison).await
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
                    let mut collected = match kind {
                        SnapshotKind::Display | SnapshotKind::Inventory => collect_observation(
                            &local,
                            &worker.identity,
                            &analysis,
                            &worker.line_stats,
                            skip_line_stats || matches!(kind, SnapshotKind::Inventory),
                            &mut check,
                        )?,
                        SnapshotKind::Comparison => crate::snapshot::collect_comparison(
                            &local,
                            &worker.identity,
                            &mut check,
                        )?,
                    };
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

    pub fn current_observation(&self) -> Option<Arc<RepositoryObservation>> {
        self.observation
            .lock()
            .expect("repository observation lock")
            .current
            .clone()
    }

    pub fn adopt(
        &self,
        result: RepositoryRead<RepositoryObservation>,
    ) -> Result<Arc<RepositoryObservation>> {
        let mut state = self
            .observation
            .lock()
            .expect("repository observation lock");
        ensure!(
            result.generation == result.value.generation && result.generation == self.generation(),
            "observation generation was superseded"
        );
        ensure!(
            Some(&result.value.worktree) == self.identity.worktree.as_ref(),
            "observation belongs to another worktree"
        );
        ensure!(
            result.value.id.0 == state.requested,
            "observation request was superseded"
        );
        ensure!(
            state
                .current
                .as_ref()
                .is_none_or(|current| current.id < result.value.id),
            "observation was already adopted"
        );
        let observation = Arc::new(result.value);
        let previous = state.current.replace(Arc::clone(&observation));
        drop(state);
        drop(previous);
        Ok(observation)
    }

    fn begin_observation(&self) -> Result<ObservationRequest> {
        let mut state = self
            .observation
            .lock()
            .expect("repository observation lock");
        state.requested = state
            .requested
            .checked_add(1)
            .context("observation sequence exhausted")?;
        Ok(ObservationRequest {
            id: ObservationId(state.requested),
            generation: self.generation(),
        })
    }
}

/// Tags a read with its repository generation for the feature owner's final adoption check.
pub struct RepositoryRead<Output> {
    pub generation: RepositoryGeneration,
    pub value: Output,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        GitError,
        reader::StatusProvider,
        snapshot::{HeadState, IndexStamp},
        test_support::init_repository,
    };

    #[test]
    fn transient_observation_failures_use_typed_kinds() {
        let transient = [
            GitError::StatusProviderChangedDuringObservation,
            GitError::StatusChangedDuringObservation,
            GitError::WorktreeMetadataChangedDuringObservation,
            GitError::RenameOriginChangedDuringObservation,
            GitError::IndexChangedDuringObservation,
            GitError::HeadChangedDuringObservation,
            GitError::SnapshotInvalidated,
            GitError::RepositoryReadSupersededByInvalidation,
            GitError::ContentAcquisitionInvalidated,
            GitError::ObservationInvalidated,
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
                transient_observation_failure(&failure),
                "{} should request a retry",
                failure
            );
        }

        let contextual = GitError::WorktreeMetadataChangedDuringObservation
            .context("repository observation did not stabilize after three attempts");
        assert!(transient_observation_failure(&contextual));

        let formerly_classified_by_message =
            GitError::Rejected("worktree metadata changed during observation".into());
        assert!(!transient_observation_failure(
            &formerly_classified_by_message
        ));
        assert!(!transient_observation_failure(&GitError::Rejected(
            "unrelated failure".into()
        )));
    }

    #[test]
    fn newer_request_supersedes_older_completion_and_duplicate_adoption() {
        let fixture = tempfile::tempdir().unwrap();
        init_repository(fixture.path());
        let (identity, shared) = crate::identity::discover_repository(fixture.path())
            .unwrap()
            .unwrap();
        let repository = RepositoryState::new(identity, shared);
        let older = repository.begin_observation().unwrap();
        let newer = repository.begin_observation().unwrap();
        let error = repository.adopt(result(&repository, older)).unwrap_err();
        assert!(error.to_string().contains("request was superseded"));
        assert!(repository.current_observation().is_none());
        let current = repository.adopt(result(&repository, newer)).unwrap();
        assert_eq!(current.id, newer.id);
        assert!(
            repository
                .adopt(result(&repository, newer))
                .unwrap_err()
                .to_string()
                .contains("already adopted")
        );
        assert!(Arc::ptr_eq(
            &current,
            &repository.current_observation().unwrap()
        ));
    }

    #[test]
    fn invalidation_rejects_pending_results_and_clears_current_observation() {
        let fixture = tempfile::tempdir().unwrap();
        init_repository(fixture.path());
        let (identity, shared) = crate::identity::discover_repository(fixture.path())
            .unwrap()
            .unwrap();
        let repository = RepositoryState::new(identity, shared);
        let current = repository.begin_observation().unwrap();
        repository.adopt(result(&repository, current)).unwrap();
        let pending = repository.begin_observation().unwrap();
        repository.invalidate().unwrap();
        assert!(repository.current_observation().is_none());
        assert!(
            repository
                .adopt(result(&repository, pending))
                .unwrap_err()
                .to_string()
                .contains("generation was superseded")
        );
    }

    fn result(
        repository: &RepositoryState,
        request: ObservationRequest,
    ) -> RepositoryRead<RepositoryObservation> {
        RepositoryRead {
            generation: request.generation,
            value: RepositoryObservation {
                id: request.id,
                generation: request.generation,
                worktree: repository.identity.worktree.clone().unwrap(),
                head: HeadState::Unborn {
                    reference: b"refs/heads/main".to_vec(),
                },
                index: IndexStamp {
                    index: None,
                    shared: Vec::new(),
                },
                provider: StatusProvider::Gix,
                path: Vec::new(),
            },
        }
    }
}
