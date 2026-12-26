#[cfg(test)]
use super::error::JournalError;
use super::error::RepositoryAccessError;
use super::operations::{
    LockedOperation, RepositoryAccess, RepositoryOperation, check_owner_leases, operation_store,
};
use std::{
    fs::{File, OpenOptions},
    path::{Path, PathBuf},
    sync::{Arc, Mutex, Weak},
};

/// Source-lock mode, independent of the operations authorized for one reservation.
enum SourceLock {
    Shared,
    Exclusive,
}

impl From<RepositoryAccess> for SourceLock {
    /// Get the source-lock mode for an independent repository operation.
    fn from(access: RepositoryAccess) -> Self {
        match access {
            RepositoryAccess::Read => Self::Shared,
            RepositoryAccess::Write => Self::Exclusive,
        }
    }
}

/// Retain source protection while running one execution at a time.
#[derive(Debug)]
#[must_use = "retain repository ownership until its operations have been collected"]
pub(crate) struct RepositoryReservation {
    lock: Arc<ReservationLock>,
    id: uuid::Uuid,
}

impl RepositoryReservation {
    /// Acquire source access in the per-user namespace without waiting on an owner.
    pub(crate) fn acquire(
        root: &Path,
        workspace: &Path,
        access: RepositoryAccess,
    ) -> Result<Self, RepositoryAccessError> {
        Self::acquire_at(root, &reservation_directory()?, workspace, access)
    }

    /// Get a revocable capability without extending this owner's lifetime.
    pub(crate) fn scope(&self) -> RepositoryScope {
        RepositoryScope {
            lock: Arc::downgrade(&self.lock),
            workspace: self.lock.workspace.clone(),
            id: self.id,
        }
    }

    /// Acquire access under the journal admission gate in an explicitly selected namespace.
    #[cfg(test)]
    fn acquire_in(
        directory: &Path,
        workspace: &Path,
        access: RepositoryAccess,
    ) -> Result<Self, RepositoryAccessError> {
        Self::acquire_at(&directory.join("harness"), directory, workspace, access)
    }

    /// Retain a state version while preserving the shared repository lock identity.
    fn acquire_at(
        root: &Path,
        directory: &Path,
        workspace: &Path,
        access: RepositoryAccess,
    ) -> Result<Self, RepositoryAccessError> {
        let state =
            forge_history::state::StateLease::open(root).map_err(RepositoryAccessError::State)?;
        let workspace = Arc::new(canonical_workspace(workspace)?);
        let identity = workspace
            .to_str()
            .ok_or(RepositoryAccessError::Unavailable(
                "repository identity is not valid UTF-8",
            ))?;
        let key = crate::plan::digest(identity.as_bytes());
        std::fs::create_dir_all(directory).map_err(|source| RepositoryAccessError::Io {
            path: directory.to_owned(),
            source,
        })?;
        // Serialize record inspection and admission before taking the source lock.
        let gate = lock_file(&directory.join(format!("{key}.admission.lock")))?;
        try_lock(&gate, &workspace, SourceLock::Exclusive)?;
        RepositoryOperation::recover(state.directory(), directory, &key, &workspace)?;
        let source = lock_file(&directory.join(format!("{key}.lock")))?;
        try_lock(&source, &workspace, access.into())?;
        let id = uuid::Uuid::new_v4();
        let operation = RepositoryOperation::begin(state, directory, &key, &workspace, id, access)?;
        Ok(Self {
            lock: Arc::new(ReservationLock {
                locked: Some(LockedOperation::new(operation, source)),
                workspace,
                access,
                state: Mutex::new(ReservationState {
                    live: true,
                    executing: false,
                }),
            }),
            id,
        })
    }
}

impl Drop for RepositoryReservation {
    fn drop(&mut self) {
        if let Ok(mut state) = self.lock.state.lock() {
            state.live = false;
            if self.lock.operation().collecting().is_err() {
                tracing::error!(
                    target: "forge::record",
                    event_name = "repository.reservation.drop.failed",
                    error_code = "repository_journal_collecting_failed",
                    operation_id = %self.id,
                );
            }
        }
    }
}

/// Enter the reserved repository without extending the reservation's lifetime.
#[derive(Clone, Debug)]
pub(crate) struct RepositoryScope {
    lock: Weak<ReservationLock>,
    workspace: Arc<PathBuf>,
    id: uuid::Uuid,
}

impl RepositoryScope {
    /// Hold this owner's execution slot through a native operation or physical mutation.
    pub(crate) fn enter(
        &self,
        workspace: &Path,
        access: RepositoryAccess,
    ) -> Result<RepositoryExecution, RepositoryAccessError> {
        let lock = self.resolve(workspace)?;
        {
            let mut state = lock.state.lock().map_err(|_| {
                RepositoryAccessError::Unavailable("repository execution state lock poisoned")
            })?;
            state.authorize(lock.access, access, &lock.workspace)?;
            lock.operation().started(self.id)?;
            state.executing = true;
        }
        Ok(RepositoryExecution {
            slot: Arc::new(ExecutionSlot { lock, id: self.id }),
        })
    }

    /// Resolve an existing owner without falling back to independent admission after revocation.
    fn resolve(&self, workspace: &Path) -> Result<Arc<ReservationLock>, RepositoryAccessError> {
        let requested = canonical_workspace(workspace)?;
        if requested != *self.workspace {
            return Err(RepositoryAccessError::DifferentRepository {
                owned: (*self.workspace).clone(),
                requested,
            });
        }
        self.lock
            .upgrade()
            .ok_or_else(|| RepositoryAccessError::Expired((*self.workspace).clone()))
    }
}

/// Retain the source lock and exclude other executions until execution has been collected.
#[derive(Debug)]
#[must_use = "retain execution through process collection and mutation recording"]
pub(crate) struct RepositoryExecution {
    slot: Arc<ExecutionSlot>,
}

impl RepositoryExecution {
    /// Retain source access in every process worker until physical collection ends.
    pub(crate) fn process_owner(&self) -> Arc<dyn forge_process::process::ProcessOwner> {
        self.slot.clone()
    }

    /// Commit the durable result independently of the process collection state.
    pub(crate) fn published(&self) -> Result<(), RepositoryAccessError> {
        Ok(self
            .slot
            .lock
            .operation()
            .confirm_result_for(self.slot.id)?)
    }

    /// Preserve a failed result publication while permitting eventual process collection.
    pub(crate) fn unresolved(&self, reason: String) -> Result<(), RepositoryAccessError> {
        Ok(self
            .slot
            .lock
            .operation()
            .unresolved(self.slot.id, reason)?)
    }
}

/// Retain the execution slot until every worker capable of owning a child has ended.
#[derive(Debug)]
struct ExecutionSlot {
    lock: Arc<ReservationLock>,
    id: uuid::Uuid,
}

impl forge_process::process::ProcessOwner for ExecutionSlot {
    /// Recheck the admitted execution before atomically creating its contained child.
    fn spawn(
        &self,
        command: tokio::process::Command,
    ) -> std::io::Result<Box<dyn process_wrap::tokio::ChildWrapper>> {
        let state = self
            .lock
            .state
            .lock()
            .map_err(|_| std::io::Error::other("repository execution state lock poisoned"))?;
        if !state.can_execute() {
            return Err(std::io::Error::new(
                std::io::ErrorKind::PermissionDenied,
                "repository execution was revoked before launch",
            ));
        }
        // Keep revocation serialized with contained process launch.
        self.lock.operation().containment().spawn(command)
    }
}

impl Drop for ExecutionSlot {
    fn drop(&mut self) {
        if let Ok(mut state) = self.lock.state.lock() {
            state.executing = false;
        }
    }
}

#[derive(Debug)]
struct ReservationLock {
    locked: Option<LockedOperation>,
    workspace: Arc<PathBuf>,
    access: RepositoryAccess,
    state: Mutex<ReservationState>,
}

impl ReservationLock {
    /// Get the operation retained while any reservation or execution slot lives.
    fn operation(&self) -> &RepositoryOperation {
        &self
            .locked
            .as_ref()
            .expect("a live reservation owns its source lock and operation")
            .operation
    }
}

impl Drop for ReservationLock {
    fn drop(&mut self) {
        self.locked
            .take()
            .expect("a live reservation owns its source lock and operation")
            .finish_or_retain();
    }
}

#[derive(Debug)]
struct ReservationState {
    /// Whether the reservation still exists. Running work is revoked once it is dropped.
    live: bool,
    executing: bool,
}

impl ReservationState {
    /// Check that an operation fits the reservation before it takes the single execution slot.
    fn authorize(
        &self,
        reserved: RepositoryAccess,
        requested: RepositoryAccess,
        workspace: &Path,
    ) -> Result<(), RepositoryAccessError> {
        if !self.live {
            return Err(RepositoryAccessError::Expired(workspace.to_owned()));
        }
        if reserved == RepositoryAccess::Read && requested == RepositoryAccess::Write {
            return Err(RepositoryAccessError::ReadOnly(workspace.to_owned()));
        }
        if self.executing {
            return Err(RepositoryAccessError::Busy(workspace.to_owned()));
        }
        Ok(())
    }

    fn can_execute(&self) -> bool {
        self.executing && self.live
    }
}

/// Resolve filesystem aliases before acquiring repository access.
fn canonical_workspace(workspace: &Path) -> Result<PathBuf, RepositoryAccessError> {
    let workspace =
        std::fs::canonicalize(workspace).map_err(|source| RepositoryAccessError::Io {
            path: workspace.to_owned(),
            source,
        })?;
    // Windows canonical paths can retain the caller's drive-letter casing.
    if cfg!(windows) {
        return workspace
            .to_str()
            .map(|path| PathBuf::from(path.to_lowercase()))
            .ok_or(RepositoryAccessError::Unavailable(
                "repository identity is not valid UTF-8",
            ));
    }
    Ok(workspace)
}

/// Open a stable lock inode without replacing a live owner's file.
fn lock_file(path: &Path) -> Result<File, RepositoryAccessError> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path)
        .map_err(|source| RepositoryAccessError::Io {
            path: path.to_owned(),
            source,
        })
}

/// Preserve lock contention separately from filesystem or platform errors.
fn try_lock(file: &File, workspace: &Path, mode: SourceLock) -> Result<(), RepositoryAccessError> {
    let result = match mode {
        SourceLock::Shared => file.try_lock_shared(),
        SourceLock::Exclusive => file.try_lock(),
    };
    match result {
        Ok(()) => Ok(()),
        Err(std::fs::TryLockError::WouldBlock) => {
            Err(RepositoryAccessError::Busy(workspace.to_owned()))
        }
        Err(std::fs::TryLockError::Error(source)) => Err(RepositoryAccessError::Io {
            path: workspace.to_owned(),
            source,
        }),
    }
}

/// Serialize edits to a resolved check configuration directory across worktrees.
pub(crate) fn lock_check_config(config_directory: &Path) -> crate::error::Result<File> {
    let identity = config_directory
        .to_str()
        .ok_or(RepositoryAccessError::Unavailable(
            "check configuration path is not valid UTF-8",
        ))?;
    let normalized;
    let identity = if cfg!(windows) {
        normalized = identity.to_lowercase();
        normalized.as_str()
    } else {
        identity
    };
    let directory = reservation_directory()?;
    std::fs::create_dir_all(&directory)?;
    let key = crate::plan::digest(identity.as_bytes());
    let file = lock_file(&directory.join(format!("{key}.check-config.lock")))?;
    try_lock(&file, config_directory, SourceLock::Exclusive)?;
    Ok(file)
}

/// Select a shared per-user namespace independently of disposable session state.
fn reservation_directory() -> Result<PathBuf, RepositoryAccessError> {
    if let Some(directory) = std::env::var_os("FORGE_REPOSITORY_RESERVATIONS_DIR") {
        let directory = PathBuf::from(directory);
        if !directory.is_absolute() {
            return Err(RepositoryAccessError::Unavailable(
                "FORGE_REPOSITORY_RESERVATIONS_DIR must be an absolute path",
            ));
        }
        return Ok(directory);
    }
    let directory = if cfg!(windows) {
        PathBuf::from(std::env::var_os("LOCALAPPDATA").ok_or(
            RepositoryAccessError::Unavailable("LOCALAPPDATA is unavailable for repository access"),
        )?)
    } else {
        PathBuf::from(
            std::env::var_os("HOME").ok_or(RepositoryAccessError::Unavailable(
                "HOME is unavailable for repository access",
            ))?,
        )
        .join("Library")
        .join("Application Support")
    };
    if !directory.is_absolute() {
        return Err(RepositoryAccessError::Unavailable(
            "repository access user directory must be absolute",
        ));
    }
    Ok(directory.join("forge").join("repository-reservations"))
}

/// Reserve exclusive repository access while clearing versioned metadata.
pub(crate) fn clear_version(version: &Path) -> crate::error::Result<RepositoryCleanup> {
    let operations = operation_store(version);
    if !operations.try_exists()? {
        return Ok(RepositoryCleanup { _gates: Vec::new() });
    }
    let shared = reservation_directory()?;
    let mut gates = Vec::new();
    for entry in std::fs::read_dir(&operations)? {
        let path = entry?.path();
        let key = path
            .file_stem()
            .and_then(|name| name.to_str())
            .ok_or_else(|| {
                crate::error::HarnessError::Rejected(
                    "invalid repository operation directory".to_owned(),
                )
            })?;
        let gate = lock_file(&shared.join(format!("{key}.admission.lock")))?;
        gate.try_lock()?;
        let source = lock_file(&shared.join(format!("{key}.lock")))?;
        source.try_lock()?;
        check_owner_leases(&path)?;
        gates.push((gate, source));
    }
    Ok(RepositoryCleanup { _gates: gates })
}

/// Hold global repository admission through deletion of the version's dependent files.
pub(crate) struct RepositoryCleanup {
    _gates: Vec<(File, File)>,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// State roots share source exclusion and retained workers protect their complete version.
    #[test]
    fn separate_roots_share_repository_identity_and_retain_workers() -> crate::error::Result<()> {
        let directory = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let first_root = tempfile::tempdir()?;
        let second_root = tempfile::tempdir()?;
        let alias = workspace.path().join(".");
        let first = RepositoryReservation::acquire_at(
            first_root.path(),
            directory.path(),
            workspace.path(),
            RepositoryAccess::Write,
        )?;
        assert!(matches!(
            RepositoryReservation::acquire_at(
                second_root.path(),
                directory.path(),
                &alias,
                RepositoryAccess::Read,
            ),
            Err(RepositoryAccessError::Busy(_))
        ));
        let execution = first
            .scope()
            .enter(workspace.path(), RepositoryAccess::Write)?;
        let worker = execution.process_owner();
        drop(execution);
        drop(first);
        assert!(!crate::history::state::clear(first_root.path())?.current_cleared);
        drop(worker);
        let cleared = crate::history::state::clear(first_root.path())?;
        assert!(cleared.current_cleared, "{cleared:?}");
        let second = RepositoryReservation::acquire_at(
            second_root.path(),
            directory.path(),
            workspace.path(),
            RepositoryAccess::Read,
        )?;
        assert!(
            crate::history::state::directory(second_root.path())
                .join("repository-operations")
                .is_dir()
        );
        second
            .lock
            .operation()
            .confirm_result_for(second.id)
            .map_err(RepositoryAccessError::from)?;
        Ok(())
    }

    /// Admit one execution at a time, limited to the reserved repository and access.
    #[test]
    fn reservation_limits_execution_to_its_repository_and_access() -> crate::error::Result<()> {
        let directory = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let foreign = tempfile::tempdir()?;
        let reservation = RepositoryReservation::acquire_in(
            directory.path(),
            workspace.path(),
            RepositoryAccess::Read,
        )?;
        let scope = reservation.scope();
        assert!(matches!(
            scope.enter(foreign.path(), RepositoryAccess::Read),
            Err(RepositoryAccessError::DifferentRepository { .. })
        ));
        assert!(matches!(
            scope.enter(workspace.path(), RepositoryAccess::Write),
            Err(RepositoryAccessError::ReadOnly(_))
        ));
        let reading = scope.enter(workspace.path(), RepositoryAccess::Read)?;
        let worker = reading.process_owner();
        drop(reading);
        assert!(matches!(
            scope.enter(workspace.path(), RepositoryAccess::Read),
            Err(RepositoryAccessError::Busy(_))
        ));
        drop(worker);
        drop(scope.enter(workspace.path(), RepositoryAccess::Read)?);
        Ok(())
    }

    /// Revoke running work with its reservation while keeping exclusion until the work ends.
    #[test]
    fn dropped_reservation_revokes_but_retains_running_work() -> crate::error::Result<()> {
        let directory = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let reservation = RepositoryReservation::acquire_in(
            directory.path(),
            workspace.path(),
            RepositoryAccess::Write,
        )?;
        let scope = reservation.scope();
        let executing = scope.enter(workspace.path(), RepositoryAccess::Write)?;
        drop(reservation);
        let launch = executing
            .process_owner()
            .spawn(tokio::process::Command::new("never-launched"));
        assert_eq!(
            launch.err().map(|error| error.kind()),
            Some(std::io::ErrorKind::PermissionDenied)
        );
        assert!(
            RepositoryReservation::acquire_in(
                directory.path(),
                workspace.path(),
                RepositoryAccess::Read
            )
            .is_err()
        );
        drop(executing);
        let _released = RepositoryReservation::acquire_in(
            directory.path(),
            workspace.path(),
            RepositoryAccess::Read,
        )?;
        assert!(matches!(
            scope.enter(workspace.path(), RepositoryAccess::Write),
            Err(RepositoryAccessError::Expired(_))
        ));
        Ok(())
    }

    /// Keep both kernel locks after terminal publication fails, then retry without losing ownership.
    #[test]
    fn failed_terminal_record_retains_access_until_result_is_recorded() -> crate::error::Result<()>
    {
        let directory = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let root = RepositoryReservation::acquire_in(
            directory.path(),
            workspace.path(),
            RepositoryAccess::Write,
        )?;
        let canonical = canonical_workspace(workspace.path())?;
        let key = crate::plan::digest(canonical.to_str().unwrap().as_bytes());
        let record = directory
            .path()
            .join("harness")
            .join("state")
            .join(format!("v{}", crate::history::state::VERSION))
            .join("repository-operations")
            .join(format!("{key}.operations"))
            .join(format!("{}.json", root.id));
        let backup = record.with_extension("saved");
        std::fs::rename(&record, &backup)?;
        std::fs::create_dir(&record)?;
        let scope = root.scope();
        assert!(
            scope
                .enter(workspace.path(), RepositoryAccess::Write)
                .is_err()
        );
        drop(root);
        let source = lock_file(&directory.path().join(format!("{key}.lock")))?;
        assert!(matches!(
            source.try_lock_shared(),
            Err(std::fs::TryLockError::WouldBlock)
        ));
        assert!(matches!(
            RepositoryReservation::acquire_in(
                directory.path(),
                workspace.path(),
                RepositoryAccess::Read
            ),
            Err(RepositoryAccessError::Journal(JournalError::Io { .. }))
        ));
        std::fs::remove_dir(&record)?;
        std::fs::rename(&backup, &record)?;
        let next = RepositoryReservation::acquire_in(
            directory.path(),
            workspace.path(),
            RepositoryAccess::Read,
        )?;
        assert!(!record.exists());
        drop(next);
        source.try_lock()?;
        Ok(())
    }
}
