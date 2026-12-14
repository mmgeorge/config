use std::{
    fs::{self, File, OpenOptions},
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

use crate::ensure;
use crate::{Context, Result};

/// Disposable-state contract shared by databases, journals, plans, and captured files.
pub use forge_exchange::state::VERSION;

/// Name of the history database inside this executable's state directory.
pub const HISTORY_DATABASE_NAME: &str = "state.sqlite3";

const LOCK_TIMEOUT: Duration = Duration::from_secs(5);
const LOCK_POLL_INTERVAL: Duration = Duration::from_millis(10);

/// Serializes bootstrap pragmas across processes before SQLite can acquire its own write lock.
pub fn bootstrap_lock(root: &Path, name: &str) -> Result<File> {
    exclusive_file_lock(
        &root.join(format!("{name}-schema.lock")),
        "database schema initialization",
    )
}

/// Hold an exclusive advisory lock on `path` across processes, waiting at most five seconds.
///
/// The returned file releases the lock when dropped. `purpose` names the protected operation in
/// errors so a busy lock reports what another process was doing.
pub fn exclusive_file_lock(path: &Path, purpose: &str) -> Result<File> {
    let lock = OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(path)
        .with_context(|| format!("open {purpose} lock {}", path.display()))?;
    wait_for_lock(&lock, File::try_lock, Instant::now())
        .with_context(|| format!("acquire {purpose} lock {}", path.display()))?;
    Ok(lock)
}

fn wait_for_lock(
    lock: &File,
    try_lock: fn(&File) -> std::result::Result<(), std::fs::TryLockError>,
    started: Instant,
) -> Result<()> {
    loop {
        match try_lock(lock) {
            Ok(()) => return Ok(()),
            Err(std::fs::TryLockError::WouldBlock) if started.elapsed() < LOCK_TIMEOUT => {
                #[expect(
                    clippy::disallowed_methods,
                    reason = "a file held by another process offers no wake signal"
                )]
                std::thread::sleep(LOCK_POLL_INTERVAL);
            }
            Err(std::fs::TryLockError::WouldBlock) => {
                crate::bail!("lock remained busy after 5 seconds")
            }
            Err(error) => return Err(error.into()),
        }
    }
}

/// Pin one executable's state version until its final storage user releases it.
#[derive(Clone, Debug)]
pub struct StateLease {
    directory: PathBuf,
    _file: std::sync::Arc<File>,
}

impl StateLease {
    /// Get the version directory protected by this lease.
    pub fn directory(&self) -> &Path {
        &self.directory
    }

    /// Acquire the current version while excluding directory cleanup.
    pub fn open(root: &Path) -> Result<Self> {
        Self::open_version(root, VERSION)
    }

    /// Acquire the selected schema's version lease before touching its directory.
    pub fn open_version(root: &Path, version: u32) -> Result<Self> {
        super::layout::prepare(root)?;
        fs::create_dir_all(root)?;
        let _admission = super::state::bootstrap_lock(root, "state")?;
        Self::open_admitted(root, version)
    }

    /// Acquire a shared version lease while the caller owns the state admission gate.
    fn open_admitted(root: &Path, version: u32) -> Result<Self> {
        let lease = version_lock(root, version)?;
        if version == VERSION {
            // Clear holds admission during its exclusive lease. An exclusive owner that
            // overlaps this admission is maintenance, which yields to the held gate.
            wait_for_lock(&lease, File::try_lock_shared, Instant::now())
                .context("acquire Forge state after object maintenance")?;
        } else {
            lease
                .try_lock_shared()
                .context("Forge state is being cleared")?;
        }
        let directory = version_directory(root, version);
        fs::create_dir_all(&directory)?;
        Ok(Self {
            directory,
            _file: std::sync::Arc::new(lease),
        })
    }
}

/// Own an idle version for storage maintenance without admitting new storage handles.
pub struct IdleVersion {
    directory: PathBuf,
    _lease: File,
    admission: File,
    admission_held: bool,
}

impl IdleVersion {
    /// Try to exclude existing owners and fresh admission without waiting for either.
    pub fn try_open(root: &Path, version: u32) -> Result<Option<Self>> {
        let directory = version_directory(root, version);
        let state = root.join("state");
        let locks = root.join("locks");
        for path in [root, state.as_path(), directory.as_path(), locks.as_path()] {
            match fs::symlink_metadata(path) {
                Ok(metadata) => ensure!(
                    metadata.is_dir() && !super::layout::is_link(path)?,
                    "state maintenance requires a plain directory: {}",
                    path.display()
                ),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
                Err(error) => {
                    return Err(error).with_context(|| format!("inspect {}", path.display()));
                }
            }
        }
        let admission = root.join("state-schema.lock");
        let lease = locks.join(format!("v{version}.lock"));
        for path in [&admission, &lease] {
            let metadata = fs::symlink_metadata(path)
                .with_context(|| format!("inspect maintenance lock {}", path.display()))?;
            ensure!(
                metadata.is_file() && !super::layout::is_link(path)?,
                "state maintenance requires a plain lock file: {}",
                path.display()
            );
        }
        let Some(admission) = try_exclusive_existing(&admission)? else {
            return Ok(None);
        };
        // A retired host can still own a version through its previous lock directory.
        if root
            .join("state-locks")
            .join(format!("v{version}.lock"))
            .try_exists()?
        {
            return Ok(None);
        }
        let Some(lease) = try_exclusive_existing(&lease)? else {
            return Ok(None);
        };
        admission
            .unlock()
            .context("release state maintenance admission gate")?;
        Ok(Some(Self {
            directory,
            _lease: lease,
            admission,
            admission_held: false,
        }))
    }

    /// Try to keep new storage admission closed while an exclusive maintenance operation commits.
    ///
    /// Return `false` when another opener or maintenance operation currently holds admission.
    pub fn hold_admission(&mut self) -> Result<bool> {
        if self.admission_held {
            return Ok(true);
        }
        match self.admission.try_lock() {
            Ok(()) => {
                self.admission_held = true;
                Ok(true)
            }
            Err(std::fs::TryLockError::WouldBlock) => Ok(false),
            Err(error) => Err(error).context("hold state admission during migration"),
        }
    }

    /// Locate files within the version protected by this lease.
    pub fn directory(&self) -> &Path {
        &self.directory
    }

    /// Downgrade exclusive maintenance ownership to a shared runtime lease.
    ///
    /// Require the admission lock from `hold_admission` and retain it while changing version lock
    /// modes, so cleanup and new storage opens cannot enter between migration and runtime.
    pub fn into_state_lease(self) -> Result<StateLease> {
        let Self {
            directory,
            _lease,
            admission,
            admission_held,
        } = self;
        ensure!(
            admission_held,
            "state admission must stay closed during migration handoff"
        );
        _lease
            .unlock()
            .context("release exclusive Forge state lease after migration")?;
        _lease
            .try_lock_shared()
            .context("retain Forge state lease after migration")?;
        admission
            .unlock()
            .context("release state admission after migration")?;
        Ok(StateLease {
            directory,
            _file: std::sync::Arc::new(_lease),
        })
    }

    /// Check for waiting admission without waiting under the exclusive version lease.
    pub fn admission_available(&self) -> Result<bool> {
        if self.admission_held {
            return Ok(false);
        }
        match self.admission.try_lock() {
            Ok(()) => {
                self.admission
                    .unlock()
                    .context("release state maintenance admission probe")?;
                Ok(true)
            }
            Err(std::fs::TryLockError::WouldBlock) => Ok(false),
            Err(error) => Err(error).context("probe state maintenance admission gate"),
        }
    }
}

fn try_exclusive_existing(path: &Path) -> Result<Option<File>> {
    let file = OpenOptions::new().read(true).write(true).open(path)?;
    match file.try_lock() {
        Ok(()) => Ok(Some(file)),
        Err(std::fs::TryLockError::WouldBlock) => Ok(None),
        Err(error) => Err(error).with_context(|| format!("lock {}", path.display())),
    }
}

/// Locate this executable's disposable files without consulting another host's version.
pub fn directory(root: &Path) -> PathBuf {
    version_directory(root, VERSION)
}

/// Locate the directory owned by one schema version.
pub fn version_directory(root: &Path, version: u32) -> PathBuf {
    root.join("state").join(format!("v{version}"))
}

/// Locate this executable's history database.
pub fn database(root: &Path) -> PathBuf {
    directory(root).join(HISTORY_DATABASE_NAME)
}

/// Report each retained directory independently after attempting every eligible version.
#[derive(Debug, serde::Serialize)]
pub struct ClearReport {
    /// Whether this executable has no remaining disposable state.
    pub current_cleared: bool,
    /// Version directories completely removed.
    pub removed: Vec<PathBuf>,
    /// Version directories that could not be completely removed.
    pub retained: Vec<ClearFailure>,
}

/// Explain why one version remains without treating partial deletion as complete success.
#[derive(Debug, serde::Serialize)]
pub struct ClearFailure {
    /// Directory retained by cleanup.
    pub path: PathBuf,
    /// Rendered cleanup failure for command consumers.
    pub message: String,
}

/// Coordinate retired repository journals with the owner that controls their locks.
#[derive(Clone, Copy)]
pub struct RetiredJournals {
    /// Check every old journal before layout reset changes any files.
    pub preflight: fn() -> Result<Vec<PathBuf>>,
    /// Reacquire exclusive access before removing one preflighted journal.
    pub remove: fn(&Path) -> Result<()>,
}

/// Delete unlocked disposable versions while holding each version's repository guard.
pub fn clear<Guard>(
    root: &Path,
    journals: RetiredJournals,
    reserve: impl Fn(&Path) -> Result<Guard>,
) -> Result<ClearReport> {
    if super::layout::clear_legacy(root, journals)? {
        return Ok(ClearReport {
            current_cleared: true,
            removed: vec![root.to_owned()],
            retained: Vec::new(),
        });
    }
    fs::create_dir_all(root)?;
    let _admission = super::state::bootstrap_lock(root, "state")?;
    // Retired global journals can outlive every session that originally referenced them.
    for journal in (journals.preflight)()? {
        (journals.remove)(&journal)?;
    }
    let state = root.join("state");
    let mut report = ClearReport {
        current_cleared: true,
        removed: Vec::new(),
        retained: Vec::new(),
    };
    match fs::symlink_metadata(&state) {
        Ok(metadata) => ensure!(
            metadata.is_dir() && !super::layout::is_link(&state)?,
            "Forge state root is not a plain directory"
        ),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(report),
        Err(error) => return Err(error).context("inspect Forge state root"),
    }
    let entries = fs::read_dir(&state)
        .context("read Forge state versions")?
        .collect::<std::io::Result<Vec<_>>>()
        .context("enumerate Forge state versions")?;
    for entry in entries {
        let path = entry.path();
        let name = entry.file_name();
        let version = name
            .to_str()
            .and_then(|name| name.strip_prefix('v'))
            .and_then(|name| name.parse::<u32>().ok());
        let result = (|| -> Result<()> {
            let version = version.context("unrecognized state directory")?;
            ensure!(
                entry.file_type()?.is_dir() && !super::layout::is_link(&path)?,
                "state version is not a directory"
            );
            let _lease = clear_version_lock(root, version)?;
            let legacy_path = root.join("state-locks").join(format!("v{version}.lock"));
            let legacy_lease = if legacy_path.try_exists()? {
                let legacy = OpenOptions::new()
                    .read(true)
                    .write(true)
                    .open(&legacy_path)?;
                legacy
                    .try_lock()
                    .context("state version is locked by a retired Forge host")?;
                Some(legacy)
            } else {
                None
            };
            let mut owners = super::layout::CleanupOwnership::default();
            owners.inspect(&path)?;
            let repositories = reserve(&path)?;
            owners.close_databases();
            fs::remove_dir_all(&path).with_context(|| format!("delete {}", path.display()))?;
            drop(repositories);
            drop(legacy_lease);
            Ok(())
        })();
        match result {
            Ok(()) => report.removed.push(path),
            Err(error) => report.retained.push(ClearFailure {
                path,
                message: error.chain_display(),
            }),
        }
    }
    if report.retained.is_empty()
        && let Err(error) = fs::remove_dir(&state)
    {
        report.retained.push(ClearFailure {
            path: state,
            message: format!("remove empty Forge state directory: {error}"),
        });
    }
    report.current_cleared = !directory(root).try_exists()?;
    Ok(report)
}

/// Keep lock inodes outside disposable directories so deletion cannot split ownership.
fn version_lock(root: &Path, version: u32) -> Result<File> {
    let locks = root.join("locks");
    fs::create_dir_all(&locks)?;
    Ok(OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(locks.join(format!("v{version}.lock")))?)
}

fn clear_version_lock(root: &Path, version: u32) -> Result<File> {
    let lease = version_lock(root, version)?;
    let Err(error) = lease.try_lock() else {
        return Ok(lease);
    };
    if version == VERSION && matches!(error, std::fs::TryLockError::WouldBlock) {
        // Under admission, a shared probe distinguishes maintenance from live owners.
        match lease.try_lock_shared() {
            Err(std::fs::TryLockError::WouldBlock) => {
                wait_for_lock(&lease, File::try_lock, Instant::now())
                    .context("acquire version for clear after object maintenance")?;
                return Ok(lease);
            }
            Ok(()) => {}
            Err(error) => return Err(error).context("inspect state version lease"),
        }
    }
    Err(error).context("state version is locked by a running Forge host")
}
