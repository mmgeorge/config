/// Disposable-state contract shared by databases, journals, plans, and captured
/// files.
pub use forge_exchange::state::VERSION;
use {
  crate::{Context, Result, ensure},
  std::{
    fs::{self, File, OpenOptions},
    path::{Path, PathBuf},
    sync::atomic::{AtomicBool, Ordering},
    time::{Duration, Instant},
  },
};

/// Name of the history database inside this executable's state directory.
pub(crate) const HISTORY_DATABASE_NAME: &str = "state.sqlite3";

const LOCK_TIMEOUT: Duration = Duration::from_secs(5);
const LOCK_POLL_INTERVAL: Duration = Duration::from_millis(10);

/// Serializes bootstrap pragmas across processes before SQLite can acquire its
/// own write lock.
pub(crate) fn bootstrap_lock(root: &Path, name: &str) -> Result<File> {
  exclusive_file_lock(&root.join(format!("{name}-schema.lock")), "database schema initialization")
}

/// Hold an exclusive advisory lock on `path` across processes, waiting at most
/// five seconds.
///
/// The returned file releases the lock when dropped. `purpose` names the
/// protected operation in errors so a busy lock reports what another process
/// was doing.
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
      },
      Err(std::fs::TryLockError::WouldBlock) => {
        crate::bail!("lock remained busy after 5 seconds")
      },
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

  /// Acquire a shared version lease while the caller owns the state admission
  /// gate.
  fn open_admitted(root: &Path, version: u32) -> Result<Self> {
    let lease = version_lock(root, version)?;
    if version == VERSION {
      // Current-version maintenance yields when it sees a waiting state opener.
      wait_for_lock(&lease, File::try_lock_shared, Instant::now())
        .context("acquire Forge state after object maintenance")?;
    }
    else {
      lease
        .try_lock_shared()
        .context("Forge state is being pruned")?;
    }
    let directory = version_directory(root, version);
    fs::create_dir_all(&directory)?;
    Ok(Self {
      directory,
      _file: std::sync::Arc::new(lease),
    })
  }
}

impl forge_checkpoint::ObjectLease for StateLease {
  fn directory(&self) -> &Path {
    self.directory()
  }
}

/// Own an idle version for storage maintenance without admitting new storage
/// handles.
pub struct IdleVersion {
  directory: PathBuf,
  _lease: File,
  admission: File,
}

impl IdleVersion {
  /// Try to exclude existing owners and fresh admission without waiting for
  /// either.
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
        },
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
    let Some(admission) = try_exclusive_existing(&admission)?
    else {
      return Ok(None);
    };
    let Some(lease) = try_exclusive_existing(&lease)?
    else {
      return Ok(None);
    };
    admission
      .unlock()
      .context("release state maintenance admission gate")?;
    Ok(Some(Self {
      directory,
      _lease: lease,
      admission,
    }))
  }

  /// Locate files within the version protected by this lease.
  pub fn directory(&self) -> &Path {
    &self.directory
  }

  /// Check for waiting admission without waiting under the exclusive version
  /// lease.
  pub fn admission_available(&self) -> Result<bool> {
    match self.admission.try_lock() {
      Ok(()) => {
        self
          .admission
          .unlock()
          .context("release state maintenance admission probe")?;
        Ok(true)
      },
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

/// Locate this executable's disposable files without consulting another host's
/// version.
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

/// Summarize work on recognized state versions older than this executable's
/// version.
#[derive(Debug, Default)]
pub struct ObsoleteVersions {
  /// Versions removed completely.
  pub removed_versions: Vec<u32>,
  /// Versions retained because admission was busy or pruning was cancelled.
  pub skipped_versions: Vec<u32>,
  /// Errors that prevented complete removal of a version.
  pub version_failures: Vec<VersionPruneFailure>,
}

/// Explain an obsolete version's cleanup failure.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
pub struct VersionPruneFailure {
  /// State version that remains.
  pub version: u32,
  /// Cleanup error and its causes.
  pub message: String,
}

/// Remove idle obsolete state while preserving active, current, and newer
/// versions.
pub fn prune_obsolete<Guard>(
  root: &Path,
  cancelled: &AtomicBool,
  reserve: impl Fn(&Path) -> Result<Guard>,
) -> Result<ObsoleteVersions> {
  let mut report = ObsoleteVersions::default();
  for version in obsolete_versions(root)? {
    if cancelled.load(Ordering::Acquire) {
      report.skipped_versions.push(version);
      continue;
    }
    match prune_version(root, version, cancelled, &reserve) {
      Ok(true) => report.removed_versions.push(version),
      Ok(false) => report.skipped_versions.push(version),
      Err(error) => report.version_failures.push(VersionPruneFailure {
        version,
        message: error.chain_display(),
      }),
    }
  }
  Ok(report)
}

fn obsolete_versions(root: &Path) -> Result<Vec<u32>> {
  let state = root.join("state");
  match fs::symlink_metadata(&state) {
    Ok(metadata) => ensure!(
      metadata.is_dir() && !super::layout::is_link(&state)?,
      "Forge state root is not a plain directory"
    ),
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(Vec::new()),
    Err(error) => return Err(error).context("inspect Forge state root"),
  }
  super::layout::prepare(root)?;
  let mut versions = Vec::new();
  for entry in fs::read_dir(&state).context("read Forge state versions")? {
    let entry = entry?;
    if let Some(version) = entry.file_name().to_str().and_then(obsolete_version) {
      versions.push(version);
    }
  }
  versions.sort_unstable();
  Ok(versions)
}

fn obsolete_version(name: &str) -> Option<u32> {
  let version = name.strip_prefix('v')?.parse().ok()?;
  (version > 0 && version < VERSION && name == format!("v{version}")).then_some(version)
}

fn prune_version<Guard>(
  root: &Path,
  version: u32,
  cancelled: &AtomicBool,
  reserve: &impl Fn(&Path) -> Result<Guard>,
) -> Result<bool> {
  let Some(lease) = IdleVersion::try_open(root, version)?
  else {
    return Ok(false);
  };
  let path = lease.directory();
  let should_continue = || Ok(!cancelled.load(Ordering::Acquire) && lease.admission_available()?);
  let mut owners = super::layout::CleanupOwnership::default();
  if !owners.inspect(path, &should_continue)? {
    return Ok(false);
  }
  let _repositories = reserve(path)?;
  if !should_continue()? {
    return Ok(false);
  }
  owners.close_databases();
  fs::remove_dir_all(path).with_context(|| format!("delete {}", path.display()))?;
  Ok(true)
}

/// Keep lock inodes outside disposable directories so deletion cannot split
/// ownership.
fn version_lock(root: &Path, version: u32) -> Result<File> {
  let locks = root.join("locks");
  fs::create_dir_all(&locks)?;
  Ok(
    OpenOptions::new()
      .create(true)
      .truncate(false)
      .read(true)
      .write(true)
      .open(locks.join(format!("v{version}.lock")))?,
  )
}
