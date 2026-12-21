//! Bind trace writers to the Harness state lease and logging preference.

use std::path::{Path, PathBuf};

use forge_trace::{LogLevel, TraceError, TraceResult, TraceStorage, TraceStore};

use crate::storage::state::StateLease;
use forge_harness_storage::config_file::{self, Paths};

/// Open a trace lease and initialize state only for a new writer.
pub fn open(root: &Path) -> TraceResult<TraceStore> {
    open_workspace(root, "")
}

/// Open the trace lease with the workspace's logging preference on first use.
pub(crate) fn open_workspace(root: &Path, workspace: &str) -> TraceResult<TraceStore> {
    TraceStore::open(root, |root| {
        let saved = logging_level(root, workspace)
            .map_err(|source| TraceError::State(Box::new(source)))?;
        let lease = StateLease::open(root).map_err(|source| TraceError::State(Box::new(source)))?;
        Ok(LoggingStorage {
            root: root.to_owned(),
            lease,
            saved,
        })
    })
}

struct LoggingStorage {
    root: PathBuf,
    lease: StateLease,
    saved: Option<LogLevel>,
}

impl TraceStorage for LoggingStorage {
    fn directory(&self) -> &Path {
        self.lease.directory()
    }

    fn saved_level(&self) -> Option<LogLevel> {
        self.saved
    }

    fn save_level(&self, level: LogLevel) -> TraceResult<()> {
        save_logging_level(&self.root, level)
            .map_err(|source| TraceError::State(Box::new(source)))
    }
}

fn logging_level(root: &Path, workspace: &str) -> forge_harness_storage::Result<Option<LogLevel>> {
    let paths = Paths::load(root)?;
    let mut result = None;
    let workspace = (!workspace.is_empty()).then(|| Paths::workspace(workspace));
    for path in [paths.global, paths.user].into_iter().chain(workspace) {
        let layer: crate::settings::PortableSettings = config_file::section(&path, "settings")?;
        if let Some(level) = layer.logging {
            result = Some(level);
        }
    }
    Ok(result)
}

fn save_logging_level(root: &Path, level: LogLevel) -> forge_harness_storage::Result<()> {
    let path = Paths::load(root)?.user;
    let mut layer: crate::settings::PortableSettings = config_file::section(&path, "settings")?;
    layer.logging = Some(level);
    config_file::update(&path, "settings", &layer)
}
