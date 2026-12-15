//! Bind trace writers to the Harness state lease and logging preference.

use std::path::{Path, PathBuf};

use forge_trace::{LogLevel, TraceError, TraceResult, TraceStorage, TraceStore};

use crate::storage::{preferences, state::StateLease};

/// Open a trace lease and initialize state only for a new writer.
pub fn open(root: &Path) -> TraceResult<TraceStore> {
    TraceStore::open(root, |root| {
        let saved = preferences::host_get(root, "logging")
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
        preferences::host_set(&self.root, "logging", &level)
            .map_err(|source| TraceError::State(Box::new(source)))
    }
}
