//! Hold an exclusive session file lock and share its committed name.

use std::fs;

use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};

use super::{HistoryStore, state};
use crate::session::SessionInfo;

/// Hold the session's file lock and share its latest name with the editor.
pub(super) struct SessionLease {
    pub(super) client_id: String,
    name: std::sync::Mutex<Option<String>>,
    _lock: fs::File,
}

impl SessionLease {
    /// Publish the initial name unless the name writer has already committed a successor.
    pub(super) fn initialize_name(&self, name: &str) {
        self.name
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get_or_insert_with(|| name.to_owned());
    }

    /// Publish an accepted name while the history writer still excludes the next name write.
    pub(super) fn publish_name(&self, name: &str) {
        *self
            .name
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(name.to_owned());
    }
}

/// Metadata access tied to the original session lease.
pub(crate) struct SessionMetadataWriter {
    data_root: std::path::PathBuf,
    session_id: String,
    lease: std::sync::Weak<SessionLease>,
}

impl SessionMetadataWriter {
    /// Read the last committed session name from memory.
    pub(crate) fn published_name(&self) -> Option<String> {
        let lease = self.lease.upgrade()?;
        lease
            .name
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Keep the session lease alive through the name update.
    pub(crate) fn rename(
        &self,
        name: &str,
        expected_name: Option<&str>,
        opening_exchange_id: Option<&str>,
        now_ms: i64,
    ) -> Result<SessionInfo> {
        let lease = self
            .lease
            .upgrade()
            .context("session runtime ownership ended")?;
        #[expect(
            clippy::disallowed_methods,
            reason = "metadata writes lease an independent history connection"
        )]
        let mut store = HistoryStore::open(&self.data_root)?;
        let client_id = lease.client_id.clone();
        store.session_leases.insert(self.session_id.clone(), lease);
        store.rename_session(
            &self.session_id,
            &client_id,
            name,
            expected_name,
            opening_exchange_id,
            now_ms,
        )
    }
}

impl HistoryStore {
    /// Hold the file lock until this session releases its lease.
    pub(crate) fn lock_session(&mut self, session_id: &str, client_id: &str) -> Result<()> {
        if let Some(lease) = self.acquire_new_session_lease(session_id, client_id)? {
            self.session_leases
                .insert(session_id.to_owned(), std::sync::Arc::new(lease));
        }
        Ok(())
    }

    /// Release one session lease only when the requesting client still owns it.
    pub fn release_session_lease(&mut self, id: &str, client_id: &str) -> Result<()> {
        if self.session_leases.contains_key(id) {
            self.session_lease(id, client_id)?;
            self.session_leases.remove(id);
        }
        Ok(())
    }

    /// Check whether this or another process holds the session lock.
    ///
    /// Release the lock immediately if acquired. A missing file means the session is unlocked.
    pub(crate) fn session_locked(&self, session_id: &str) -> Result<bool> {
        let probe = match fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(self.session_lock_path(session_id))
        {
            Ok(probe) => probe,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(false),
            Err(error) => return Err(error.into()),
        };
        match probe.try_lock() {
            Ok(()) => Ok(false),
            Err(fs::TryLockError::WouldBlock) => Ok(true),
            Err(fs::TryLockError::Error(error)) => Err(error.into()),
        }
    }

    /// Allow metadata updates without keeping the session lease alive.
    pub(crate) fn session_metadata_writer(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<SessionMetadataWriter> {
        let lease = self.session_lease(session_id, client_id)?;
        Ok(SessionMetadataWriter {
            data_root: self.data_root.clone(),
            session_id: session_id.to_owned(),
            lease: std::sync::Arc::downgrade(lease),
        })
    }

    /// Hide the session and its history from ordinary reads. Physical pruning is explicit.
    pub fn delete_session(&mut self, session_id: &str) -> Result<()> {
        let now_ms = SystemClock.now_ms();
        ensure!(
            !self.session_leases.contains_key(session_id),
            "cannot delete an owned session"
        );
        let _lock = self.lock_session_file(session_id)?;
        self.mark_session_deleted(session_id, now_ms)
    }

    /// Lock a session without changing this store until the caller is ready to attach it.
    /// Return `None` if the same client already holds the lease.
    pub(super) fn acquire_new_session_lease(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<Option<SessionLease>> {
        if let Some(lease) = self.session_leases.get(session_id) {
            crate::error::ensure!(
                lease.client_id == client_id,
                "Harness session lease ownership changed"
            );
            return Ok(None);
        }
        let lock = self.lock_session_file(session_id)?;
        Ok(Some(SessionLease {
            client_id: client_id.to_owned(),
            name: std::sync::Mutex::new(None),
            _lock: lock,
        }))
    }

    /// Get the session lease held by the requesting client.
    pub(super) fn session_lease(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<&std::sync::Arc<SessionLease>> {
        self.session_leases
            .get(session_id)
            .filter(|lease| lease.client_id == client_id)
            .context("session requires current runtime ownership")
    }

    /// Acquire the file lock for a session lease or deletion.
    pub(super) fn lock_session_file(&self, session_id: &str) -> Result<fs::File> {
        let path = self.session_lock_path(session_id);
        if let Some(directory) = path.parent() {
            fs::create_dir_all(directory)?;
        }
        let lock = fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(&path)?;
        match lock.try_lock() {
            Ok(()) => {}
            Err(fs::TryLockError::WouldBlock) => {
                return Err(crate::session::SessionLeaseConflictError {
                    session_id: session_id.to_owned(),
                }
                .into());
            }
            Err(fs::TryLockError::Error(error)) => return Err(error.into()),
        }
        Ok(lock)
    }

    /// Locate the session lock file shared by host processes.
    fn session_lock_path(&self, session_id: &str) -> std::path::PathBuf {
        state::version_directory(&self.data_root, state::VERSION)
            // Hosts must agree on the existing lock directory.
            .join("session-owner")
            .join(format!(
                "{}.lock",
                crate::session::planning::digest(session_id.as_bytes())
            ))
    }
}
