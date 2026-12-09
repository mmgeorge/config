use anyhow::{Context, Result, ensure};
use rusqlite::params;

use super::{SessionRuntimeOwner, SqliteStore};
use crate::session::HarnessSession;

/// Grants metadata access only while the original runtime owner remains alive.
pub(crate) struct SessionMetadataWriter {
    data_root: std::path::PathBuf,
    session_id: String,
    owner: std::sync::Weak<SessionRuntimeOwner>,
}

impl SessionMetadataWriter {
    /// Read the runtime owner's last committed name without reading history.
    pub(crate) fn published_name(&self) -> Option<String> {
        let owner = self.owner.upgrade()?;
        owner
            .name
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Pins runtime ownership while committing an independent name update.
    pub(crate) fn rename(
        &self,
        name: &str,
        expected_name: Option<&str>,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        let owner = self
            .owner
            .upgrade()
            .context("session runtime ownership ended")?;
        #[expect(
            clippy::disallowed_methods,
            reason = "history clearing must hold the only handle of the version it deletes"
        )]
        let mut store = SqliteStore::open(&self.data_root)?;
        let client_id = owner.client_id.clone();
        store.session_lock.insert(self.session_id.clone(), owner);
        store.rename_owned_session(&self.session_id, &client_id, name, expected_name, now_ms)
    }
}

impl SessionRuntimeOwner {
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

impl SqliteStore {
    /// Confirm the direct source of a retained fork.
    pub(crate) fn session_forked_from(&self, session_id: &str, source: &str) -> Result<bool> {
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session JOIN fork ON fork.session_id = session.id WHERE session.id = ?1 AND session.parent_id = ?2 AND session.deleted = 0)",
            params![session_id, source],
            |row| row.get(0),
        )?)
    }

    /// Captures revocable metadata access without extending the runtime owner's lifetime.
    pub(crate) fn session_metadata_writer(
        &self,
        session_id: &str,
        client_id: &str,
    ) -> Result<SessionMetadataWriter> {
        let owner = self.session_owner(session_id, client_id)?;
        Ok(SessionMetadataWriter {
            data_root: self.data_root.clone(),
            session_id: session_id.to_owned(),
            owner: std::sync::Arc::downgrade(owner),
        })
    }

    /// Persists deletion intent before cleanup so interrupted filesystem work can resume safely.
    pub(crate) fn delete_session_with(
        &mut self,
        session_id: &str,
        cleanup: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        let now_ms = crate::provider::retry::now_ms();
        ensure!(
            !self.session_lock.contains_key(session_id),
            "cannot delete an owned session"
        );
        let _owner = self.acquire_runtime_lock(session_id)?;
        self.mark_event_session_deleted(session_id, now_ms)?;
        self.sweep_event_session_deletions([(session_id.to_owned(), cleanup)])
    }

    /// Completes interrupted deletions before a new runtime selects a session.
    pub(crate) fn recover_session_deletions(&mut self) -> Result<()> {
        self.recover_event_session_deletions()
    }

    fn recover_event_session_deletions(&mut self) -> Result<()> {
        let root = self.data_root.clone();
        let mut owners = Vec::new();
        let mut pending = Vec::new();
        for session_id in self.event_session_tombstones()? {
            match self.acquire_runtime_lock(&session_id) {
                Ok(owner) => {
                    owners.push(owner);
                    pending.push(session_id);
                }
                Err(error) if error.is::<crate::session::SessionLeaseConflict>() => continue,
                Err(error) => return Err(error),
            }
        }
        if pending.is_empty() {
            return Ok(());
        }
        let root = &root;
        let result = self.sweep_event_session_deletions(pending.into_iter().map(|session_id| {
            (session_id.clone(), move || {
                crate::plan::PlanFileStore::new(root, "")?.delete_session(&session_id)
            })
        }));
        drop(owners);
        result
    }

    /// Commit and publish the name under current owner and expected-name checks.
    pub(crate) fn rename_owned_session(
        &mut self,
        session_id: &str,
        client_id: &str,
        name: &str,
        expected_name: Option<&str>,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        self.event_session_rename(session_id, client_id, name, expected_name, now_ms)
    }
}
