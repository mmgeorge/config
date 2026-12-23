use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};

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
        opening_exchange_id: Option<&str>,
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
        store.event_session_rename(
            &self.session_id,
            &client_id,
            name,
            expected_name,
            opening_exchange_id,
            now_ms,
        )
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

    /// Hide the session and its history from ordinary reads. Physical pruning is explicit.
    pub fn delete_session(&mut self, session_id: &str) -> Result<()> {
        let now_ms = SystemClock.now_ms();
        ensure!(
            !self.session_lock.contains_key(session_id),
            "cannot delete an owned session"
        );
        let _owner = self.acquire_runtime_lock(session_id)?;
        self.mark_event_session_deleted(session_id, now_ms)
    }
}
