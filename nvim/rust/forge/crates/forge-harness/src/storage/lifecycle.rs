use anyhow::{Context, Result, ensure};
use rusqlite::{TransactionBehavior, params};

use super::{SessionRuntimeOwner, SqliteStore, decode_current_session, encode, encode_session};
use crate::session::HarnessSession;
use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};

/// Grants metadata access only while the original runtime owner remains alive.
pub(crate) struct SessionMetadataWriter {
    data_root: std::path::PathBuf,
    session_id: String,
    owner: std::sync::Weak<SessionRuntimeOwner>,
    uses_event_history: bool,
}

impl SessionMetadataWriter {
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
        let mut store = if self.uses_event_history {
            SqliteStore::open_event_history(&self.data_root)?
        } else {
            SqliteStore::open(&self.data_root)?
        };
        let client_id = owner.client_id.clone();
        store.session_lock.insert(self.session_id.clone(), owner);
        store.rename_owned_session(&self.session_id, &client_id, name, expected_name, now_ms)
    }
}

impl SqliteStore {
    /// Confirm the direct source of a retained fork.
    pub(crate) fn session_forked_from(&self, session_id: &str, source: &str) -> Result<bool> {
        if self.uses_event_history() {
            return Ok(self.connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND parent_id = ?2 AND deleted = 0)",
                params![session_id, source],
                |row| row.get(0),
            )?);
        }
        Ok(self.list_session_event(session_id)?.iter().any(|event| {
            matches!(&event.detail, SessionEventKind::Forked { source_session_id, .. }
                if source_session_id == source)
        }))
    }

    /// Names a previously unnamed session without replacing a concurrent user rename.
    pub(crate) fn initialize_session_name(
        &mut self,
        session_id: &str,
        client_id: &str,
        name: &str,
    ) -> Result<HarnessSession> {
        if self.uses_event_history() {
            return self.event_session_change_automatic_name(
                session_id,
                client_id,
                name,
                |current| current.trim().is_empty(),
            );
        }
        self.session_owner(session_id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let payload: String = transaction.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [session_id],
            |row| row.get(0),
        )?;
        let mut session = decode_current_session(&payload)?.context("session format changed")?;
        ensure!(
            session.lease_owner.as_deref() == Some(client_id),
            "Harness session lease ownership changed"
        );
        if session.name.trim().is_empty() {
            session.name = name.to_owned();
            transaction.execute(
                "UPDATE session_record SET payload=?2 WHERE id=?1",
                params![session_id, encode_session(&session)?],
            )?;
        }
        transaction.commit()?;
        Ok(session)
    }

    /// Clear an automatically derived session name only while it still equals `derived_name`.
    ///
    /// Ordinary session saves preserve the stored name, so retracting the first prompt must
    /// clear it here. A rename committed after automatic naming keeps the user's name.
    pub(crate) fn release_session_name(
        &mut self,
        session_id: &str,
        client_id: &str,
        derived_name: &str,
    ) -> Result<HarnessSession> {
        if self.uses_event_history() {
            return self.event_session_change_automatic_name(
                session_id,
                client_id,
                "",
                |current| current == derived_name,
            );
        }
        self.session_owner(session_id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let payload: String = transaction.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [session_id],
            |row| row.get(0),
        )?;
        let mut session = decode_current_session(&payload)?.context("session format changed")?;
        ensure!(
            session.lease_owner.as_deref() == Some(client_id),
            "Harness session lease ownership changed"
        );
        if session.name == derived_name {
            session.name.clear();
            transaction.execute(
                "UPDATE session_record SET payload=?2 WHERE id=?1",
                params![session_id, encode_session(&session)?],
            )?;
        }
        transaction.commit()?;
        Ok(session)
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
            uses_event_history: self.uses_event_history(),
        })
    }

    /// Persists deletion intent before cleanup so interrupted filesystem work can resume safely.
    pub(crate) fn delete_session_with(
        &mut self,
        session_id: &str,
        cleanup: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        if self.uses_event_history() {
            let now_ms = crate::provider::retry::now_ms();
            if self.connection.version() != super::state::VERSION {
                // Plan file paths use the active version. A staged database must not clean it.
                return self.event_session_delete(session_id, now_ms, || Ok(()));
            }
            ensure!(
                !self.session_lock.contains_key(session_id),
                "cannot delete an owned session"
            );
            let _owner = self.acquire_runtime_lock(session_id)?;
            self.mark_event_session_deleted(session_id, now_ms)?;
            return self.sweep_event_session_deletions([(session_id.to_owned(), cleanup)]);
        }
        ensure!(
            !self.session_lock.contains_key(session_id),
            "cannot delete an owned session"
        );
        let _owner = self.acquire_runtime_lock(session_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        transaction.execute(
            "INSERT OR IGNORE INTO session_deletion(session_id) SELECT id FROM session_record WHERE id=?1",
            [session_id],
        )?;
        transaction.commit()?;
        cleanup().with_context(|| format!("clean up deleting Harness session {session_id}; deletion remains pending and can be retried"))?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for table in [
            "owner_command",
            "check_inbox_session",
            "check_inbox_operation",
            "check_inbox_submitted",
            "input_operation",
            "input_submitted",
            "input_session",
        ] {
            transaction.execute(
                &format!("DELETE FROM {table} WHERE session_id=?1"),
                [session_id],
            )?;
        }
        transaction.execute("DELETE FROM session_record WHERE id=?1", [session_id])?;
        transaction.commit()?;
        Ok(())
    }

    /// Completes interrupted deletions before a new runtime selects a session.
    pub(crate) fn recover_session_deletions(&mut self) -> Result<()> {
        if self.uses_event_history() {
            if self.connection.version() != super::state::VERSION {
                return Ok(());
            }
            return self.recover_event_session_deletions();
        }
        let pending: Vec<String> = {
            let mut statement = self
                .connection
                .prepare("SELECT session_id FROM session_deletion ORDER BY session_id")?;
            statement
                .query_map([], |row| row.get(0))?
                .collect::<rusqlite::Result<_>>()?
        };
        for session_id in pending {
            let root = self.data_root.clone();
            let result = self.delete_session_with(&session_id, || {
                crate::plan::PlanFileStore::new(&root, "")?.delete_session(&session_id)?;
                crate::input::SessionInputQueue::delete_persisted(&root, &session_id)
            });
            if let Err(error) = result
                && !error.is::<crate::session::SessionLeaseConflict>()
            {
                return Err(error);
            }
        }
        Ok(())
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

    /// Commits a name and its timeline event under the current owner and expected-name checks.
    pub(crate) fn rename_owned_session(
        &mut self,
        session_id: &str,
        client_id: &str,
        name: &str,
        expected_name: Option<&str>,
        now_ms: i64,
    ) -> Result<HarnessSession> {
        if self.uses_event_history() {
            return self.event_session_rename(session_id, client_id, name, expected_name, now_ms);
        }
        self.session_owner(session_id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let payload: String = transaction.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [session_id],
            |row| row.get(0),
        )?;
        let mut session = decode_current_session(&payload)?.context("session format changed")?;
        ensure!(
            session.lease_owner.as_deref() == Some(client_id),
            "Harness session lease ownership changed"
        );
        if let Some(expected_name) = expected_name {
            ensure!(
                session.name == expected_name,
                "Session name changed during generation"
            );
        }
        session.name = name.to_owned();
        session.updated_at_ms = now_ms;
        let event = SessionEventRecord {
            id: uuid::Uuid::new_v4().to_string(),
            session_id: session.id.clone(),
            owner: TimelineOwner::session(&session.id),
            created_at_ms: now_ms,
            detail: SessionEventKind::Renamed {
                name: session.name.clone(),
            },
        };
        transaction.execute(
            "UPDATE session_record SET payload=?2,updated_at_ms=?3 WHERE id=?1",
            params![session_id, encode_session(&session)?, now_ms],
        )?;
        transaction.execute(
            "INSERT INTO session_event_record(id,session_id,payload) VALUES(?1,?2,?3)",
            params![event.id, session_id, encode(&event)?],
        )?;
        transaction.commit()?;
        Ok(session)
    }
}
