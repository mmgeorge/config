use crate::error::Result;
use crate::storage::SqliteStore;
use forge_harness_storage::retention::sweep;

impl SqliteStore {
    /// Commit the deletion marker before any dependent work can be reclaimed.
    pub(in crate::storage) fn mark_event_session_deleted(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        super::super::session::mark_deleted(&self.connection, session_id, now_ms)?;
        Ok(())
    }

    /// Reclaim unreachable facts while the caller holds each candidate's runtime lock.
    ///
    /// The cleanup callback removes only the unreachable session's files. If it fails, retain
    /// the marker and database references so the same cleanup can restart.
    pub(in crate::storage) fn sweep_event_session_deletions<Cleanup: FnOnce() -> Result<()>>(
        &mut self,
        candidates: impl IntoIterator<Item = (String, Cleanup)>,
    ) -> Result<()> {
        let version_root = crate::storage::state::version_directory(
            &self.data_root,
            crate::storage::state::VERSION,
        );

        sweep::validate_directory(&version_root)?;
        let plan_files = self.event_plan_files()?;
        let candidates = candidates.into_iter().map(|(session, cleanup)| {
            (session, move || {
                cleanup().map_err(forge_harness_storage::StorageError::from)
            })
        });
        sweep::sweep(
            &mut self.connection,
            &version_root,
            candidates,
            super::graph::task_checkpoints,
            |session, plan, revision| {
                plan_files
                    .remove_unreachable_submitted_revision(session, plan, revision)
                    .map_err(forge_harness_storage::StorageError::from)
            },
        )
        .map_err(crate::HarnessError::from)
    }
}
