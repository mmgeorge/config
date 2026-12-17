use crate::error::Result;
use crate::plan::{remove_session_plan_files, remove_unreachable_submitted_revision};
use crate::storage::SqliteStore;
use forge_harness_storage::retention::{objects, sweep};
use forge_harness_storage::state::{self, IdleVersion};
use std::path::Path;

/// Sweep tombstoned history and unreferenced objects under the same exclusive state lease.
///
/// Returns the number of reclaimed objects, or `None` when an owner holds the lease or is
/// waiting to open. An interrupted pass can be rerun after the version becomes idle.
pub fn prune_history(root: &Path) -> Result<Option<u64>> {
    let Some(lease) = IdleVersion::try_open(root, state::VERSION)? else {
        return match state::directory(root).symlink_metadata() {
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Some(0)),
            Err(error) => Err(error.into()),
            Ok(_) => Ok(None),
        };
    };
    let mut preempted = false;
    let mut check = || {
        if !lease.admission_available()? {
            preempted = true;
            forge_harness_storage::bail!("Forge pruning yielded to state admission");
        }
        Ok(())
    };
    let result: forge_harness_storage::Result<u64> = (|| {
        check()?;
        let version_root = lease.directory();
        let mut connection = sweep::open_history(&lease)?;
        let tombstones = forge_harness_storage::session::metadata::tombstones(&connection)?;
        if !tombstones.is_empty() {
            check()?;
            sweep::sweep(
                &mut connection,
                tombstones.into_iter().map(|id| {
                    let session = id.clone();
                    (id, move || {
                        remove_session_plan_files(version_root, &session).map_err(Into::into)
                    })
                }),
                super::graph::task_checkpoints,
                |session, plan, revision| {
                    remove_unreachable_submitted_revision(version_root, session, plan, revision)
                        .map_err(Into::into)
                },
            )?;
        }
        drop(connection);
        let removed = objects::collect::<super::objects::Workflow>(&lease, &mut check)?;
        check()?;
        sweep::remove_old_reclamation_marker(&lease)?;
        Ok(removed)
    })();
    if preempted {
        return Ok(None);
    }
    result.map(Some).map_err(crate::HarnessError::from)
}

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
}
