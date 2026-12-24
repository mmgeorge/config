use super::HistoryStore;
use crate::error::Result;
use crate::session::planning::{remove_session_plan_files, remove_unreachable_submitted_revision};
use crate::session::tasks::{Task, WorkflowSnapshot};
use forge_history::retention::{objects, objects::WorkflowObjects, sweep};
use forge_history::state::{self, IdleVersion};
use std::collections::BTreeSet;
use std::path::Path;

struct TaskObjects;
impl WorkflowObjects for TaskObjects {
    fn task_report(task: &str) -> forge_history::Result<Option<String>> {
        let task: Task = crate::codec::from_str(task)?;
        if let WorkflowSnapshot::Implement { execution } = &task.workflow {
            return Ok(execution
                .record
                .implementation_report
                .as_ref()
                .map(|report| report.object_id.clone()));
        }
        Ok(None)
    }
    fn visit_captures(
        directory: &Path,
        check: &mut dyn FnMut() -> forge_history::Result<()>,
        mut mark: impl FnMut(&str) -> forge_history::Result<()>,
    ) -> forge_history::Result<()> {
        crate::session::planning::capture_store::visit_objects(
            directory,
            &mut || check().map_err(Into::into),
            |key| mark(key).map_err(Into::into),
        )
        .map_err(Into::into)
    }
}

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
            forge_history::bail!("Forge pruning yielded to state admission");
        }
        Ok(())
    };
    let result: forge_history::Result<u64> = (|| {
        check()?;
        let version_root = lease.directory();
        let mut connection = sweep::open_history(&lease)?;
        let tombstones = forge_history::session::metadata::tombstones(&connection)?;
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
                task_checkpoints,
                |session, plan, revision| {
                    remove_unreachable_submitted_revision(version_root, session, plan, revision)
                        .map_err(Into::into)
                },
            )?;
        }
        drop(connection);
        let removed = objects::collect::<TaskObjects>(&lease, &mut check)?;
        check()?;
        Ok(removed)
    })();
    if preempted {
        return Ok(None);
    }
    result.map(Some).map_err(crate::HarnessError::from)
}

impl HistoryStore {
    /// Commit the deletion marker before any dependent work can be reclaimed.
    pub(in crate::history) fn mark_session_deleted(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        super::session::mark_deleted(&self.connection, session_id, now_ms)?;
        Ok(())
    }
}

fn task_checkpoints(
    json: &str,
    checkpoints: &mut BTreeSet<String>,
) -> forge_history::Result<()> {
    let task: Task = crate::codec::from_str(json)?;
    match &task.workflow {
        WorkflowSnapshot::Goal { goal } => {
            checkpoints.extend(goal.workspace_checkpoint.iter().cloned());
        }
        WorkflowSnapshot::Implement { execution } => {
            checkpoints.extend(
                execution
                    .record
                    .baseline_checkpoint
                    .iter()
                    .chain(&execution.record.workspace_checkpoint)
                    .cloned(),
            );
        }
        WorkflowSnapshot::Plan { .. } => {}
    }
    Ok(())
}

#[cfg(test)]
mod tests;
