use crate::error::Result;
use crate::task::{Task, WorkflowSnapshot};
use forge_harness_storage::retention::objects::{self, WorkflowObjects};
use std::path::Path;

struct Workflow;
impl WorkflowObjects for Workflow {
    fn task_report(task: &str) -> forge_harness_storage::Result<Option<String>> {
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
        check: &mut dyn FnMut() -> forge_harness_storage::Result<()>,
        mut mark: impl FnMut(&str) -> forge_harness_storage::Result<()>,
    ) -> forge_harness_storage::Result<()> {
        crate::plan::capture_store::visit_objects(
            directory,
            &mut || check().map_err(Into::into),
            |key| mark(key).map_err(Into::into),
        )
        .map_err(Into::into)
    }
}

/// Reclaim unreferenced SHA-256 files while this executable's indexed store is idle.
///
/// Existing ownership, a waiting admission, or the absence of indexed state yields `None`.
/// The caller may interrupt through `check`. On success, `on_complete` runs under the same
/// exclusive lease and may retire the pending work. A retry rebuilds marks before deletion.
///
/// # Errors
///
/// An invalid or unreadable root prevents the sweep. An interrupted sweep may already have
/// removed some files whose absence from the complete root set was proved.
pub fn reclaim_idle_objects(
    root: &Path,
    mut check: impl FnMut() -> Result<()>,
    on_complete: impl FnOnce() -> Result<()>,
) -> Result<Option<u64>> {
    objects::reclaim_idle_objects::<Workflow>(
        root,
        || check().map_err(Into::into),
        || on_complete().map_err(Into::into),
    )
    .map_err(crate::HarnessError::from)
}
