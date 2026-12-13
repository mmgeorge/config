use crate::task::{Task, WorkflowSnapshot};
use anyhow::Result;
use forge_harness_storage::retention::objects::{self, WorkflowObjects};
use std::path::Path;

struct Workflow;
impl WorkflowObjects for Workflow {
    fn task_report(task: &str) -> Result<Option<String>> {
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
        check: &mut dyn FnMut() -> Result<()>,
        mark: impl FnMut(&str) -> Result<()>,
    ) -> Result<()> {
        crate::plan::capture_store::visit_objects(directory, check, mark)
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
    check: impl FnMut() -> Result<()>,
    on_complete: impl FnOnce() -> Result<()>,
) -> Result<Option<u64>> {
    objects::reclaim_idle_objects::<Workflow>(root, check, on_complete)
}

#[cfg(test)]
mod tests;
