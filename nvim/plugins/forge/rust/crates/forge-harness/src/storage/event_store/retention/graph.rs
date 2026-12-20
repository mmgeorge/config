//! Resolve task-owned checkpoint references during retention.
use crate::task::{Task, WorkflowSnapshot};
#[cfg(test)]
use forge_harness_storage::retention::graph::RetainedHistory;
#[cfg(test)]
use rusqlite::Connection;
use std::collections::BTreeSet;

#[cfg(test)]
pub(super) fn retained_history(
    connection: &Connection,
    deleting: &BTreeSet<String>,
) -> crate::error::Result<RetainedHistory> {
    forge_harness_storage::retention::graph::retained_history(
        connection,
        deleting,
        task_checkpoints,
    )
    .map_err(crate::HarnessError::from)
}

pub(super) fn task_checkpoints(
    json: &str,
    checkpoints: &mut BTreeSet<String>,
) -> forge_harness_storage::Result<()> {
    let task: Task = crate::codec::from_str(json)?;
    match &task.workflow {
        WorkflowSnapshot::Goal { goal } => {
            checkpoints.extend(goal.observed_checkpoint.iter().cloned());
        }
        WorkflowSnapshot::Implement { execution } => {
            checkpoints.extend(
                execution
                    .record
                    .baseline_checkpoint
                    .iter()
                    .chain(&execution.record.observed_checkpoint)
                    .cloned(),
            );
        }
        WorkflowSnapshot::Plan { .. } => {}
    }
    Ok(())
}
