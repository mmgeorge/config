use crate::task::{Task, WorkflowSnapshot};
use forge_harness_storage::retention::objects::WorkflowObjects;
use std::path::Path;

pub(super) struct Workflow;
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
