use crate::session::tasks::{Task, WorkflowSnapshot};
use forge_history::retention::objects::WorkflowObjects;
use std::path::Path;

pub(super) struct Workflow;
impl WorkflowObjects for Workflow {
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
