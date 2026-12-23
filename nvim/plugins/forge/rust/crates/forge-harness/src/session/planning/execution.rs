use super::{DeclarationDesign, PlanDocument};
use crate::error::{Context, Result};
use crate::session::state::ExecutionControlReply;
#[cfg(test)]
use std::collections::BTreeMap;
use std::path::Path;
use tokio::sync::{mpsc, oneshot};

pub use forge_plan::verification::*;
/// Compare captured targets with a fresh workspace snapshot.
pub(crate) fn scan_progress(
    design: &DeclarationDesign,
    workspace: &Path,
) -> Result<SemanticProgress> {
    super::comparison::progress(design, workspace, |path| {
        super::workspace_source(workspace, path)
    })
}

/// Carries an execution control operation back to the session state that owns persistence.
pub enum ExecutionOperation {
    Complete {
        markdown: String,
    },
    Submit {
        baseline: Box<PlanDocument>,
        document: Box<PlanDocument>,
        reason: String,
        resolution_remaining: std::time::Duration,
    },
}

/// Associates one session state request with the execution generation captured at turn start.
pub struct ExecutionControl {
    pub(crate) task_permit: crate::session::tasks::TaskPermit,
    /// Identify the authenticated invocation that requested the operation.
    pub(crate) scope: crate::session::provider::InvocationScope,
    pub execution_id: String,
    pub generation: u64,
    pub operation: ExecutionOperation,
    pub response: oneshot::Sender<Result<ExecutionControlReply>>,
}

#[derive(Clone)]
/// Restricts provider execution controls to their admitted session state turn.
pub struct ExecutionControlSender {
    pub(crate) task_controller: std::sync::Arc<crate::session::tasks::SessionTaskController>,
    pub(crate) task_permit: crate::session::tasks::TaskPermit,
    pub execution_id: String,
    pub generation: u64,
    pub sender: mpsc::Sender<ExecutionControl>,
}

impl std::fmt::Debug for ExecutionControlSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ExecutionControlSender")
            .field("execution_id", &self.execution_id)
            .field("generation", &self.generation)
            .finish_non_exhaustive()
    }
}

impl ExecutionControlSender {
    /// Await a committed session state result before acknowledging the provider's request.
    pub async fn send(
        &self,
        scope: &crate::session::provider::InvocationScope,
        operation: ExecutionOperation,
    ) -> Result<ExecutionControlReply> {
        let task_permit = self.task_controller.admit_dispatched(
            crate::session::tasks::TaskKind::Implement,
            &self.task_permit,
        )?;
        let task = self
            .task_controller
            .current()?
            .context("execution task was cleared")?;
        task_permit.validate(Some(&task))?;
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
            task.workflow.clone()
        else {
            return Err(crate::session::tasks::StaleTask.into());
        };
        if execution.record.id != self.execution_id
            || execution.record.generation != self.generation
        {
            return Err(crate::session::tasks::StaleTask.into());
        }
        let (response, receive) = oneshot::channel();
        self.sender
            .send(ExecutionControl {
                task_permit,
                scope: scope.clone(),
                execution_id: self.execution_id.clone(),
                generation: self.generation,
                operation,
                response,
            })
            .await
            .context("execution control owner closed")?;
        receive
            .await
            .context("execution control owner dropped its response")?
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn semantic_scan_detects_source_configuration_deletions_and_parse_failure() {
        let workspace = tempfile::tempdir().unwrap();
        let design = DeclarationDesign::scratch(BTreeMap::from([
            ("main.rs".into(), "fn run();\n".into()),
            ("config.json".into(), "{\"enabled\":true}\n".into()),
        ]))
        .unwrap();
        let missing = scan_progress(&design, workspace.path()).unwrap().missing;
        assert_eq!(missing, ["config.json", "main.rs"]);
        std::fs::write(workspace.path().join("main.rs"), "fn run() {}\n").unwrap();
        std::fs::write(workspace.path().join("config.json"), "{\"enabled\":true}\n").unwrap();
        assert!(
            crate::session::planning::execution::scan_progress(&design, workspace.path())
                .unwrap()
                .conforms()
        );
        std::fs::write(workspace.path().join("main.rs"), "fn run( broken").unwrap();

        std::fs::write(
            workspace.path().join("config.json"),
            "{\"enabled\":false}\n",
        )
        .unwrap();
        let progress = scan_progress(&design, workspace.path()).unwrap();
        assert!(
            matches!(progress.unverified.as_slice(), [file] if file.starts_with("main.rs:")),
            "{progress:?}"
        );
        assert!(
            matches!(progress.different.as_slice(), [file] if file.starts_with("config.json:")),
            "{progress:?}"
        );
    }
}
