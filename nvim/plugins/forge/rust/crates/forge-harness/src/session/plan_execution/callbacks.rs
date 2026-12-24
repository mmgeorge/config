use super::ExecutionControlReply;
use crate::error::{Context, Result};
use crate::session::planning::PlanDocument;
use crate::session::provider::InvocationScope;
use crate::session::tasks::{SessionTasks, StaleTaskError, TaskKind, TaskPermit, WorkflowSnapshot};
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

/// Describe a plan operation requested by a provider turn.
pub(crate) enum ExecutionOperation {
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

/// Carry the operation and task revision captured by the provider turn.
pub(crate) struct ExecutionControl {
    pub(crate) task_permit: TaskPermit,
    /// Identify the authenticated invocation that requested the operation.
    pub(crate) scope: InvocationScope,
    pub execution_id: String,
    pub generation: u64,
    pub operation: ExecutionOperation,
    pub response: oneshot::Sender<Result<ExecutionControlReply>>,
}

#[derive(Clone)]
/// Send plan tool requests to the session running this turn.
pub struct ExecutionControlSender {
    tasks: Arc<SessionTasks>,
    task_permit: TaskPermit,
    execution_id: String,
    generation: u64,
    sender: mpsc::Sender<ExecutionControl>,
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
    /// Open a callback channel for the task revision and plan the turn is implementing.
    pub(crate) fn channel(
        tasks: Arc<SessionTasks>,
        task_permit: TaskPermit,
        execution: &forge_plan::PlanExecutionRecord,
    ) -> (Self, mpsc::Receiver<ExecutionControl>) {
        let (sender, receiver) = mpsc::channel(1);
        let control = Self {
            tasks,
            task_permit,
            execution_id: execution.id.clone(),
            generation: execution.generation,
            sender,
        };
        (control, receiver)
    }

    /// Ask the session to apply a plan operation and await its response.
    pub(crate) async fn send(
        &self,
        scope: &InvocationScope,
        operation: ExecutionOperation,
    ) -> Result<ExecutionControlReply> {
        self.validate_task()?;
        let (response, receive) = oneshot::channel();
        self.sender
            .send(ExecutionControl {
                task_permit: self.task_permit.clone(),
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

    fn validate_task(&self) -> Result<()> {
        let task = self.tasks.current()?.context("session has no active task")?;
        self.task_permit.validate_callback(&task, TaskKind::Implement)?;
        match &task.workflow {
            WorkflowSnapshot::Implement { execution }
                if execution.record.id == self.execution_id
                    && execution.record.generation == self.generation =>
            {
                Ok(())
            }
            _ => Err(StaleTaskError.into()),
        }
    }
}
