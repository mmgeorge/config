use crate::error::{Context, Result};
use crate::plan::{PlanDocument, PlanState};
use forge_plan::ExecutionStatus;
use serde::Serialize;
use crate::session::provider::InvocationScope;
use crate::session::tasks::SessionTasks;
use crate::task::{StaleTaskError, TaskKind, TaskPermit, WorkflowSnapshot};
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

/// Describe a plan operation requested by a provider turn.
pub(crate) enum PlanToolOperation {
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

/// Report the plan revision a tool requested or submitted for review.
#[derive(Serialize)]
#[serde(tag = "result", rename_all = "snake_case")]
pub enum PlanToolReply {
    Requested {
        revision: u32,
    },
    Reviewed {
        #[serde(flatten)]
        status: ExecutionStatus,
        submitted_revision: u32,
        plan_state: PlanState,
        manual_changes: Vec<String>,
        approval_comments: Vec<String>,
        document: Box<crate::plan::PlanDocument>,
        approved_for_close: bool,
    },
}

impl PlanToolReply {
    /// Get the submitted revision and its approval on close.
    pub fn submission(&self) -> Option<(u32, bool)> {
        match self {
            Self::Reviewed {
                submitted_revision,
                approved_for_close,
                ..
            } => Some((*submitted_revision, *approved_for_close)),
            _ => None,
        }
    }

    /// Get the revision acknowledged by this operation.
    pub fn revision(&self) -> u32 {
        match self {
            Self::Requested { revision, .. } => *revision,
            Self::Reviewed { status, .. } => status.revision,
        }
    }
}

/// Carry the operation and task revision captured by the provider turn.
pub(crate) struct PlanToolRequest {
    pub(crate) task_permit: TaskPermit,
    /// Identify the authenticated invocation that requested the operation.
    pub(crate) scope: InvocationScope,
    pub execution_id: String,
    pub generation: u64,
    pub operation: PlanToolOperation,
    pub response: oneshot::Sender<Result<PlanToolReply>>,
}

#[derive(Clone)]
/// Send plan tool requests to the session running this turn.
pub struct PlanToolSender {
    tasks: Arc<SessionTasks>,
    task_permit: TaskPermit,
    execution_id: String,
    generation: u64,
    sender: mpsc::Sender<PlanToolRequest>,
}

impl std::fmt::Debug for PlanToolSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("PlanToolSender")
            .field("execution_id", &self.execution_id)
            .field("generation", &self.generation)
            .finish_non_exhaustive()
    }
}

impl PlanToolSender {
    /// Open a callback channel for the task revision and plan the turn is implementing.
    pub(crate) fn channel(
        tasks: Arc<SessionTasks>,
        task_permit: TaskPermit,
        execution: &forge_plan::PlanExecutionRecord,
    ) -> (Self, mpsc::Receiver<PlanToolRequest>) {
        let (sender, receiver) = mpsc::channel(1);
        let channel = Self {
            tasks,
            task_permit,
            execution_id: execution.id.clone(),
            generation: execution.generation,
            sender,
        };
        (channel, receiver)
    }

    /// Ask the session to apply a plan operation and await its response.
    pub(crate) async fn send(
        &self,
        scope: &InvocationScope,
        operation: PlanToolOperation,
    ) -> Result<PlanToolReply> {
        self.validate_task()?;
        let (response, receive) = oneshot::channel();
        self.sender
            .send(PlanToolRequest {
                task_permit: self.task_permit.clone(),
                scope: scope.clone(),
                execution_id: self.execution_id.clone(),
                generation: self.generation,
                operation,
                response,
            })
            .await
            .context("session stopped accepting plan tool requests")?;
        receive
            .await
            .context("session ended the plan tool request without a response")?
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
