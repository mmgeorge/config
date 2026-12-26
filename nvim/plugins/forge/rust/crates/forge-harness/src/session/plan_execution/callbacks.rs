use crate::error::{Context, Result};
use crate::plan::PlanDocument;
use crate::session::provider::InvocationScope;
use crate::session::tasks::SessionTasks;
use crate::task::{TaskKind, TaskPermit};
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

/// Report the plan revision a tool finished or submitted for review.
pub(crate) enum PlanToolReply {
    /// Finish this accepted revision when the exchange closes.
    Requested { revision: u32 },
    /// Review this submitted revision, which may already be approved for the exchange close.
    Submitted {
        revision: u32,
        approved_for_close: bool,
    },
}

impl PlanToolReply {
    /// Get the submitted revision and its approval on close.
    pub(crate) fn submission(&self) -> Option<(u32, bool)> {
        match self {
            Self::Submitted {
                revision,
                approved_for_close,
            } => Some((*revision, *approved_for_close)),
            Self::Requested { .. } => None,
        }
    }

    /// Get the revision acknowledged by this operation.
    pub(crate) fn revision(&self) -> u32 {
        match self {
            Self::Requested { revision } | Self::Submitted { revision, .. } => *revision,
        }
    }
}

/// Carry the operation and task revision captured by the provider turn.
pub(crate) struct PlanToolRequest {
    pub(crate) task_permit: TaskPermit,
    /// Identify the authenticated invocation that requested the operation.
    pub(crate) scope: InvocationScope,
    pub(crate) operation: PlanToolOperation,
    pub(crate) response: oneshot::Sender<Result<PlanToolReply>>,
}

#[derive(Clone)]
/// Send plan tool requests to the session running this turn.
pub(crate) struct PlanToolSender {
    tasks: Arc<SessionTasks>,
    task_permit: TaskPermit,
    sender: mpsc::Sender<PlanToolRequest>,
}

impl std::fmt::Debug for PlanToolSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("PlanToolSender")
            .field("task_permit", &self.task_permit)
            .finish_non_exhaustive()
    }
}

impl PlanToolSender {
    /// Open a callback channel for the task revision and plan the turn is implementing.
    pub(crate) fn channel(
        tasks: Arc<SessionTasks>,
        task_permit: TaskPermit,
    ) -> (Self, mpsc::Receiver<PlanToolRequest>) {
        let (sender, receiver) = mpsc::channel(1);
        let channel = Self {
            tasks,
            task_permit,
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
        let task = self
            .tasks
            .current()?
            .context("session has no active task")?;
        self.task_permit
            .validate_callback(&task, TaskKind::Implement)
    }
}
