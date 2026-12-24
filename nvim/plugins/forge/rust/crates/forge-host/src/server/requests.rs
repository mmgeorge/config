use std::{collections::HashMap, future::Future, sync::Arc};

use crate::error::{Context, Result};
use forge_protocol::outbound::RequestTrace;
use tokio::task::{Id, JoinError, JoinSet};

type TaskOutcome = std::result::Result<(Id, Result<()>), JoinError>;

/// Retains admitted tasks and their IDs until collection.
#[derive(Default)]
pub(super) struct RequestTasks {
    task: JoinSet<Result<()>>,
    request_by_task: HashMap<Id, Arc<RequestTrace>>,
}

impl RequestTasks {
    pub(super) fn spawn(
        &mut self,
        request: Arc<RequestTrace>,
        work: impl Future<Output = Result<()>> + Send + 'static,
    ) {
        let task = self.task.spawn(work);
        self.request_by_task.insert(task.id(), request);
    }

    pub(super) fn abort_all(&mut self) {
        self.task.abort_all();
    }

    pub(super) fn pending_ids(&self) -> Vec<u64> {
        let mut ids: Vec<_> = self
            .request_by_task
            .values()
            .map(|request| request.request_id)
            .collect();
        ids.sort_unstable();
        ids
    }

    pub(super) fn is_empty(&self) -> bool {
        self.task.is_empty()
    }

    pub(super) fn contains(&self, request_id: u64) -> bool {
        self.request_by_task
            .values()
            .any(|active| active.request_id == request_id)
    }

    /// Release finished tasks and return failures the connection must handle.
    pub(super) fn reap(&mut self) -> Result<Vec<RequestFailure>> {
        let mut failures = Vec::new();
        while let Some(outcome) = self.task.try_join_next_with_id() {
            failures.extend(self.finish(outcome)?);
        }
        Ok(failures)
    }

    /// Wait for a request and report any reply failure.
    pub(super) async fn join_next(&mut self) -> Result<Option<RequestFailure>> {
        let Some(outcome) = self.task.join_next_with_id().await else {
            return Ok(None);
        };
        self.finish(outcome)
    }

    /// Unregister a joined task before reporting any per-request failure.
    fn finish(&mut self, outcome: TaskOutcome) -> Result<Option<RequestFailure>> {
        let task_id = match &outcome {
            Ok((task_id, _)) => *task_id,
            Err(error) => error.id(),
        };
        let request = self
            .request_by_task
            .remove(&task_id)
            .context("Forge completed an unregistered request task")?;
        let request_id = request.request_id;
        let failure = match outcome {
            Ok((_, Ok(()))) => return Ok(None),
            Ok((_, Err(error))) => RequestFailure::SendFailed {
                request,
                error: error.context(format!(
                    "Forge request {request_id} failed to deliver its response"
                )),
            },
            Err(error) => RequestFailure::Unanswered {
                request,
                error: crate::HostError::from(error)
                    .context(format!("Forge request {request_id} task failed")),
            },
        };
        Ok(Some(failure))
    }
}

/// Distinguish a failed send from a task that produced no reply.
pub(super) enum RequestFailure {
    /// Output rejected the task's response.
    SendFailed {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
    /// The task panicked or was cancelled before it could answer the request.
    Unanswered {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
}

impl RequestFailure {
    /// Extract the diagnostic when shutdown can no longer answer a request.
    pub(super) fn into_error(self) -> crate::HostError {
        match self {
            Self::SendFailed { error, .. } | Self::Unanswered { error, .. } => error,
        }
    }
}
