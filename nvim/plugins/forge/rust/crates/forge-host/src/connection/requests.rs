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

    pub(super) fn reap(&mut self) -> Result<Vec<RequestCompletion>> {
        let mut completions = Vec::new();
        while let Some(outcome) = self.task.try_join_next_with_id() {
            completions.push(complete_request(self, outcome)?);
        }
        Ok(completions)
    }

    pub(super) async fn join_next(&mut self) -> Option<Result<RequestCompletion>> {
        let outcome = self.task.join_next_with_id().await?;
        Some(complete_request(self, outcome))
    }
}

pub(super) enum RequestCompletion {
    Delivered,
    /// The task ran to completion, but output rejected its response.
    DeliveryFailed {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
    /// The task panicked or was cancelled before it could answer the request.
    Unanswered {
        request: Arc<RequestTrace>,
        error: crate::HostError,
    },
}

impl RequestCompletion {
    /// Report the completion as a shutdown failure, which no longer has a live request reader.
    pub(super) fn into_result(self) -> Result<()> {
        match self {
            Self::Delivered => Ok(()),
            Self::DeliveryFailed { error, .. } | Self::Unanswered { error, .. } => Err(error),
        }
    }
}

/// Unregister a joined task. Only an unregistered task, which breaks store ownership, is an error.
fn complete_request(state: &mut RequestTasks, outcome: TaskOutcome) -> Result<RequestCompletion> {
    let task_id = match &outcome {
        Ok((task_id, _)) => *task_id,
        Err(error) => error.id(),
    };
    let request = state
        .request_by_task
        .remove(&task_id)
        .context("Forge completed an unregistered request task")?;
    let request_id = request.request_id;
    Ok(match outcome {
        Ok((_, Ok(()))) => RequestCompletion::Delivered,
        Ok((_, Err(error))) => RequestCompletion::DeliveryFailed {
            request,
            error: error.context(format!(
                "Forge request {request_id} failed to deliver its response"
            )),
        },
        Err(error) => RequestCompletion::Unanswered {
            request,
            error: crate::HostError::from(error)
                .context(format!("Forge request {request_id} task failed")),
        },
    })
}
