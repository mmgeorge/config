//! The plan work of one turn: tool requests and a pending phase change.

use tokio::sync::mpsc;

use super::{PendingExecutionPhase, PlanToolRequest};
use crate::session::exchange::ExchangeEvent;

/// The task and entry that started a provider turn. User changes invalidate its permit.
pub(in crate::session) struct PromptTask {
    pub(in crate::session) permit: crate::task::TaskPermit,
    pub(in crate::session) entry_id: Option<crate::task::TaskInputId>,
}

impl From<&crate::task::Task> for PromptTask {
    fn from(task: &crate::task::Task) -> Self {
        Self {
            permit: task.permit(),
            entry_id: task.entry.as_ref().map(|entry| entry.id.clone()),
        }
    }
}

pub(in crate::session) struct TurnPlan {
    pub(in crate::session) task: Option<PromptTask>,
    pub(in crate::session) pending_phase: Option<Box<PendingExecutionPhase>>,
    requests: Option<mpsc::Receiver<PlanToolRequest>>,
}

impl TurnPlan {
    pub(in crate::session) fn new(
        task: Option<PromptTask>,
        requests: Option<mpsc::Receiver<PlanToolRequest>>,
    ) -> Self {
        Self {
            task,
            pending_phase: None,
            requests,
        }
    }

    /// Wait for the next plan tool request. A turn without plan tools never wakes.
    pub(in crate::session) async fn next(&mut self) -> ExchangeEvent {
        if let Some(requests) = &mut self.requests {
            if let Some(request) = requests.recv().await {
                return ExchangeEvent::PlanToolRequest(request);
            }
            self.requests = None;
        }
        std::future::pending().await
    }
}
