//! Hold the check runs that provider tools request.

use super::SESSION_QUEUE_CAPACITY;
use crate::session::{
    checks::tool_runs::{CheckRequest, CheckRequestError, ToolCheckRuns},
    services::SessionServices,
};
use std::collections::VecDeque;
use tokio::sync::mpsc;

pub(super) struct CheckWork {
    /// Requests from check tools.
    pub(super) requests: mpsc::Receiver<CheckRequest>,
    pub(super) runs: ToolCheckRuns,
    /// Requests waiting for the provider turn to start.
    pub(super) pending: VecDeque<CheckRequest>,
}

impl CheckWork {
    pub(super) fn new(requests: mpsc::Receiver<CheckRequest>, services: &SessionServices) -> Self {
        Self {
            requests,
            runs: ToolCheckRuns::new(services.view.check_runner.clone()),
            pending: VecDeque::new(),
        }
    }

    /// Allow cancellation even when waiting runs fill all available slots.
    pub(super) fn queue(&mut self, request: CheckRequest) {
        let queued = match &request {
            CheckRequest::Run { .. } => self.runs.queued_count(),
            CheckRequest::Cancel { .. } => 0,
        };
        if self.pending.len() + queued < SESSION_QUEUE_CAPACITY {
            self.pending.push_back(request);
        } else {
            request.reject(CheckRequestError::Unavailable);
        }
    }

    /// Check whether a run is waiting to start.
    pub(super) fn queued(&self) -> bool {
        !self.pending.is_empty() || self.runs.queued_count() > 0
    }

    /// Start queued runs that fit, or reject them once checks are closed.
    pub(super) fn advance(&mut self, open: bool) {
        self.runs.advance_queue(open);
    }

    /// Reject requests from a turn that Stop ended.
    pub(super) fn end_turn(&mut self) {
        for check in self.pending.drain(..) {
            check.reject(CheckRequestError::StaleScope);
        }
    }
}
