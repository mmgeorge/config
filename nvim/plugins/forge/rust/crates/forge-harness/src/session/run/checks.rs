//! Hold the check runs that provider tools request.

use {
  super::SESSION_QUEUE_CAPACITY,
  crate::{
    error::Result,
    history::pending_messages::PendingInputs,
    session::{
      checks::{
        CheckSupervisor,
        tool_runs::{CheckRequest, CheckRequestError, ToolCheckRuns},
      },
      command::InputId,
      input::{InputDraft, InputKind, InputMessage},
      provider::submission::SubmissionStore,
    },
  },
  forge_provider_api::InvocationScope,
  std::{collections::VecDeque, sync::Arc},
  tokio::sync::mpsc,
};

pub(super) struct CheckWork {
  /// Requests from check tools.
  pub(super) requests: mpsc::Receiver<CheckRequest>,
  pub(super) runs: ToolCheckRuns,
  /// Requests waiting for the provider turn to start.
  pub(super) pending: VecDeque<CheckRequest>,
}

impl CheckWork {
  /// Bind tool requests to this session's check supervisor.
  pub(super) fn new(
    requests: mpsc::Receiver<CheckRequest>,
    supervisor: Arc<CheckSupervisor>,
  ) -> Self {
    Self {
      requests,
      runs: ToolCheckRuns::new(supervisor),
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
    }
    else {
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

/// Select the first check result eligible for delivery to the requesting exchange.
pub(super) fn pending_check_result(
  pending: &PendingInputs,
  submissions: &SubmissionStore,
  session_id: &str,
  exchange_id: &str,
  active: Option<&InvocationScope>,
  in_flight: impl Fn(&str) -> bool,
) -> Result<Option<InputMessage>> {
  for (message, run_id) in pending.check_results(exchange_id) {
    if in_flight(&message.id) || !submissions.can_send_pending(session_id, &message.id, active)? {
      continue;
    }
    let turn = message.input.turn();
    let input = InputMessage::queued(InputDraft {
      id: InputId::new(message.id.as_str())?,
      text: turn.label(),
      kind: InputKind::CheckResult {
        exchange_id: exchange_id.to_owned(),
        run_id,
      },
      attachments: Vec::new(),
      config: None,
      can_steer: true,
    });
    return Ok(Some(input.with_turn(turn.clone())));
  }
  Ok(None)
}
