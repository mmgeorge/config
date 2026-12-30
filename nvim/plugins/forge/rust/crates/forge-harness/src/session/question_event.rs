//! Queue question requests and return their results to the caller.

use {
  crate::{
    plan_answer::{PlanQuestionAnswerError, PlanQuestionAnswerRequest},
    session::questions::{
      QuestionChange, QuestionCreation, QuestionId, QuestionSnapshot, QuestionWaits,
      append_question_attachments,
    },
  },
  std::sync::Arc,
  tokio::sync::oneshot,
};

/// Carry a typed question request and its caller's result channel.
pub(super) enum QuestionRequest {
  AnswerPlan {
    answer: crate::plan_answer::PlanQuestionAnswerRequest,
    reply: oneshot::Sender<Result<crate::plan_answer::PlanAnswerReceipt, QuestionEventError>>,
  },
  Change {
    change: QuestionChange,
    reply: oneshot::Sender<Result<crate::session::questions::QuestionSnapshot, QuestionEventError>>,
  },
  Tool(QuestionTool),
}

/// Keep a tool callback queued until the session has handled earlier commands.
pub(super) enum QuestionTool {
  /// Apply a model-owned revision, reply, or withdrawal under its original
  /// call.
  Change {
    change: QuestionChange,
    reply: oneshot::Sender<Result<QuestionSnapshot, QuestionEventError>>,
  },
  /// Publish asynchronous questions under the original call's receipt.
  Create {
    creation: QuestionCreation,
    reply: oneshot::Sender<Result<Vec<QuestionId>, QuestionEventError>>,
  },
  /// Wait for required answers independently of the caller future.
  Wait {
    creation: QuestionCreation,
    reply: oneshot::Sender<Result<crate::session::questions::QuestionWait, QuestionEventError>>,
  },
}

impl QuestionTool {
  /// Defer a waiting destination while letting replies and other callbacks make
  /// progress. A closed admission gate must still consume and reject the
  /// original callback promptly.
  pub(super) fn waits_for_capacity(&self, waits: &QuestionWaits) -> bool {
    matches!(self, Self::Wait { .. }) && !waits.has_capacity()
  }

  /// Reject a callback before executing it.
  pub(super) fn reject(self) {
    match self {
      Self::Change { reply, .. } => {
        let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
      },
      Self::Create { reply, .. } => {
        let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
      },
      Self::Wait { reply, .. } => {
        let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
      },
    }
  }
}

/// Queue question requests without keeping the session alive through its tools.
#[derive(Clone)]
pub(crate) struct QuestionEvents {
  send: Arc<dyn Fn(QuestionRequest) -> Result<(), QuestionEventError> + Send + Sync>,
}

impl QuestionEvents {
  pub(super) fn new(
    send: impl Fn(QuestionRequest) -> Result<(), QuestionEventError> + Send + Sync + 'static,
  ) -> Self {
    Self {
      send: Arc::new(send),
    }
  }

  /// Commit a captured plan/workflow decision without entering a caller-command
  /// lane.
  #[cfg(test)]
  pub(crate) async fn answer_plan(
    &self,
    answer: crate::plan_answer::PlanQuestionAnswerRequest,
  ) -> Result<crate::plan_answer::PlanAnswerReceipt, QuestionEventError> {
    self.answer_plan_ordered(answer, None).await
  }

  /// Queue a captured plan decision before releasing its request's turn.
  pub(crate) async fn answer_plan_ordered(
    &self,
    answer: crate::plan_answer::PlanQuestionAnswerRequest,
    turn: crate::session::RequestTurn,
  ) -> Result<crate::plan_answer::PlanAnswerReceipt, QuestionEventError> {
    self
      .submit(|reply| QuestionRequest::AnswerPlan { answer, reply }, turn)
      .await
  }

  /// Commit a user decision or model mutation through the session queue.
  pub(crate) async fn change(
    &self,
    change: QuestionChange,
  ) -> Result<crate::session::questions::QuestionSnapshot, QuestionEventError> {
    self.change_ordered(change, None).await
  }

  /// Queue a question mutation before releasing its request's turn.
  pub(crate) async fn change_ordered(
    &self,
    change: QuestionChange,
    turn: crate::session::RequestTurn,
  ) -> Result<crate::session::questions::QuestionSnapshot, QuestionEventError> {
    self
      .submit(
        |reply| {
          if change.is_tool() {
            QuestionRequest::Tool(QuestionTool::Change { change, reply })
          }
          else {
            QuestionRequest::Change { change, reply }
          }
        },
        turn,
      )
      .await
  }

  /// Add scoped model questions and return their committed identities.
  pub(crate) async fn ask(
    &self,
    creation: QuestionCreation,
  ) -> Result<Vec<crate::session::questions::QuestionId>, QuestionEventError> {
    self
      .submit(|reply| QuestionRequest::Tool(QuestionTool::Create { creation, reply }), None)
      .await
  }

  /// Register a waiting tool's destination before adding its required
  /// questions.
  pub(crate) async fn begin_wait(
    &self,
    creation: QuestionCreation,
  ) -> Result<crate::session::questions::QuestionWait, QuestionEventError> {
    self
      .submit(
        |reply| {
          QuestionRequest::Tool(QuestionTool::Wait {
            creation: creation.waiting(),
            reply,
          })
        },
        None,
      )
      .await
  }

  /// Retain an admitted event independently of a dropped waiter, with bounded
  /// intake and typed failure.
  async fn submit<T>(
    &self,
    event: impl FnOnce(oneshot::Sender<Result<T, QuestionEventError>>) -> QuestionRequest,
    turn: crate::session::RequestTurn,
  ) -> Result<T, QuestionEventError> {
    let (reply, response) = oneshot::channel();
    (self.send)(event(reply))?;
    drop(turn);
    response.await.map_err(|_| QuestionEventError::ReplyLost)?
  }
}

/// Add the selected sources to the answer under its saved workspace.
pub(super) fn prepare_plan_answer_prompt(
  answer: &mut PlanQuestionAnswerRequest,
  workspace: &str,
) -> Result<(), PlanQuestionAnswerError> {
  let (text, attachments) = answer.prompt_parts()?;
  append_question_attachments(text, std::path::Path::new(workspace), attachments)
    .map_err(PlanQuestionAnswerError::InvalidAnswer)
}

/// Preserve question-event failures without exposing provider protocol
/// diagnostics or parsing strings.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionEventError {
  /// The durable authenticated call receipt rejected replay or could not be
  /// reconstructed.
  #[error(transparent)]
  Replay(crate::session::questions::QuestionReplayError),
  /// A revision-scoped plan answer failed before its result could be returned.
  #[error(transparent)]
  PlanAnswer(PlanQuestionAnswerError),
  /// The session has no space for another live wait.
  #[error("question wait capacity is exhausted")]
  WaitCapacity,
  /// The callback or question belongs to another session or task.
  #[error("question event belongs to another session or task scope")]
  ForeignScope,
  /// The selected question or originating exchange is absent from this session.
  #[error("question event target is missing")]
  TargetMissing,
  /// The source exchange settled before its scoped creation event was applied.
  #[error("question source exchange has already finished")]
  SourceFinished,
  /// A workflow already has required decisions and cannot admit another
  /// blocking question wait.
  #[error("required questions must be resolved before another workflow wait")]
  RequiredPending,
  /// The supplied action belongs to the other event source, such as a model
  /// answering for the user.
  #[error("question action is not allowed for this event source")]
  InvalidAction,
  /// An ingress identity, revision, or required question field is empty or
  /// invalid.
  #[error("question event requires valid identities and revisions")]
  InvalidRequest,
  /// The invocation cannot write while admission or storage is unavailable.
  #[error("question tool admission is closed for this invocation")]
  AdmissionClosed,
  /// The session closed before accepting the event.
  #[error("session is closed")]
  SessionClosed,
  /// The session queue rejected the event before accepting it.
  #[error("session question queue is full")]
  QueueFull,
  /// The event was admitted but its response was lost; this is not proof that
  /// no mutation committed.
  #[error("session closed before answering the question request")]
  ReplyLost,
  /// The original task callback permit was revoked before the change.
  #[error("question tool can no longer change this task")]
  TaskPermit(#[source] crate::error::HarnessError),
  /// The session could not save the question change.
  #[error("question mutation could not be committed")]
  State(#[source] crate::error::HarnessError),
}

impl QuestionEventError {
  /// Get the failure code used by question tools.
  pub(crate) fn code(&self) -> &'static str {
    match self {
      Self::Replay(crate::session::questions::QuestionReplayError::IdentityConflict) => {
        "question_call_conflict"
      },
      Self::Replay(crate::session::questions::QuestionReplayError::Incomplete) => {
        "question_receipt_incomplete"
      },
      Self::Replay(crate::session::questions::QuestionReplayError::State(_)) => {
        "question_receipt_unavailable"
      },
      Self::PlanAnswer(error) => error.code(),
      Self::WaitCapacity => "question_wait_capacity_exceeded",
      Self::ForeignScope => "question_scope_mismatch",
      Self::TargetMissing => "question_target_missing",
      Self::SourceFinished => "question_source_finished",
      Self::RequiredPending => "question_required_pending",
      Self::InvalidAction => "question_action_not_allowed",
      Self::InvalidRequest => "question_event_invalid",
      Self::AdmissionClosed => "question_tool_admission_closed",
      Self::SessionClosed => "question_owner_closed",
      Self::QueueFull => "question_event_queue_full",
      Self::ReplyLost => "question_event_observation_lost",
      Self::TaskPermit(_) => "question_authority_unavailable",
      Self::State(_) => "question_mutation_failed",
    }
  }
}
