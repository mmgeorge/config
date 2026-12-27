//! Validate question decisions and bind tool changes to their provider invocation.

use std::sync::Arc;
use tokio::sync::oneshot;

use crate::plan_answer::{PlanQuestionAnswerError, PlanQuestionAnswerRequest};
use crate::session::questions::{
    LocalQuestionWait, QuestionAction, QuestionCommand, QuestionDraft, QuestionId, QuestionOrigin,
    QuestionSnapshot, QuestionWaits, SessionQuestions, append_question_attachments,
};
use crate::session::tasks::TaskCallbackPermit;
use crate::task::Task;

/// Carry a typed question request and its caller's result channel.
pub(super) enum QuestionRequest {
    AnswerPlan {
        answer: crate::plan_answer::PlanQuestionAnswerRequest,
        reply: oneshot::Sender<Result<crate::plan_answer::PlanAnswerReceipt, QuestionEventError>>,
    },
    Change {
        change: QuestionChange,
        reply: oneshot::Sender<
            Result<crate::session::questions::QuestionSnapshot, QuestionEventError>,
        >,
    },
    Tool(QuestionTool),
}

/// Keep a tool callback queued until the session has handled earlier commands.
pub(super) enum QuestionTool {
    /// Apply a model-owned revision, reply, or withdrawal under its original call.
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
    /// Defer a waiting destination while letting replies and other callbacks make progress.
    /// A closed admission gate must still consume and reject the original callback promptly.
    pub(super) fn waits_for_capacity(&self, waits: &QuestionWaits) -> bool {
        matches!(self, Self::Wait { .. }) && !waits.has_capacity()
    }

    /// Reject a callback before executing it.
    pub(super) fn reject(self) {
        match self {
            Self::Change { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
            Self::Create { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
            Self::Wait { reply, .. } => {
                let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
            }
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

    /// Commit a captured plan/workflow decision without entering a caller-command lane.
    pub(crate) async fn answer_plan(
        &self,
        answer: crate::plan_answer::PlanQuestionAnswerRequest,
    ) -> Result<crate::plan_answer::PlanAnswerReceipt, QuestionEventError> {
        self.submit(|reply| QuestionRequest::AnswerPlan { answer, reply })
            .await
    }

    /// Commit a user decision or model mutation through the session queue.
    pub(crate) async fn change(
        &self,
        change: QuestionChange,
    ) -> Result<crate::session::questions::QuestionSnapshot, QuestionEventError> {
        self.submit(|reply| {
            if change.tool_call().is_some() {
                QuestionRequest::Tool(QuestionTool::Change { change, reply })
            } else {
                QuestionRequest::Change { change, reply }
            }
        })
        .await
    }

    /// Add scoped model questions and return their committed identities.
    pub(crate) async fn ask(
        &self,
        creation: QuestionCreation,
    ) -> Result<Vec<crate::session::questions::QuestionId>, QuestionEventError> {
        self.submit(|reply| QuestionRequest::Tool(QuestionTool::Create { creation, reply }))
            .await
    }

    /// Register a waiting tool's destination before adding its required questions.
    pub(crate) async fn begin_wait(
        &self,
        creation: QuestionCreation,
    ) -> Result<crate::session::questions::QuestionWait, QuestionEventError> {
        self.submit(|reply| {
            QuestionRequest::Tool(QuestionTool::Wait {
                creation: creation.waiting(),
                reply,
            })
        })
        .await
    }

    /// Retain an admitted event independently of a dropped waiter, with bounded intake and typed failure.
    async fn submit<T>(
        &self,
        event: impl FnOnce(oneshot::Sender<Result<T, QuestionEventError>>) -> QuestionRequest,
    ) -> Result<T, QuestionEventError> {
        let (reply, response) = oneshot::channel();
        (self.send)(event(reply))?;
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

/// Bind question tool changes to one authenticated invocation and provider-assigned tool call.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct QuestionToolCall {
    scope: crate::session::provider::InvocationScope,
    call_id: forge_provider_api::host_tools::ToolCallId,
    item_id: Option<forge_provider_api::ItemId>,
    saved_tool_id: Option<i64>,
}

impl QuestionToolCall {
    /// Capture host-authenticated identities, never fields from tool arguments.
    pub(crate) fn new(
        scope: crate::session::provider::InvocationScope,
        call_id: forge_provider_api::host_tools::ToolCallId,
        item_id: Option<forge_provider_api::ItemId>,
    ) -> Self {
        Self {
            scope,
            call_id,
            item_id,
            saved_tool_id: None,
        }
    }
    /// Get the invocation that authorizes new question changes.
    pub(crate) fn scope(&self) -> &crate::session::provider::InvocationScope {
        &self.scope
    }
    /// Identify the published tool independently of the callback receipt.
    pub(crate) fn item_id(&self) -> Option<&forge_provider_api::ItemId> {
        self.item_id.as_ref()
    }
    /// Get the saved tool row if the session has processed the provider event.
    pub(crate) fn saved_tool_id(&self) -> Option<i64> {
        self.saved_tool_id
    }
    /// Derive one durable operation identity across replay without trusting provider payload fields.
    pub(crate) fn operation_id(&self) -> QuestionOperationId {
        let digest = forge_plan::digest_serialized(&(&self.scope, &self.call_id))
            .expect("authenticated question identities have fixed serialization");
        QuestionOperationId(format!("question-tool:{digest}"))
    }
}

/// Identify one immutable question operation, independently of its source exchange or command receipt.
pub(crate) struct QuestionOperationId(String);

impl QuestionOperationId {
    /// Create a nonempty operation identity at tool/event ingress.
    #[cfg(test)]
    pub(crate) fn new(value: String) -> Result<Self, QuestionEventError> {
        if value.trim().is_empty() {
            return Err(QuestionEventError::InvalidRequest);
        }
        Ok(Self(value))
    }

    /// Get the original identity used by the durable question operation journal.
    pub(crate) fn as_str(&self) -> &str {
        &self.0
    }
}

/// Keep a question mutation paired with the actor allowed to commit it.
pub(crate) struct QuestionChange {
    mutation: QuestionMutation,
}

enum QuestionMutation {
    User(QuestionCommand),
    Batch(crate::session::questions::QuestionBatch),
    Tool {
        command: QuestionCommand,
        permit: Box<TaskCallbackPermit>,
        call: QuestionToolCall,
    },
}

impl QuestionChange {
    /// Admit one validated set of user decisions through the same queue as single answers.
    pub(crate) fn batch(batch: crate::session::questions::QuestionBatch) -> Self {
        Self {
            mutation: QuestionMutation::Batch(batch),
        }
    }

    /// Create an answer, clarification, correction, or dismissal event from the user interface.
    pub(crate) fn user(command: QuestionCommand) -> Result<Self, QuestionEventError> {
        match command.action {
            QuestionAction::Answer { .. }
            | QuestionAction::Clarify { .. }
            | QuestionAction::Correct { .. }
            | QuestionAction::Dismiss => {}
            QuestionAction::Reply { .. }
            | QuestionAction::Revise { .. }
            | QuestionAction::Withdraw { .. } => return Err(QuestionEventError::InvalidAction),
        }
        Self::validate(&command)?;
        Ok(Self {
            mutation: QuestionMutation::User(command),
        })
    }

    /// Create a question change with the original task callback permit.
    pub(crate) fn tool(
        command: QuestionCommand,
        permit: TaskCallbackPermit,
        call: QuestionToolCall,
    ) -> Result<Self, QuestionEventError> {
        if command.operation_id != call.operation_id().as_str() {
            return Err(QuestionEventError::InvalidRequest);
        }
        match command.action {
            QuestionAction::Reply { .. }
            | QuestionAction::Revise { .. }
            | QuestionAction::Withdraw { .. } => {}
            QuestionAction::Answer { .. }
            | QuestionAction::Clarify { .. }
            | QuestionAction::Correct { .. }
            | QuestionAction::Dismiss => return Err(QuestionEventError::InvalidAction),
        }
        Self::validate(&command)?;
        Ok(Self {
            mutation: QuestionMutation::Tool {
                command,
                permit: Box::new(permit),
                call,
            },
        })
    }

    /// Replay the original committed mutation before checking whether the tool can write.
    pub(super) fn replay(
        &self,
        store: &SessionQuestions,
    ) -> Result<Option<QuestionSnapshot>, QuestionEventError> {
        match &self.mutation {
            QuestionMutation::User(command) | QuestionMutation::Tool { command, .. } => {
                store.replay_mutation(command)
            }
            QuestionMutation::Batch(batch) => store.replay_batch(batch),
        }
        .map_err(QuestionEventError::Replay)
    }

    /// Get the tool call that requested the change, if any.
    pub(super) fn tool_call(&self) -> Option<&QuestionToolCall> {
        match &self.mutation {
            QuestionMutation::User(_) | QuestionMutation::Batch(_) => None,
            QuestionMutation::Tool { call, .. } => Some(call),
        }
    }

    /// Apply a new change after the session has checked for a retry.
    pub(super) fn apply_new(
        self,
        store: &SessionQuestions,
        tasks: &Arc<crate::session::tasks::SessionTasks>,
    ) -> Result<QuestionSnapshot, QuestionEventError> {
        match self.mutation {
            QuestionMutation::User(command) => {
                store.apply(command).map_err(QuestionEventError::State)
            }
            QuestionMutation::Batch(batch) => {
                store.apply_batch(batch).map_err(QuestionEventError::State)
            }
            QuestionMutation::Tool {
                command, permit, ..
            } => Self::apply_tool(store, tasks, command, &permit),
        }
    }

    fn apply_tool(
        store: &SessionQuestions,
        tasks: &Arc<crate::session::tasks::SessionTasks>,
        command: QuestionCommand,
        permit: &TaskCallbackPermit,
    ) -> Result<QuestionSnapshot, QuestionEventError> {
        if !permit.belongs_to(tasks) {
            return Err(QuestionEventError::ForeignScope);
        }
        let questions = store.snapshot();
        let question = questions
            .questions
            .iter()
            .find(|question| question.id == command.question_id)
            .ok_or(QuestionEventError::TargetMissing)?;
        if question.task_id.as_deref() != permit.task_id().map(crate::task::TaskId::as_str) {
            return Err(QuestionEventError::ForeignScope);
        }
        permit
            .while_current(|| Ok(store.apply(command)))
            .map_err(QuestionEventError::TaskPermit)?
            .map_err(QuestionEventError::State)
    }

    /// Reject incomplete identities/revisions before queuing the mutation.
    fn validate(command: &QuestionCommand) -> Result<(), QuestionEventError> {
        if command.operation_id.trim().is_empty() || command.revision == 0 {
            return Err(QuestionEventError::InvalidRequest);
        }
        Ok(())
    }
}

/// Distinguish workflow questions from discussion without a follow-up.
#[derive(Clone, Copy)]
pub(crate) enum QuestionCreationOrigin {
    /// Attribute questions to the captured task, or to the source chat when no task was admitted.
    Workflow,
    /// Retain discussion without queuing a follow-up prompt.
    Discussion,
}

impl QuestionCreationOrigin {
    fn question_origin(self, task: Option<&Task>) -> QuestionOrigin<'_> {
        match self {
            Self::Workflow => task.map_or(QuestionOrigin::Chat, QuestionOrigin::Task),
            Self::Discussion => QuestionOrigin::Discussion(task),
        }
    }
}

/// Retain one tool's immutable question creation and revocable task/permission scope.
pub(crate) struct QuestionCreation {
    operation: QuestionOperationId,
    exchange: crate::session::provider::ExchangeId,
    task: Option<Task>,
    drafts: Vec<QuestionDraft>,
    origin: QuestionCreationOrigin,
    permit: TaskCallbackPermit,
    call: Option<QuestionToolCall>,
}

impl QuestionCreation {
    /// Create authenticated question input before queuing the request.
    pub(crate) fn from_tool(
        call: QuestionToolCall,
        exchange: crate::session::provider::ExchangeId,
        task: Option<Task>,
        drafts: Vec<QuestionDraft>,
        origin: QuestionCreationOrigin,
        permit: TaskCallbackPermit,
    ) -> Result<Self, QuestionEventError> {
        if call.scope.exchange_id != exchange {
            return Err(QuestionEventError::ForeignScope);
        }
        let mut creation =
            Self::new_inner(call.operation_id(), exchange, task, drafts, origin, permit)?;
        creation.call = Some(call);
        Ok(creation)
    }

    /// Create test input without a provider tool call.
    #[cfg(test)]
    pub(crate) fn new(
        operation: QuestionOperationId,
        exchange: crate::session::provider::ExchangeId,
        task: Option<Task>,
        drafts: Vec<QuestionDraft>,
        origin: QuestionCreationOrigin,
        permit: TaskCallbackPermit,
    ) -> Result<Self, QuestionEventError> {
        Self::new_inner(operation, exchange, task, drafts, origin, permit)
    }

    /// Validate shared question payload independently of invocation admission.
    fn new_inner(
        operation: QuestionOperationId,
        exchange: crate::session::provider::ExchangeId,
        task: Option<Task>,
        drafts: Vec<QuestionDraft>,
        origin: QuestionCreationOrigin,
        permit: TaskCallbackPermit,
    ) -> Result<Self, QuestionEventError> {
        if exchange.as_str().trim().is_empty()
            || drafts.is_empty()
            || drafts
                .iter()
                .any(|draft| draft.header.trim().is_empty() || draft.question.trim().is_empty())
        {
            return Err(QuestionEventError::InvalidRequest);
        }
        if task.as_ref().map(|task| &task.id) != permit.task_id() {
            return Err(QuestionEventError::ForeignScope);
        }
        Ok(Self {
            operation,
            exchange,
            task,
            drafts,
            origin,
            permit,
            call: None,
        })
    }

    /// Get the authenticated tool call behind this question.
    pub(super) fn call(&self) -> Option<&QuestionToolCall> {
        self.call.as_ref()
    }

    /// Normalize a blocking tool request before duplicate comparison or durable admission.
    pub(crate) fn waiting(mut self) -> Self {
        for draft in &mut self.drafts {
            draft.requirement = crate::session::questions::QuestionRequirement::Required;
        }
        self
    }

    /// Read previously created question ids without republishing them.
    pub(super) fn replay(
        &self,
        store: &SessionQuestions,
    ) -> Result<Option<Vec<QuestionId>>, QuestionEventError> {
        store
            .replay_creation(
                self.operation.as_str(),
                self.exchange.as_str(),
                self.origin.question_origin(self.task.as_ref()),
                &self.drafts,
            )
            .map_err(QuestionEventError::Replay)
    }

    /// Replay a blocking creation whose answer destination is the original tool call.
    pub(super) fn replay_wait(
        &self,
        store: &SessionQuestions,
    ) -> Result<Option<Vec<QuestionId>>, QuestionEventError> {
        store
            .replay_creation(
                self.operation.as_str(),
                self.exchange.as_str(),
                QuestionOrigin::Tool(self.task.as_ref()),
                &self.drafts,
            )
            .map_err(QuestionEventError::Replay)
    }

    /// Publish asynchronous questions while the original task callback permit is current.
    pub(super) fn publish(
        self,
        questions: &SessionQuestions,
    ) -> Result<Vec<QuestionId>, QuestionEventError> {
        self.permit
            .while_current(|| {
                Ok(questions.ask_with_tool(
                    self.operation.as_str(),
                    self.exchange.as_str(),
                    self.origin.question_origin(self.task.as_ref()),
                    self.drafts,
                    self.call.as_ref(),
                ))
            })
            .map_err(QuestionEventError::TaskPermit)?
            .map_err(QuestionEventError::State)
    }

    /// Publish blocking questions and keep their registration until the session adopts it.
    pub(super) fn prepare_wait(
        self,
        store: &Arc<SessionQuestions>,
    ) -> Result<LocalQuestionWait, QuestionEventError> {
        if matches!(self.origin, QuestionCreationOrigin::Workflow)
            && store.snapshot().required_pending()
        {
            return Err(QuestionEventError::RequiredPending);
        }
        store
            .prepare_tool_wait(
                self.operation.as_str(),
                self.exchange.as_str(),
                self.task.as_ref(),
                self.drafts,
                Some(&self.permit),
                self.call.as_ref(),
            )
            .map_err(QuestionEventError::State)
    }

    pub(super) fn exchange_id(&self) -> &crate::session::provider::ExchangeId {
        &self.exchange
    }

    /// Check whether the original task can still add questions.
    pub(super) fn validate_task(
        &self,
        tasks: &Arc<crate::session::tasks::SessionTasks>,
    ) -> Result<(), QuestionEventError> {
        if !self.permit.belongs_to(tasks) {
            return Err(QuestionEventError::ForeignScope);
        }
        self.permit
            .validate_scope()
            .map_err(QuestionEventError::TaskPermit)
    }

    /// Check the source exchange and capture the saved tool row ID when available.
    pub(super) fn validate_source(
        &mut self,
        source: &super::Exchange,
        session_id: &str,
    ) -> Result<(), QuestionEventError> {
        if source.session_id != session_id {
            return Err(QuestionEventError::ForeignScope);
        }
        if source.is_finished() {
            return Err(QuestionEventError::SourceFinished);
        }
        if let Some(call) = &mut self.call {
            call.saved_tool_id = call.item_id().and_then(|item| {
                source
                    .tool_execution(call.scope().turn_id.as_str(), item.as_str())?
                    .saved_tool_id()
            });
        }
        Ok(())
    }
}

/// Preserve question-event failures without exposing provider protocol diagnostics or parsing strings.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionEventError {
    /// The durable authenticated call receipt rejected replay or could not be reconstructed.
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
    /// A workflow already has required decisions and cannot admit another blocking question wait.
    #[error("required questions must be resolved before another workflow wait")]
    RequiredPending,
    /// The supplied action belongs to the other event source, such as a model answering for the user.
    #[error("question action is not allowed for this event source")]
    InvalidAction,
    /// An ingress identity, revision, or required question field is empty or invalid.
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
    /// The event was admitted but its response was lost; this is not proof that no mutation committed.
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
            }
            Self::Replay(crate::session::questions::QuestionReplayError::Incomplete) => {
                "question_receipt_incomplete"
            }
            Self::Replay(crate::session::questions::QuestionReplayError::State(_)) => {
                "question_receipt_unavailable"
            }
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
