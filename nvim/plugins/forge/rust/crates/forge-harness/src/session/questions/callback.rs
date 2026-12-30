//! Apply question changes and authenticate tool callbacks after queue admission.

use {
  super::{
    LocalQuestionWait, QuestionAction, QuestionBatch, QuestionCommand, QuestionDraft, QuestionId,
    QuestionOrigin, QuestionRequirement, QuestionSnapshot, QuestionWait, QuestionWaits,
    SessionQuestions,
  },
  crate::{
    session::{
      Exchange, SessionView, SharedTimeline,
      command_records::CommandRecords,
      context::SessionContext,
      provider::{ExchangeId, InvocationScope, ThreadScope},
      question_event::{QuestionEventError, QuestionTool},
      tasks::TaskCallbackPermit,
    },
    task::Task,
  },
  std::sync::Arc,
  tokio::sync::oneshot,
};

/// Bind question tool changes to one authenticated invocation and
/// provider-assigned tool call.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct QuestionToolCall {
  scope: InvocationScope,
  call_id: forge_provider_api::host_tools::ToolCallId,
  item_id: Option<forge_provider_api::ItemId>,
  saved_tool_id: Option<i64>,
}

impl QuestionToolCall {
  /// Capture host-authenticated identities, never fields from tool arguments.
  pub(crate) fn new(
    scope: InvocationScope,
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
  pub(super) fn scope(&self) -> &InvocationScope {
    &self.scope
  }

  /// Identify the published tool independently of the callback receipt.
  pub(super) fn item_id(&self) -> Option<&forge_provider_api::ItemId> {
    self.item_id.as_ref()
  }

  /// Get the saved tool row if the session has processed the provider event.
  pub(super) fn saved_tool_id(&self) -> Option<i64> {
    self.saved_tool_id
  }

  /// Derive one durable operation identity across replay without trusting
  /// provider payload fields.
  pub(crate) fn operation_id(&self) -> QuestionOperationId {
    let digest = forge_plan::digest_serialized(&(&self.scope, &self.call_id))
      .expect("authenticated question identities have fixed serialization");
    QuestionOperationId(format!("question-tool:{digest}"))
  }
}

/// Identify one immutable question operation, independently of its source
/// exchange or command receipt.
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
  Batch(QuestionBatch),
  Tool {
    command: QuestionCommand,
    permit: Box<TaskCallbackPermit>,
    call: QuestionToolCall,
  },
}

impl QuestionChange {
  /// Admit one validated set of user decisions through the same queue as single
  /// answers.
  pub(crate) fn batch(batch: QuestionBatch) -> Self {
    Self {
      mutation: QuestionMutation::Batch(batch),
    }
  }

  /// Create an answer, clarification, correction, or dismissal event from the
  /// user interface.
  pub(crate) fn user(command: QuestionCommand) -> Result<Self, QuestionEventError> {
    match command.action {
      QuestionAction::Answer { .. }
      | QuestionAction::Clarify { .. }
      | QuestionAction::Correct { .. }
      | QuestionAction::Dismiss => {},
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
      | QuestionAction::Withdraw { .. } => {},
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

  /// Replay the original committed mutation before checking whether the tool
  /// can write.
  fn replay(
    &self,
    store: &SessionQuestions,
  ) -> Result<Option<QuestionSnapshot>, QuestionEventError> {
    match &self.mutation {
      QuestionMutation::User(command) | QuestionMutation::Tool { command, .. } => {
        store.replay_mutation(command)
      },
      QuestionMutation::Batch(batch) => store.replay_batch(batch),
    }
    .map_err(QuestionEventError::Replay)
  }

  /// Check whether channel admission must route this change to the tool queue.
  pub(in crate::session) fn is_tool(&self) -> bool {
    matches!(self.mutation, QuestionMutation::Tool { .. })
  }

  /// Replay a question change or apply it under the current admission.
  pub(in crate::session) fn apply(
    self,
    services: &SessionContext,
    admission: QuestionToolAdmission<'_>,
  ) -> Result<QuestionSnapshot, QuestionEventError> {
    let store = services.get::<SessionQuestions>();
    if let Some(snapshot) = self.replay(store)? {
      return Ok(snapshot);
    }
    match self.mutation {
      QuestionMutation::User(command) => store.apply(command).map_err(QuestionEventError::State),
      QuestionMutation::Batch(batch) => store.apply_batch(batch).map_err(QuestionEventError::State),
      QuestionMutation::Tool {
        command, permit, call,
      } => {
        validate_live_call(Some(&call), admission, &services.view)?;
        Self::apply_tool(store, services.get::<CommandRecords>(), command, &permit)
      },
    }
  }

  fn apply_tool(
    store: &SessionQuestions,
    opening: &Arc<CommandRecords>,
    command: QuestionCommand,
    permit: &TaskCallbackPermit,
  ) -> Result<QuestionSnapshot, QuestionEventError> {
    if !permit.belongs_to(opening) {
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
  /// Attribute questions to the captured task, or to the source chat when no
  /// task was admitted.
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

/// Retain one tool's immutable question creation and revocable task/permission
/// scope.
pub(crate) struct QuestionCreation {
  operation: QuestionOperationId,
  exchange: ExchangeId,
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
    exchange: ExchangeId,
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
    exchange: ExchangeId,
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
    exchange: ExchangeId,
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
  fn call(&self) -> Option<&QuestionToolCall> {
    self.call.as_ref()
  }

  /// Normalize a blocking tool request before duplicate comparison or durable
  /// admission.
  pub(in crate::session) fn waiting(mut self) -> Self {
    for draft in &mut self.drafts {
      draft.requirement = QuestionRequirement::Required;
    }
    self
  }

  /// Read previously created question ids without republishing them.
  fn replay(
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

  /// Replay a blocking creation whose answer destination is the original tool
  /// call.
  fn replay_wait(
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

  /// Publish asynchronous questions while the original task callback permit is
  /// current.
  fn publish(
    self,
    questions: &SessionQuestions,
  ) -> Result<Vec<QuestionId>, QuestionEventError> {
    self
      .permit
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

  /// Publish blocking questions and keep their registration until the session
  /// adopts it.
  fn prepare_wait(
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

  /// Check whether the original task can still add questions.
  fn validate_task(
    &self,
    opening: &Arc<CommandRecords>,
  ) -> Result<(), QuestionEventError> {
    if !self.permit.belongs_to(opening) {
      return Err(QuestionEventError::ForeignScope);
    }
    self
      .permit
      .validate_scope()
      .map_err(QuestionEventError::TaskPermit)
  }

  /// Check the source exchange and capture the saved tool row ID when
  /// available.
  fn validate_source(
    &mut self,
    source: &Exchange,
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

/// Record whether the current provider invocation can change questions.
#[derive(Clone, Copy)]
pub(in crate::session) enum QuestionToolAdmission<'scope> {
  /// Cancellation, shutdown, or unavailable storage prevents new changes.
  Closed,
  /// Admission is open; a missing live scope still rejects authenticated
  /// callbacks.
  Open {
    scope: Option<&'scope InvocationScope>,
  },
}

impl QuestionToolAdmission<'_> {
  /// Replay committed results before checking whether the invocation can write.
  pub(in crate::session) fn apply(
    self,
    request: QuestionTool,
    services: &SessionContext,
    waits: &mut QuestionWaits,
  ) -> bool {
    let view = &services.view;
    let questions = view.get::<SessionQuestions>();
    match request {
      QuestionTool::Change { change, reply } => respond(reply, change.apply(services, self)),
      QuestionTool::Create {
        mut creation,
        reply,
      } => {
        let result = match creation.replay(questions) {
          Ok(Some(ids)) => Ok(ids),
          Ok(None) => validate_live_call(creation.call(), self, view)
            .and_then(|()| validate_creation(&mut creation, services))
            .and_then(|()| creation.publish(questions)),
          Err(error) => Err(error),
        };
        respond(reply, result)
      },
      QuestionTool::Wait { creation, reply } => {
        let result = match creation.replay_wait(questions) {
          Ok(Some(ids)) => register_wait(waits, creation, Some(ids), services),
          Ok(None) => validate_live_call(creation.call(), self, view)
            .and_then(|()| register_wait(waits, creation, None, services)),
          Err(error) => Err(error),
        };
        respond(reply, result)
      },
    }
  }
}

fn register_wait(
  waits: &mut QuestionWaits,
  mut creation: QuestionCreation,
  existing: Option<Vec<QuestionId>>,
  services: &SessionContext,
) -> Result<QuestionWait, QuestionEventError> {
  waits.check_registration()?;
  let questions = services.get::<SessionQuestions>();
  let local = match existing {
    Some(ids) => LocalQuestionWait::register(questions, ids).map_err(QuestionEventError::State)?,
    None => {
      validate_creation(&mut creation, services)?;
      creation.prepare_wait(questions)?
    },
  };
  Ok(waits.register(local))
}

fn validate_creation(
  creation: &mut QuestionCreation,
  services: &SessionContext,
) -> Result<(), QuestionEventError> {
  creation.validate_task(services.get::<CommandRecords>())?;
  let view = &services.view;
  view.get::<SharedTimeline>().read(|timeline| {
    let source = timeline
      .exchange(creation.exchange.as_str())
      .ok_or(QuestionEventError::TargetMissing)?;
    creation.validate_source(source, view.session_id())
  }).map_err(QuestionEventError::State)?
}

/// Authenticate the exact live source after cancellation/configuration has had
/// its admission opportunity.
fn validate_live_call(
  call: Option<&QuestionToolCall>,
  admission: QuestionToolAdmission<'_>,
  view: &SessionView,
) -> Result<(), QuestionEventError> {
  let QuestionToolAdmission::Open { scope: live_scope } = admission
  else {
    return Err(QuestionEventError::AdmissionClosed);
  };
  let Some(call) = call
  else {
    return if cfg!(test) {
      Ok(())
    }
    else {
      Err(QuestionEventError::ForeignScope)
    };
  };
  view.get::<SharedTimeline>().read(|timeline| {
    let source = timeline
      .exchange(call.scope().exchange_id.as_str())
      .ok_or(QuestionEventError::TargetMissing)?;
    validate_live_source(call.scope(), live_scope, view.session_id(), source)
  }).map_err(QuestionEventError::State)?
}

/// Authenticate against host admission without waiting for native turn
/// observations to be persisted.
fn validate_live_source(
  scope: &InvocationScope,
  live_scope: Option<&InvocationScope>,
  session: &str,
  source: &Exchange,
) -> Result<(), QuestionEventError> {
  // A callback can reach the session before the provider sends TurnStarted.
  if live_scope != Some(scope)
    || scope.thread().session_id().as_str() != session
    || source.session_id != session
  {
    return Err(QuestionEventError::ForeignScope);
  }
  if source.is_finished() {
    return Err(QuestionEventError::SourceFinished);
  }
  Ok(())
}

/// Report whether the callback succeeded even if the tool stopped waiting.
fn respond<T>(
  reply: oneshot::Sender<Result<T, QuestionEventError>>,
  result: Result<T, QuestionEventError>,
) -> bool {
  let changed = result.is_ok();
  let _ = reply.send(result);
  changed
}
