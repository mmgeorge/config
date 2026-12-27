use {
  super::*,
  super::command::CompletedCommand,
  forge_protocol::Message,
  crate::{
    protocol::{plan::{PlanFreshness, StalePaths}, question::{ContinueQuestion, PlanQuestionTarget}},
    session::{
      command::{
        CommandError, CommandId, ExecuteCommandError, PlanExecutionSelection, PlanQuestionSetSelection,
        TaskCommandError,
      },
      tasks::command::SessionCommand,
    },
  },
};

/// Answer a review freshness check without admitting a task command.
pub(super) async fn respond_plan_freshness(
  handle: &SessionHandle,
  message: Message<PlanFreshness, StalePaths>,
) -> Result<()> {
  let (PlanFreshness { plan_id, digest }, reply) = message.into_parts();
  let session_view = handle.services.view.clone();
  let paths = tokio::task::spawn_blocking(move || {
    session_view
      .plans()
      .plan_review_stale_paths(&plan_id, &digest)
  })
  .await??;
  reply.send(StalePaths { paths }).await?;
  Ok(())
}

#[cfg(test)]
pub(super) async fn apply_command(
  handle: &SessionHandle,
  command: &SessionCommand,
  request_id: u64,
  sink: &MessageSender,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let message = Message::new(request_id, None, command.clone(), sink.clone());
  apply_task(handle, message, None, turn).await
}

/// Apply a task command and send its receipt.
pub(super) async fn apply_task(
  handle: &SessionHandle,
  message: Message<SessionCommand, CompletedCommand>,
  review: Option<CapturedReview>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let (mut command, reply) = message.into_parts();
  if let Some(review) = review {
    review.bind(&mut command);
  }
  let sink = reply.sender();
  let session_view = &handle.services.view;
  use crate::session::command::{Command, CommandId, CommandRequest, TaskCommand};
  let id = CommandId::new(command.operation_id.clone())?;
  let result = async {
    let current = handle.services.tasks.current().map_err(|_| {
      ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
    })?;
    let source_plan = match (&command.action, TaskCommand::source_plan_id(&command.action)) {
      (crate::session::tasks::command::SessionAction::Execute { selection }, _) => {
        let store = crate::history::ReadStore::current(&session_view.data_root).map_err(|_| {
          ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
        })?;
        match selection.plan_id.as_deref() {
          Some(id) => store.load_plan(id),
          None => store
            .list_plan(session_view.session_id())
            .map(|plans| plans.into_iter().rev().find(|plan| plan.model_revision > 0)),
        }
        .map_err(|_| {
          ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
        })?
      },

      (
        crate::session::tasks::command::SessionAction::RequestChanges { review }
        | crate::session::tasks::command::SessionAction::CancelPlan { review },
        _,
      ) => {
        let selected = review
          .plan_id
          .as_deref()
          .or_else(|| current.as_ref().and_then(|task| task.plan_id()));
        match selected {
          Some(id) => crate::history::ReadStore::current(&session_view.data_root)
            .and_then(|store| {
              store
                .load_plan(id)
                .map_err(forge_history::StorageError::from)
            })
            .map_err(|_| {
              ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
            })?,
          None => None,
        }
      },
      (_, Some(plan)) => crate::history::ReadStore::current(&session_view.data_root)
        .and_then(|store| {
          store
            .load_plan(plan)
            .map_err(forge_history::StorageError::from)
        })
        .map_err(|_| {
          ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::StateUnavailable))
        })?,
      (_, None) => None,
    };
    let mut action = command.action.clone();
    let mut prepare_sources = || -> Result<()> {
      use crate::session::tasks::command::SessionAction;
      let mut selected = Vec::new();
      match &mut action {
        SessionAction::NewGoal { text } | SessionAction::NewPlan { text } => {
          if let Some(attachments) = &command.attachments {
            selected.push((text, attachments.clone()));
          }
        },
        SessionAction::RequestChanges { review } | SessionAction::CancelPlan { review } => {
          if !review.attachments.is_empty() {
            selected.push((
              review.comment.get_or_insert_with(String::new),
              std::mem::take(&mut review.attachments),
            ));
          }
          for annotation in &mut review.annotations {
            selected.push((&mut annotation.body, std::mem::take(&mut annotation.attachments)));
          }
        },
        _ => {},
      }
      selected.retain(|(_, attachments)| !attachments.is_empty());
      if selected.is_empty() {
        return Ok(());
      }
      let store = crate::history::ReadStore::current(&session_view.data_root)?;
      let session = store
        .load_session(session_view.session_id())?
        .context("task session is missing")?;
      let workspace = std::path::Path::new(&session.workspace);
      for (text, selections) in selected {
        let sources = crate::attachment::render_source_references(workspace, selections)?;
        if !text.is_empty() {
          text.push_str("\n\n");
        }
        text.push_str(&sources);
      }
      Ok(())
    };
    prepare_sources().map_err(|error| {
      let failure = TaskCommandError::rejected_with_cause(&error);
      ExecuteCommandError::Failed(CommandError::Task(failure))
    })?;
    let intent = TaskCommand::from_session_action(&action, current.as_ref(), source_plan.as_ref())
      .map_err(|error| ExecuteCommandError::Failed(CommandError::Task(error)))?;
    handle
      .execute_command(
        CommandRequest {
          id,
          command: Command::Task(intent),
        },
        sink,
        turn,
      )
      .await
  }
  .await;
  let result =
    match result {
      Ok(result) => result,
      Err(error) => {
        match &error {
          ExecuteCommandError::Failed(CommandError::Task(
            TaskCommandError::CommandRejected { stale_paths, .. },
          )) if !stale_paths.is_empty() => reply.fail_control_with_details(
            error.code(),
            error.to_string(),
            StalePaths { paths: stale_paths.clone() },
          ).await?,
          ExecuteCommandError::Failed(CommandError::Task(TaskCommandError::AwaitingAnswer {
            question_set,
          })) => reply.fail_control_with_details(
            error.code(),
            error.to_string(),
            AwaitingAnswer { question_set },
          ).await?,
          _ => reply.fail_control(error.code(), error.to_string()).await?,
        }
        return Ok(());
      },
    };
  reply.send_control(super::command::command_response(result)?).await?;
  Ok(())
}

/// Approve a plan after the user answers its review questions.
pub(super) async fn continue_questions(
  handle: &SessionHandle,
  message: Message<ContinueQuestion, CompletedCommand>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  use crate::session::command::{Command, CommandRequest, TaskCommand};
  let (ContinueQuestion { operation_id, target }, reply) = message.into_parts();
  let id = CommandId::new(operation_id)?;
  let selection = select_answered_plan(handle, &target)?;
  let result = handle
    .execute_command(
      CommandRequest {
        id,
        command: Command::Task(TaskCommand::ExecutePlan(selection)),
      },
      reply.sender(),
      turn,
    )
    .await;
  match result {
    Ok(result) => reply.send_control(super::command::command_response(result)?).await?,
    Err(error) => reply.fail_control(error.code(), error.to_string()).await?,
  }
  Ok(())
}

fn answers_target(selection: &PlanExecutionSelection, target: &PlanQuestionTarget) -> bool {
  selection.source().id().as_str() == target.id
    && selection
      .questions()
      .is_some_and(|questions| questions.id().as_str() == target.set_id)
}

fn select_answered_plan(
  handle: &SessionHandle,
  target: &PlanQuestionTarget,
) -> Result<PlanExecutionSelection> {
  let view = &handle.services.view;
  let plan = crate::history::ReadStore::current(&view.data_root)?
    .load_plan(&target.id)?
    .context("selected review plan is missing")?;
  ensure!(plan.session_id == view.session_id(), "plan belongs to another session");
  let questions = PlanQuestionSetSelection::capture(
    plan
      .review_questions()
      .context("selected review questions are missing")?,
  )?;
  let current = handle.services.tasks.current()?;
  let selection = PlanExecutionSelection::capture_answered(&plan, current.as_ref(), questions)?;
  ensure!(answers_target(&selection, target), "selected question set changed");
  Ok(selection)
}

/// Execute a plan edit and refresh the review document when present.
pub(super) async fn apply_plan_edit(
  handle: &SessionHandle,
  message: Message<PlanEditMessage, CompletedCommand>,
  review: Option<CapturedReview>,
  syntax: &Arc<SourceAnalysis>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  use crate::session::command::{Command, CommandRequest, PlanEdit, TaskCommand};
  let (message, reply) = message.into_parts();
  let (id, intent) = message.into_request(review.as_ref())?;
  let plan = crate::history::ReadStore::current(&handle.services.view.data_root)?
    .load_plan(intent.plan.as_str())?
    .context("selected plan is missing")?;
  ensure!(
    plan.session_id == handle.services.view.session_id(),
    "plan belongs to another session"
  );
  let current = handle.services.tasks.current()?;
  let edit = PlanEdit::capture(&plan, current.as_ref(), intent)?;
  match handle
    .execute_command(
      CommandRequest {
        id,
        command: Command::Task(TaskCommand::EditPlan(edit)),
      },
      reply.sender(),
      turn,
    )
    .await
  {
    Ok(result) => {
      use super::command::ReviewRefresh;
      let refresh = match &review {
        Some(review) => {
          match refresh_edited_review(handle, &result, &review.document, syntax).await {
            Ok(review) => ReviewRefresh::Updated {
              review: Box::new(review),
            },
            Err(error) => ReviewRefresh::Failed {
              review_error: format!(
                "Plan changed, but the open review could not update: {error:#}"
              ),
            },
          }
        },
        None => ReviewRefresh::None {},
      };
      reply.send_control(super::command::command_response_with_review(result, refresh)?).await?;
    },
    Err(error) => reply.fail_control(error.code(), error.to_string()).await?,
  }
  Ok(())
}

#[derive(serde::Serialize)]
struct AwaitingAnswer<'a> {
  question_set: &'a str,
}

/// The plan and edit selected by the request.
pub(super) struct PlanEditMessage {
  id: CommandId,
  plan_id: Option<String>,
  expected_version: u64,
  digest: Option<String>,
  change: crate::session::command::PlanEditChange,
}

impl PlanEditMessage {
  /// Decode the requested change and expected plan version.
  pub(super) fn decode(method: RuntimeMethod, request: &Request) -> Result<Self> {
    use crate::session::command::PlanEditChange;
    #[derive(serde::Deserialize)]
    struct Fields {
      plan_id: Option<String>,
      expected_version: u64,
      digest: Option<String>,
      symbol: Option<String>,
      name: Option<String>,
      #[serde(default)]
      tests: Vec<crate::plan::PlanTestSelection>,
      invocations: Option<Vec<forge_protocol::checks::Invocation>>,
    }
    let Fields { plan_id, expected_version, digest, symbol, name, tests, invocations } =
      request.decode_params()?;
    let change = match method {
      RuntimeMethod::SessionPlanEntityRename => PlanEditChange::RenameSymbol {
        symbol: symbol.context("symbol is required")?,
        name: name.context("a new symbol name is required")?,
      },
      RuntimeMethod::SessionPlanTestDelete => PlanEditChange::DeleteTests { tests },
      RuntimeMethod::SessionPlanCheckUpdate => PlanEditChange::UpdateChecks { invocations, tests },
      _ => unreachable!("only plan edit methods use this decoder"),
    };
    let id = CommandId::new(
      request
        .decode_params::<OperationIdentity>()
        .ok()
        .and_then(|identity| identity.operation_id)
        .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    Ok(Self { id, plan_id, expected_version, digest, change })
  }

  fn into_request(self, review: Option<&CapturedReview>) -> Result<(CommandId, crate::session::command::PlanEditRequest)> {
    use crate::session::command::{PlanEditRequest, PlanId};
    let (plan_id, digest) = match review {
      Some(review) => (review.submission.plan_id.clone(), review.submission.digest.clone()),
      None => (self.plan_id.context("plan_id is required")?, self.digest.context("digest is required")?),
    };
    Ok((self.id, PlanEditRequest {
      plan: PlanId::new(plan_id)?,
      expected_version: self.expected_version,
      digest,
      change: self.change,
    }))
  }
}

/// Rebuild only the edited revision; a newer plan cannot be reported as its
/// completion.
async fn refresh_edited_review(
  handle: &SessionHandle,
  result: &crate::session::command::CommandResult,
  document: &forge_buffer::identity::DocumentId,
  syntax: &Arc<SourceAnalysis>,
) -> Result<forge_plan_review::review_document::ReviewResponse> {
  let crate::session::command::CommandOutcome::Task(
    crate::session::command::TaskCommandOutcome::PlanEdited {
      source: selected,
      plan,
      ..
    },
  ) = &result.outcome
  else {
    crate::error::bail!("plan edit returned another command outcome");
  };
  let validate = || -> Result<()> {
    let current = crate::history::ReadStore::current(&handle.services.view.data_root)?
      .load_plan(&plan.id)?
      .context("edited plan is missing")?;
    selected.validate(&current)?;
    Ok(())
  };
  validate()?;
  let mut source = handle.services.view.plans().capture_plan_review(
    &plan.id,
    plan
      .review_digest
      .as_deref()
      .context("edited plan has no review digest")?,
  )?;
  source.execution_review = handle.services.view.execution_review(&plan.id).await?;
  let expected_version = handle.plan_review.prepare_update(document, &mut source)?;
  source.analyze(syntax, || Ok(validate()?)).await?;
  validate()?;
  handle
    .plan_review
    .update(document, source, expected_version)
    .map_err(crate::HarnessError::from)
}

/// The plan and comments shown by the open review that sent a request.
pub(super) struct CapturedReview {
  document: forge_buffer::identity::DocumentId,
  submission: forge_plan_review::review_document::ReviewSubmission,
}

impl CapturedReview {
  /// Save the open review's draft comments, then capture the plan and comments
  /// it shows.
  pub(super) fn capture(handle: &SessionHandle, request: &Request) -> Result<Option<Self>> {
    #[derive(Deserialize)]
    struct OpenReview {
      #[serde(default, deserialize_with = "supplied")]
      review: Option<forge_buffer::input::DocumentInput>,
      #[serde(default, deserialize_with = "supplied")]
      draft_annotation: Option<Vec<crate::plan::ReviewAnnotation>>,
      #[serde(default, deserialize_with = "advisory")]
      draft_source_digest: Option<String>,
    }
    let OpenReview {
      review,
      draft_annotation,
      draft_source_digest,
    } = request
      .decode_params()
      .context("plan review submission requires an object")?;
    let Some(input) = review
    else {
      return Ok(None);
    };
    if let Some(annotation) = draft_annotation {
      let digest =
        draft_source_digest.context("plan annotation capture requires its saved source digest")?;
      handle
        .plan_review
        .save_annotations(&input.document, &digest, annotation)?;
    }
    Ok(Some(Self {
      document: input.document.clone(),
      submission: handle.plan_review.submission(input)?,
    }))
  }

  /// Bind a review decision to the captured plan, replacing any identity the
  /// caller sent.
  pub(super) fn bind(self, command: &mut SessionCommand) {
    use crate::session::tasks::command::SessionAction;
    let submission = self.submission;
    match &mut command.action {
      SessionAction::Execute { selection } => {
        selection.plan_id = Some(submission.plan_id);
        selection.digest = Some(submission.digest);
        selection.saved_source_digest = Some(submission.saved_source_digest);
        selection.annotations = submission.annotations;
        selection.metadata = Default::default();
      },
      SessionAction::RequestChanges { review } | SessionAction::CancelPlan { review } => {
        review.plan_id = Some(submission.plan_id);
        review.digest = Some(submission.digest);
        review.saved_source_digest = Some(submission.saved_source_digest);
        review.annotations = submission.annotations;
        review.metadata = Default::default();
      },
      _ => unreachable!("only plan decisions carry a review"),
    }
  }
}
