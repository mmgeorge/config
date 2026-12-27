//! Queue session commands and return their retained results.

use {
  super::*,
  crate::{
    protocol::{TaskCommandStatus, input::CancelReceipt},
    session::command::CommandResult,
  },
  forge_protocol::Message,
};

#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum ReviewRefresh {
  Updated {
    review: Box<forge_plan_review::review_document::ReviewResponse>,
  },
  Failed {
    review_error: String,
  },
  /// The edit came from no open review.
  None {},
}

#[derive(serde::Serialize)]
pub(super) struct CompletedCommand {
  sequence: u64,
  revision: u64,
  #[serde(flatten)]
  body: CommandReplyBody,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum CommandReplyBody {
  Receipt(CommandReceipt),
  Edited {
    plan: Box<crate::plan::PlanRecord>,
    #[serde(flatten)]
    refresh: ReviewRefresh,
  },
  CheckEditing {
    check_editing: bool,
  },
  TuiTest {
    tui_test: bool,
  },
}

#[derive(serde::Serialize)]
struct CommandReceipt {
  id: String,
  #[serde(flatten)]
  state: TaskCommandStatus,
  outcome: crate::session::command::CommandOutcome,
}

/// Build the reply to a task command, check-editing change or TUI-test change
/// from its result.
pub(super) fn command_response(result: CommandResult) -> Result<CompletedCommand> {
  command_response_with_review(result, ReviewRefresh::None {})
}

/// Include the refreshed review alongside a committed plan edit.
pub(super) fn command_response_with_review(
  result: CommandResult,
  refresh: ReviewRefresh,
) -> Result<CompletedCommand> {
  use crate::session::command::{CommandOutcome, ConfigurationOutcome, TaskCommandOutcome};
  let response = match result.outcome {
    CommandOutcome::Task(TaskCommandOutcome::PlanEdited { plan, .. }) => {
      CommandReplyBody::Edited { plan, refresh }
    },
    outcome @ CommandOutcome::Task(_) => CommandReplyBody::Receipt(CommandReceipt {
      id: result.id.as_str().to_owned(),
      state: TaskCommandStatus::Completed,
      outcome,
    }),
    CommandOutcome::Configured(ConfigurationOutcome::CheckEditing { enabled, .. }) => {
      CommandReplyBody::CheckEditing {
        check_editing: enabled,
      }
    },
    CommandOutcome::Configured(ConfigurationOutcome::TuiTest { enabled }) => {
      CommandReplyBody::TuiTest { tui_test: enabled }
    },
    CommandOutcome::Configured(_)
    | CommandOutcome::Input { .. }
    | CommandOutcome::Rollback(_)
    | CommandOutcome::Compacted(_)
    | CommandOutcome::Cancelled(_) => {
      crate::error::bail!("session returned an outcome for a different command")
    },
  };
  // Some command bodies carry a domain revision of their own.
  Ok(CompletedCommand {
    sequence: result.sequence,
    revision: result.revision,
    body: response,
  })
}

/// An admitted command with its decoded parameters and reply destination.
pub(super) enum CommandMessage {
  Stop(Message<cancellation::StopCommand, CancelReceipt>),
  Interrupt(Message<crate::session::command::CommandId, crate::protocol::input::InterruptReceipt>),
  Configure(
    Message<configuration::NativeConfiguration, crate::protocol::configuration::ConfigurationReceipt>,
  ),
  Local(Message<crate::session::command::CommandRequest, CompletedCommand>),
  Compact(Message<crate::session::command::CommandRequest, compaction::Receipt>),
  Rollback(Message<rollback::RollbackRequest, rollback::RollbackReply>),
  Continue(Message<crate::protocol::question::ContinueQuestion, CompletedCommand>),
  EditPlan(Message<task_state::PlanEditMessage, CompletedCommand>),
  Task(Message<crate::session::tasks::command::SessionCommand, CompletedCommand>),
}

impl CommandMessage {
  /// Keep provisional cancellation ahead of normal editor input attachment.
  pub(super) fn is_cancel(&self) -> bool {
    matches!(self, Self::Stop(_) | Self::Interrupt(_))
  }

  /// Submit the command to the session and deliver its recorded outcome.
  pub(super) async fn apply(
    self,
    handle: &SessionHandle,
    review: Option<task_state::CapturedReview>,
    syntax: &Arc<SourceAnalysis>,
    turn: crate::session::RequestTurn,
  ) -> Result<()> {
    match self {
      Self::Stop(message) => cancellation::stop(handle, message, turn).await,
      Self::Interrupt(message) => cancellation::interrupt(handle, message, turn).await,
      Self::Configure(message) => configuration::apply_native(handle, message, turn).await,
      Self::Local(message) => configuration::apply_local(handle, message, turn).await,
      Self::Compact(message) => compaction::apply(handle, message, turn).await,
      Self::Rollback(message) => rollback::apply(handle, message, turn).await,
      Self::Continue(message) => task_state::continue_questions(handle, message, turn).await,
      Self::EditPlan(message) => {
        task_state::apply_plan_edit(handle, message, review, syntax, turn).await
      },
      Self::Task(message) => task_state::apply_task(handle, message, review, turn).await,
    }
  }
}

/// Decode a request selected for the session command path.
pub(super) fn classify(
  method: RuntimeMethod,
  request: &Request,
  session_id: &str,
  sender: &MessageSender,
) -> Result<Option<CommandMessage>> {
  use {
    crate::session::tasks::command::{SessionCommand, TaskRoute},
    CommandMessage::*,
    RuntimeMethod::*,
  };

  macro_rules! message {
    ($variant:ident, $params:expr) => {
      $variant(Message::new(
        request.id,
        Some(session_id.to_owned()),
        $params,
        sender.clone(),
      ))
    };
  }
  let message = match method {
    SessionCommandApply => {
      let action = requested_action(request).context("task action is required")?;
      let decoder = serde::de::value::StrDeserializer::<serde::de::value::Error>::new(action);
      let route = TaskRoute::deserialize(decoder)?;
      if matches!(route, TaskRoute::Other) {
        return Ok(None);
      }
      message!(Task, SessionCommand::parse_request(request, route)?)
    },
    SessionTurnCancel => message!(Stop, cancellation::decode_stop(request)?),
    SessionTurnInterrupt => message!(Interrupt, cancellation::decode_id(request)?),
    SessionPermissionSet => {
      message!(Configure, configuration::NativeConfiguration::decode(request, ConfigurationAction::Permission)?)
    },
    SessionConfigure => {
      message!(Configure, configuration::NativeConfiguration::decode(request, ConfigurationAction::Configure)?)
    },
    SessionCheckEditingSet | SessionTuiTestToggle => {
      message!(Local, configuration::decode_local(request, method)?)
    },
    SessionCompact => message!(Compact, compaction::decode_command(request)?),
    SessionExchangeRollbackPrepare | SessionExchangeRollbackApply => {
      message!(Rollback, rollback::RollbackRequest::decode(method, request)?)
    },
    SessionExchangeRecovery if matches!(requested_action(request), Some("continue" | "undo")) => {
      message!(Rollback, rollback::RollbackRequest::decode(method, request)?)
    },
    SessionQuestionContinue => message!(Continue, request.decode_params()?),
    SessionPlanEntityRename | SessionPlanTestDelete | SessionPlanCheckUpdate => {
      message!(EditPlan, task_state::PlanEditMessage::decode(method, request)?)
    },
    SessionPlanAccept => message!(Task, SessionCommand::parse_request(request, TaskRoute::Execute)?),
    SessionPlanChangesRequest => message!(Task, SessionCommand::parse_request(request, TaskRoute::RequestChanges)?),
    SessionPlanCancel => message!(Task, SessionCommand::parse_request(request, TaskRoute::CancelPlan)?),
    _ => return Ok(None),
  };
  Ok(Some(message))
}

/// Read the action discriminator for legacy action-based methods.
pub(super) fn requested_action(request: &Request) -> Option<&str> {
  request.params.get("action").and_then(Value::as_str)
}
