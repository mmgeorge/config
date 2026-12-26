//! Queue session commands and return their retained results.

use super::*;
use crate::protocol::TaskCommandStatus;
use crate::session::command::{CommandRequest, CommandResult, ExecuteCommandError};

impl SessionHandle {
    /// Admit one immutable intent and await its finite committed outcome.
    /// Stop admission when session shutdown begins; dropping the waiter never cancels owned work.
    pub(super) async fn execute_command(
        &self,
        request: CommandRequest,
        sink: &MessageSender,
    ) -> std::result::Result<CommandResult, ExecuteCommandError> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ExecuteCommandError::SessionClosed);
        }
        if let Err(error) = self.attach_editor(sink) {
            tracing::warn!(session_id = self.services.view.session_id(), %error, "could not attach editor output");
        }
        self.sender.execute_identified(request, sink.clone()).await
    }
}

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
pub(super) struct CompletedCommand<'a> {
    sequence: u64,
    revision: u64,
    #[serde(flatten)]
    body: CommandReplyBody<'a>,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum CommandReplyBody<'a> {
    Receipt(CommandReceipt<'a>),
    Edited {
        plan: &'a crate::plan::PlanRecord,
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
struct CommandReceipt<'a> {
    id: &'a str,
    #[serde(flatten)]
    state: TaskCommandStatus,
    outcome: &'a crate::session::command::CommandOutcome,
}

/// Build the reply to a task command, check-editing change or TUI-test change from its result.
pub(super) fn command_response<'a>(result: &'a CommandResult) -> Result<CompletedCommand<'a>> {
    command_response_with_review(result, ReviewRefresh::None {})
}

pub(super) fn command_response_with_review<'a>(
    result: &'a CommandResult,
    refresh: ReviewRefresh,
) -> Result<CompletedCommand<'a>> {
    use crate::session::command::{CommandOutcome, ConfigurationOutcome, TaskCommandOutcome};
    let response = match &result.outcome {
        CommandOutcome::Task(TaskCommandOutcome::PlanEdited { plan, .. }) => {
            CommandReplyBody::Edited { plan, refresh }
        }
        CommandOutcome::Task(_) => CommandReplyBody::Receipt(CommandReceipt {
            id: result.id.as_str(),
            state: TaskCommandStatus::Completed,
            outcome: &result.outcome,
        }),
        CommandOutcome::Configured(ConfigurationOutcome::CheckEditing { enabled, .. }) => {
            CommandReplyBody::CheckEditing {
                check_editing: *enabled,
            }
        }
        CommandOutcome::Configured(ConfigurationOutcome::TuiTest { enabled }) => {
            CommandReplyBody::TuiTest { tui_test: *enabled }
        }
        CommandOutcome::Configured(_)
        | CommandOutcome::Input { .. }
        | CommandOutcome::Rollback(_)
        | CommandOutcome::Compacted(_)
        | CommandOutcome::Cancelled(_) => {
            crate::error::bail!("session returned an outcome for a different command")
        }
    };
    // Some command bodies carry a domain revision of their own.
    Ok(CompletedCommand {
        sequence: result.sequence,
        revision: result.revision,
        body: response,
    })
}

pub(super) enum CommandRoute {
    Cancel,
    Configure,
    Local(configuration::ConfigurationRoute),
    Permission,
    Compact,
    Rollback,
    Input,
    Continue,
    EditPlan,
    Task(crate::session::tasks::command::TaskRoute),
}

/// Select the handler for a request that the session queues as a command.
pub(super) fn classify(method: RuntimeMethod, request: &Request) -> Result<Option<CommandRoute>> {
    use crate::session::tasks::command::TaskRoute;
    use CommandRoute::*;
    use RuntimeMethod::*;

    let route = match method {
        SessionCommandApply => {
            let action = requested_action(request).context("task action is required")?;
            let decoder = serde::de::value::StrDeserializer::<serde::de::value::Error>::new(action);
            match TaskRoute::deserialize(decoder)? {
                TaskRoute::Other => return Ok(None),
                route => Task(route),
            }
        }
        SessionTurnCancel | SessionTurnInterrupt => Cancel,
        SessionPermissionSet => Permission,
        SessionCompact => Compact,
        SessionExchangeRollbackPrepare | SessionExchangeRollbackApply => Rollback,
        SessionExchangeRecovery
            if matches!(requested_action(request), Some("continue" | "undo")) =>
        {
            Rollback
        }
        SessionInputApply => Input,
        SessionQuestionContinue => Continue,
        SessionPlanEntityRename | SessionPlanTestDelete | SessionPlanCheckUpdate => EditPlan,
        SessionPlanAccept => Task(TaskRoute::Execute),
        SessionPlanChangesRequest => Task(TaskRoute::RequestChanges),
        SessionPlanCancel => Task(TaskRoute::CancelPlan),
        SessionConfigure | SessionCheckEditingSet | SessionTuiTestToggle => {
            configuration::ConfigurationRoute::decode(request).map_or(Configure, Local)
        }
        _ => return Ok(None),
    };
    Ok(Some(route))
}

pub(super) fn requested_action(request: &Request) -> Option<&str> {
    request.params.get("action").and_then(Value::as_str)
}
