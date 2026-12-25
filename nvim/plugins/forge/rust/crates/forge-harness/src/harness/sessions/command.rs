//! Queue session commands and return their retained results.

use super::*;
use crate::protocol::TaskCommandStatus;
use crate::session::command::{
    Command, CommandRequest, CommandResult, ExecuteCommandError, ExpectedPauseRevision,
};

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
        if matches!(
            &request.command,
            Command::Input { expected_revision: ExpectedPauseRevision::Latest, .. }
        ) {
            self.services.view.input.check_provisional_id(&request.id)?;
        }
        if let Err(error) = self.attach_editor(sink) {
            tracing::warn!(session_id = self.services.view.session_id(), %error, "could not attach editor output");
        }
        self.sender
            .execute_identified(request, sink.clone())
            .await
    }
}

#[derive(serde::Serialize)]
struct RollbackPreview<'a> {
    preview_id: Option<&'a str>,
    files: usize,
    warning_count: usize,
    warnings: &'a [String],
    next_offset: Option<usize>,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum ReviewRefresh {
    Updated {
        review: Box<forge_plan_review::review_document::ReviewResponse>,
    },
    Reload {
        review_reload_required: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        review_error: Option<String>,
    },
}

#[derive(serde::Serialize)]
pub(super) struct CompletedCommand<'a> {
    sequence: u64,
    revision: u64,
    #[serde(flatten)]
    body: CommandReplyBody<'a>,
    command_result: &'a CommandResult,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum CommandReplyBody<'a> {
    Rollback(RollbackPreview<'a>),
    Restored(crate::protocol::rollback::RestoreResult),
    Receipt(CommandReceipt<'a>),
    Input(Box<crate::session::input::InputUpdate>),
    Result(&'a CommandResult),
    Edited {
        plan: &'a crate::plan::PlanRecord,
        #[serde(flatten)]
        refresh: ReviewRefresh,
    },
    Cancelled {
        cancel_requested: bool,
        collected: bool,
        command_id: &'a str,
        outcome: &'a crate::session::command::CommandOutcome,
    },
    CheckEditing {
        check_editing: bool,
    },
    TuiTest {
        tui_test: bool,
    },
    Preferences {
        check_timing: &'a crate::session::checks::CheckTiming,
        automatic_checks: bool,
        checks_deferred: bool,
    },
    Overrides {
        configured: bool,
        revision: &'a str,
        snapshot: &'a crate::session::checks::ConfigSnapshot,
        overrides: &'a crate::session::checks::CheckOverrides,
        task_id: Option<&'a str>,
    },
}

#[derive(serde::Serialize)]
#[serde(rename_all = "snake_case")]
enum CommandAction {
    Compact,
    Configure,
    Permission,
}

impl TaskCommandStatus {
    /// Report a committed configuration whose interrupted invocation failed to resume.
    fn for_outcome(outcome: &crate::session::command::CommandOutcome) -> Self {
        use crate::session::command::CommandOutcome;
        if outcome.configuration_resume_failed() {
            Self::Failed {
                error: CommandOutcome::CONFIGURATION_RESUME_FAILURE.to_owned(),
                error_code: CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE.to_owned(),
            }
        } else {
            Self::Completed
        }
    }
}

#[derive(serde::Serialize)]
struct CommandReceipt<'a> {
    id: &'a str,
    #[serde(flatten)]
    state: TaskCommandStatus,
    outcome: &'a crate::session::command::CommandOutcome,
    #[serde(skip_serializing_if = "Option::is_none")]
    action: Option<CommandAction>,
    #[serde(skip_serializing_if = "Option::is_none")]
    ask_model: Option<&'a Option<crate::settings::AskModel>>,
}

impl SessionHandle {
    /// Build a command response from its retained outcome and input receipts.
    pub(super) fn command_response<'a>(
        &self,
        command: &crate::session::command::Command,
        result: &'a CommandResult,
    ) -> Result<CompletedCommand<'a>> {
        self.command_response_with_review(
            command,
            result,
            ReviewRefresh::Reload {
                review_reload_required: true,
                review_error: None,
            },
        )
    }

    pub(super) fn command_response_with_review<'a>(
        &self,
        command: &crate::session::command::Command,
        result: &'a CommandResult,
        refresh: ReviewRefresh,
    ) -> Result<CompletedCommand<'a>> {
        use crate::session::command::{
            Command, CommandOutcome, ConfigurationOutcome, TaskCommandOutcome,
        };
        use crate::session::rollback::{PreparedRollbackToken, RollbackOutcome};
        let receipt = |action, ask_model| {
            CommandReplyBody::Receipt(CommandReceipt {
                id: result.id.as_str(),
                state: TaskCommandStatus::for_outcome(&result.outcome),
                outcome: &result.outcome,
                action,
                ask_model,
            })
        };
        let response = match &result.outcome {
            CommandOutcome::Rollback(RollbackOutcome::Prepared {
                token,
                files,
                warnings,
            }) => {
                let preview_id = match token {
                    PreparedRollbackToken::Workspace { preview_id, .. } => {
                        Some(preview_id.as_str())
                    }
                    PreparedRollbackToken::Thread { .. } => None,
                };
                CommandReplyBody::Rollback(RollbackPreview {
                    preview_id,
                    files: *files,
                    warning_count: warnings.len(),
                    warnings: &warnings[..warnings.len().min(50)],
                    next_offset: (warnings.len() > 50).then_some(50),
                })
            }
            CommandOutcome::Rollback(RollbackOutcome::Restored) => {
                CommandReplyBody::Restored(crate::protocol::rollback::RestoreResult {
                    restored: true,
                })
            }
            CommandOutcome::Task(TaskCommandOutcome::PlanEdited { plan, .. }) => {
                CommandReplyBody::Edited { plan, refresh }
            }
            CommandOutcome::Task(_) => receipt(None, None),
            CommandOutcome::Compacted(_) => receipt(Some(CommandAction::Compact), None),
            CommandOutcome::Cancelled(_) => CommandReplyBody::Cancelled {
                cancel_requested: true,
                collected: true,
                command_id: result.id.as_str(),
                outcome: &result.outcome,
            },
            CommandOutcome::Configured(ConfigurationOutcome::CheckEditing { enabled, .. }) => {
                CommandReplyBody::CheckEditing {
                    check_editing: *enabled,
                }
            }
            CommandOutcome::Configured(ConfigurationOutcome::TuiTest { enabled }) => {
                CommandReplyBody::TuiTest { tui_test: *enabled }
            }
            CommandOutcome::Configured(ConfigurationOutcome::CheckPreferences {
                check_timing,
                automatic_checks,
                checks_deferred,
            }) => CommandReplyBody::Preferences {
                check_timing,
                automatic_checks: *automatic_checks,
                checks_deferred: *checks_deferred,
            },
            CommandOutcome::Configured(ConfigurationOutcome::CheckOverrides {
                scope,
                overrides,
                configuration,
            }) => CommandReplyBody::Overrides {
                configured: true,
                revision: &configuration.digest,
                snapshot: configuration,
                overrides,
                task_id: scope.task_id(),
            },
            CommandOutcome::Configured(ConfigurationOutcome::Settings { ask_model, .. }) => {
                receipt(Some(CommandAction::Configure), Some(ask_model))
            }
            CommandOutcome::Configured(ConfigurationOutcome::ExecutionPolicy { .. }) => {
                receipt(Some(CommandAction::Permission), None)
            }
            CommandOutcome::Input { .. } => match command {
                Command::Input { .. } => match self.services.view.input.operation(result.id.as_str())? {
                    Some(receipt) => CommandReplyBody::Input(Box::new(receipt)),
                    None => CommandReplyBody::Result(result),
                },
                Command::Task(_)
                | Command::ContinueWorkflow(_)
                | Command::Rollback(_)
                | Command::ConfigureSession(_)
                | Command::CompactContext(_)
                | Command::CancelExchange(_) => {
                    crate::error::bail!("input outcome does not match command family")
                }
            },
        };
        // Some command bodies carry a domain revision of their own.
        Ok(CompletedCommand {
            sequence: result.sequence,
            revision: result.revision,
            body: response,
            command_result: result,
        })
    }
}

#[derive(serde::Serialize)]
struct CommandStatus<'a> {
    id: &'a str,
    sequence: u64,
    revision: u64,
    #[serde(flatten)]
    progress: StatusProgress<'a>,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum StatusProgress<'a> {
    Pending(PendingStatus<'a>),
    Finished {
        #[serde(flatten)]
        state: TaskCommandStatus,
        outcome: &'a crate::session::command::CommandOutcome,
        response: StatusResult<'a>,
    },
    Rejected {
        #[serde(flatten)]
        state: TaskCommandStatus,
        error: &'a str,
        error_code: &'static str,
        response: StatusFailure<'a>,
    },
}

#[derive(serde::Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum PendingStatus<'a> {
    Queued,
    Active {
        progress: &'a Option<crate::session::command::TaskCommandCheckpoint>,
    },
}

#[derive(serde::Serialize)]
struct StatusResult<'a> {
    result: CompletedCommand<'a>,
}

#[derive(serde::Serialize)]
struct StatusFailure<'a> {
    error: StatusError<'a>,
}

#[derive(serde::Serialize)]
struct StatusError<'a> {
    code: &'static str,
    message: &'a str,
}

/// Check the session's command records first, then its transport receipts.
pub(super) async fn respond_status(
    handle: &SessionHandle,
    request: &Request,
    sink: &MessageSender,
) -> Result<()> {
    use crate::session::command::CommandId;
    use crate::session::command_records::CommandState;
    #[derive(Deserialize)]
    struct StatusQuery<'a> {
        id: &'a str,
    }
    let query =
        StatusQuery::deserialize(&request.params).context("command identity is required")?;
    let id = CommandId::new(query.id)?;
    let response = match handle.sender.command_status(id.clone()).await? {
        None => handle
            .receipts
            .status_response(id.as_str(), request.id)?,
        Some(record) => {
            let message;
            let result;
            let checkpoint;
            let revision = record.state.revision();
            let progress = match record.state {
                CommandState::Queued { .. } => StatusProgress::Pending(PendingStatus::Queued),
                CommandState::Active { task_checkpoint, .. } => {
                    checkpoint = task_checkpoint;
                    StatusProgress::Pending(PendingStatus::Active {
                        progress: &checkpoint,
                    })
                }
                CommandState::Finished {
                    outcome: Ok(outcome),
                    ..
                } => {
                    result = CommandResult {
                        id: record.request.id.clone(),
                        sequence: record.sequence,
                        revision,
                        outcome,
                    };
                    StatusProgress::Finished {
                        state: TaskCommandStatus::for_outcome(&result.outcome),
                        outcome: &result.outcome,
                        response: StatusResult {
                            result: handle
                                .command_response(&record.request.command, &result)?,
                        },
                    }
                }
                CommandState::Finished {
                    outcome: Err(error),
                    ..
                } => {
                    message = error.to_string();
                    StatusProgress::Rejected {
                        state: TaskCommandStatus::Completed,
                        error: &message,
                        error_code: error.code(),
                        response: StatusFailure {
                            error: StatusError {
                                code: error.code(),
                                message: &message,
                            },
                        },
                    }
                }
            };
            Response::success(
                request.id,
                CommandStatus {
                    id: id.as_str(),
                    sequence: record.sequence,
                    revision,
                    progress,
                },
            )?
        }
    };
    sink.send_control_response(response).await?;
    Ok(())
}

pub(super) async fn respond_operation(
    handle: &SessionHandle,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    #[derive(Deserialize)]
    struct OperationQuery<'a> {
        operation_id: &'a str,
    }
    let OperationQuery { operation_id: id } = request
        .decode_params::<OperationQuery>()
        .context("operation_id is required")?;
    let command_id = crate::session::command::CommandId::new(id)?;
    #[derive(serde::Serialize)]
    struct Operation<'a> {
        id: &'a str,
        state: &'static str,
        sequence: u64,
        revision: u64,
        outcome: Option<&'a crate::session::command::CommandOutcome>,
        error: Option<String>,
        error_code: Option<&'static str>,
        progress: &'a crate::session::command_records::CommandState,
    }
    if let Some(record) = handle.sender.command_status(command_id).await? {
        let (state, outcome, error, error_code) = match &record.state {
            crate::session::command_records::CommandState::Queued { .. } => ("queued", None, None, None),
            crate::session::command_records::CommandState::Active { .. } => ("active", None, None, None),
            crate::session::command_records::CommandState::Finished {
                outcome: Ok(outcome),
                ..
            } => ("completed", Some(outcome), None, None),
            crate::session::command_records::CommandState::Finished {
                outcome: Err(error),
                ..
            } => ("failed", None, Some(error.to_string()), Some(error.code())),
        };
        message_sink
            .send_control_response(Response::success(
                request.id,
                Operation {
                    id: record.request.id.as_str(),
                    state,
                    sequence: record.sequence,
                    revision: record.state.revision(),
                    outcome,
                    error,
                    error_code,
                    progress: &record.state,
                },
            )?)
            .await?;
        return Ok(());
    }
    message_sink
        .send_control_response(Response::success(request.id, Option::<Operation>::None)?)
        .await?;
    Ok(())
}

pub(super) enum CommandRoute {
    Cancel,
    Configure,
    Local(configuration::ConfigurationRoute),
    Permission,
    Compact,
    Rollback,
    Input,
    Prompt,
    Continue,
    EditPlan,
    Task(crate::session::tasks::command::TaskRoute),
}

/// Select the handler before choosing between execution and transport receipts.
pub(super) fn classify(method: RuntimeMethod, request: &Request) -> Result<Option<CommandRoute>> {
    use crate::session::tasks::command::TaskRoute;
    use CommandRoute::*;
    use RuntimeMethod::*;

    let route = match method {
        SessionCommandApply => {
            match requested_action(request).context("task action is required")? {
                "cancel" | "stop" => Cancel,
                "configure" => Configure,
                "permission" => Permission,
                "compact" => Compact,
                "undo" => Rollback,
                action => match TaskRoute::deserialize(serde::de::value::StrDeserializer::<
                    serde::de::value::Error,
                >::new(action))?
                {
                    TaskRoute::Other => return Ok(None),
                    action => Task(action),
                },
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
        SessionInputApply | SessionTurnSteer => Input,
        SessionPromptSubmit => Prompt,
        SessionQuestionContinue => Continue,
        SessionPlanEntityRename | SessionPlanTestDelete | SessionPlanCheckUpdate => EditPlan,
        SessionGoalSet => Task(TaskRoute::Goal),
        SessionGoalPause => Task(TaskRoute::Pause),
        SessionGoalResume => Task(TaskRoute::Resume),
        SessionGoalClear => Task(TaskRoute::Clear),
        SessionPlanAccept => Task(TaskRoute::Execute),
        SessionPlanChangesRequest => Task(TaskRoute::RequestChanges),
        SessionPlanCancel => Task(TaskRoute::CancelPlan),
        SessionConfigure | SessionCheckOverride | SessionCheckEditingSet | SessionTuiTestToggle => {
            configuration::ConfigurationRoute::decode(request).map_or(Configure, Local)
        }
        _ => return Ok(None),
    };
    Ok(Some(route))
}

pub(super) fn requested_action(request: &Request) -> Option<&str> {
    request.params.get("action").and_then(Value::as_str)
}
