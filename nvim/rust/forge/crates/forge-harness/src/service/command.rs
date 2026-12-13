//! Admit normalized caller commands through the session's single owner boundary.

use super::*;
use crate::exchange::command::{CommandRequest, CommandResult, ExecuteCommandError};
use crate::protocol::CommandCompletionState;

impl SessionController {
    /// Admit one immutable intent and await its finite committed outcome.
    /// Stop admission when session shutdown begins; dropping the waiter never cancels owned work.
    pub(super) async fn execute_command(
        &self,
        request: CommandRequest,
        sink: &MessageSender,
    ) -> std::result::Result<CommandResult, ExecuteCommandError> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ExecuteCommandError::OwnerClosed);
        }
        self.exchange_owner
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
        review: Value,
    },
    Reload {
        review_reload_required: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        review_error: Option<String>,
    },
}

#[derive(serde::Serialize)]
struct CompletedCommand<'a> {
    sequence: u64,
    revision: u64,
    #[serde(flatten)]
    body: Value,
    command_result: &'a CommandResult,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum CommandReplyBody<'a> {
    Edited {
        plan: &'a crate::plan::PlanRecord,
        #[serde(flatten)]
        refresh: ReviewRefresh,
    },
    Cancelled {
        cancel_requested: bool,
        collected: bool,
        command_id: &'a str,
        outcome: &'a crate::exchange::command::CommandOutcome,
    },
    CheckEditing {
        check_editing: bool,
    },
    TuiTest {
        tui_test: bool,
    },
    Preferences {
        check_timing: &'a crate::checks::CheckTiming,
        automatic_checks: bool,
        checks_deferred: bool,
    },
    Overrides {
        configured: bool,
        revision: &'a str,
        snapshot: &'a crate::checks::ConfigSnapshot,
        overrides: &'a crate::checks::CheckOverrides,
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

impl CommandCompletionState {
    /// Report a committed configuration whose interrupted invocation failed to resume.
    fn for_outcome(outcome: &crate::exchange::command::CommandOutcome) -> Self {
        use crate::exchange::command::CommandOutcome;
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
    state: CommandCompletionState,
    outcome: &'a crate::exchange::command::CommandOutcome,
    #[serde(skip_serializing_if = "Option::is_none")]
    action: Option<CommandAction>,
    #[serde(skip_serializing_if = "Option::is_none")]
    ask_model: Option<&'a Option<crate::settings::AskModel>>,
}

impl SessionController {
    /// Project immutable completion evidence using only retained outcomes and immutable input receipts.
    pub(super) fn command_response(
        &self,
        command: &crate::exchange::command::Command,
        result: &CommandResult,
    ) -> Result<Value> {
        self.command_response_with_review(
            command,
            result,
            ReviewRefresh::Reload {
                review_reload_required: true,
                review_error: None,
            },
        )
    }

    pub(super) fn command_response_with_review(
        &self,
        command: &crate::exchange::command::Command,
        result: &CommandResult,
        refresh: ReviewRefresh,
    ) -> Result<Value> {
        use crate::exchange::command::{
            Command, CommandOutcome, ConfigurationOutcome, TaskCommandOutcome,
        };
        use crate::exchange::rollback::{PreparedRollbackToken, RollbackOutcome};
        let receipt = |action, ask_model| {
            serde_json::to_value(CommandReceipt {
                id: result.id.as_str(),
                state: CommandCompletionState::for_outcome(&result.outcome),
                outcome: &result.outcome,
                action,
                ask_model,
            })
        };
        let response = match &result.outcome {
            CommandOutcome::Agent(outcome) => owner_commands::agent_response(outcome)?,
            CommandOutcome::Rollback(RollbackOutcome::Prepared {
                token,
                files,
                warnings,
            }) => {
                let preview_id = match token {
                    PreparedRollbackToken::Workspace { preview_id, .. } => {
                        Some(preview_id.as_str())
                    }
                    PreparedRollbackToken::Conversation { .. } => None,
                };
                serde_json::to_value(RollbackPreview {
                    preview_id,
                    files: *files,
                    warning_count: warnings.len(),
                    warnings: &warnings[..warnings.len().min(50)],
                    next_offset: (warnings.len() > 50).then_some(50),
                })?
            }
            CommandOutcome::Rollback(RollbackOutcome::Restored) => {
                serde_json::to_value(crate::protocol::rollback::RestoreResult { restored: true })?
            }
            CommandOutcome::Task(TaskCommandOutcome::PlanEdited { plan, .. }) => {
                serde_json::to_value(CommandReplyBody::Edited { plan, refresh })?
            }
            CommandOutcome::Task(_) => receipt(None, None)?,
            CommandOutcome::Compacted(_) => receipt(Some(CommandAction::Compact), None)?,
            CommandOutcome::Cancelled(_) => serde_json::to_value(CommandReplyBody::Cancelled {
                cancel_requested: true,
                collected: true,
                command_id: result.id.as_str(),
                outcome: &result.outcome,
            })?,
            CommandOutcome::Configured(ConfigurationOutcome::CheckEditing { enabled }) => {
                serde_json::to_value(CommandReplyBody::CheckEditing {
                    check_editing: *enabled,
                })?
            }
            CommandOutcome::Configured(ConfigurationOutcome::TuiTest { enabled }) => {
                serde_json::to_value(CommandReplyBody::TuiTest { tui_test: *enabled })?
            }
            CommandOutcome::Configured(ConfigurationOutcome::CheckPreferences {
                check_timing,
                automatic_checks,
                checks_deferred,
            }) => serde_json::to_value(CommandReplyBody::Preferences {
                check_timing,
                automatic_checks: *automatic_checks,
                checks_deferred: *checks_deferred,
            })?,
            CommandOutcome::Configured(ConfigurationOutcome::CheckOverrides {
                scope,
                overrides,
                configuration,
            }) => serde_json::to_value(CommandReplyBody::Overrides {
                configured: true,
                revision: &configuration.digest,
                snapshot: configuration,
                overrides,
                task_id: scope.task_id(),
            })?,
            CommandOutcome::Configured(ConfigurationOutcome::InputTimeouts {
                approval_timeout,
                tool_timeout,
            }) => serde_json::to_value(crate::protocol::settings::Timeouts {
                approval_timeout: *approval_timeout,
                tool_timeout: *tool_timeout,
            })?,
            CommandOutcome::Configured(ConfigurationOutcome::Settings { ask_model, .. }) => {
                receipt(Some(CommandAction::Configure), Some(ask_model))?
            }
            CommandOutcome::Configured(ConfigurationOutcome::ExecutionPolicy { .. }) => {
                receipt(Some(CommandAction::Permission), None)?
            }
            CommandOutcome::Input { .. } => match command {
                Command::Input(_) => {
                    match self.coordinator.submissions.operation(result.id.as_str())? {
                        Some(receipt) => serde_json::to_value(receipt)?,
                        None => serde_json::to_value(result)?,
                    }
                }
                Command::Task(_)
                | Command::ContinueWorkflow(_)
                | Command::Agent(_)
                | Command::Rollback(_)
                | Command::ConfigureSession(_)
                | Command::CompactContext(_)
                | Command::CancelExchange(_) => {
                    anyhow::bail!("input outcome does not match command family")
                }
            },
        };
        if !response.is_object() {
            return Ok(response);
        }
        // Some command bodies carry a domain revision of their own.
        Ok(serde_json::to_value(CompletedCommand {
            sequence: result.sequence,
            revision: result.revision,
            body: response,
            command_result: result,
        })?)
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
        state: CommandCompletionState,
        outcome: &'a crate::exchange::command::CommandOutcome,
        response: StatusResult,
    },
    Rejected {
        #[serde(flatten)]
        state: CommandCompletionState,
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
        progress: &'a Option<crate::exchange::command::TaskCommandCheckpoint>,
    },
}

#[derive(serde::Serialize)]
struct StatusResult {
    result: Value,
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

/// Prefer durable owner history; only unknown identities consult the old transport receipt cache.
pub(super) async fn respond_status(
    controller: &SessionController,
    request: &Request,
    sink: &MessageSender,
) -> Result<()> {
    use crate::exchange::command::CommandId;
    use crate::exchange::journal::CommandState;
    #[derive(Deserialize)]
    struct StatusQuery<'a> {
        id: &'a str,
    }
    let query =
        StatusQuery::deserialize(&request.params).context("command identity is required")?;
    let id = CommandId::new(query.id)?;
    let response = match controller.exchange_owner.command_status(id.clone()).await? {
        None => controller
            .coordinator
            .status_response(id.as_str(), request.id)?,
        Some(record) => {
            let message;
            let progress = match &record.state {
                CommandState::Queued { .. } => StatusProgress::Pending(PendingStatus::Queued),
                CommandState::Active { task_commit, .. } => {
                    StatusProgress::Pending(PendingStatus::Active {
                        progress: task_commit,
                    })
                }
                CommandState::Finished {
                    outcome: Ok(outcome),
                    ..
                } => {
                    let result = CommandResult {
                        id: record.request.id.clone(),
                        sequence: record.sequence,
                        revision: record.state.revision(),
                        outcome: outcome.clone(),
                    };
                    StatusProgress::Finished {
                        state: CommandCompletionState::for_outcome(outcome),
                        outcome,
                        response: StatusResult {
                            result: controller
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
                        state: CommandCompletionState::Completed,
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
                    revision: record.state.revision(),
                    progress,
                },
            )?
        }
    };
    sink.send_control_response(response).await?;
    Ok(())
}

/// Recognize all caller command aliases before the transport coordinator can create a second owner.
pub(super) fn handles_owner_command(
    controller: &SessionController,
    request: &Request,
) -> Result<bool> {
    if cancellation::handles(request)
        || native_settings::handles(request)
        || native_permission::handles(request)
        || compaction::handles(request)
        || local_configuration::handles(request)
        || task_state::handles(controller, request)?
    {
        return Ok(true);
    }
    let method = RuntimeMethod::decode(&request.method)?;
    Ok(owner_commands::handles(method, request)
        || matches!(
            method,
            RuntimeMethod::SessionInputApply
                | RuntimeMethod::SessionTurnSteer
                | RuntimeMethod::SessionPromptSubmit
                | RuntimeMethod::SessionQuestionContinue
        ))
}
