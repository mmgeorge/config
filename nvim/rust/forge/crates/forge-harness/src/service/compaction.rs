//! Route manual compaction through the session owner's durable FIFO and completion contract.

use super::*;
use crate::exchange::command::{
    Command, CommandId, CommandRequest, ContextCompactionRequest, ExecuteCommandError, InputControl,
};

#[derive(serde::Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
enum Receipt {
    Compact {
        #[serde(flatten)]
        result: Completion,
    },
}

#[derive(serde::Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum Completion {
    Completed {
        #[serde(flatten)]
        result: crate::exchange::command::CommandResult,
    },
    Failed {
        id: CommandId,
        error: String,
        error_code: &'static str,
    },
    OutcomeUnknown {
        id: CommandId,
        error: String,
        error_code: &'static str,
    },
}

/// Recognize caller compaction intent without exposing native cleanup or continuation stages.
pub(super) fn handles(request: &Request) -> bool {
    request.method == "session.active.compact"
        || request.method == "session.active.command.apply"
            && requested_action(request) == Some("compact")
}

/// Decode only caller intent and idempotency metadata; lifecycle flags are rejected.
pub(super) fn decode_command(request: &Request) -> Result<CommandRequest> {
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "snake_case")]
    enum Action {
        Compact,
    }
    #[derive(Default, serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Selection {
        operation_id: Option<String>,
        #[serde(rename = "action")]
        _action: Option<Action>,
    }
    let Selection { operation_id, .. } = request
        .decode_params::<Option<Selection>>()?
        .unwrap_or_default();
    Ok(CommandRequest {
        id: CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?,
        command: Command::CompactContext(ContextCompactionRequest::default()),
        input_control: InputControl::AtExecution,
    })
}

/// Resolve after confirmed compaction and required replacement dispatch, independently of the answer.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    let command = decode_command(request)?;
    let id = command.id.clone();
    let outcome = controller.execute_command(command, messages).await;
    let response = match outcome {
        Ok(result) => Response::success(
            request.id,
            Receipt::Compact {
                result: Completion::Completed { result },
            },
        )?,
        Err(ExecuteCommandError::Failed(error)) if request.method == "session.active.compact" => {
            Response::failure(request.id, error.code(), error.to_string())
        }
        Err(ExecuteCommandError::Failed(error)) => Response::success(
            request.id,
            Receipt::Compact {
                result: Completion::Failed {
                    id,
                    error: error.to_string(),
                    error_code: error.code(),
                },
            },
        )?,
        Err(
            error
                @ (ExecuteCommandError::OutcomeUncommitted
                | ExecuteCommandError::OutcomeUncommittedWithCause(_)
                | ExecuteCommandError::ObservationLost),
        ) => Response::success(
            request.id,
            Receipt::Compact {
                result: Completion::OutcomeUnknown {
                    id,
                    error: error.to_string(),
                    error_code: error.code(),
                },
            },
        )?,
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_control_response(response).await?;
    Ok(())
}
