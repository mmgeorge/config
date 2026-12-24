//! Queue manual compaction in the session and return its recorded result.

use super::*;
use crate::session::command::{
    Command, CommandId, CommandRequest, ContextCompactionRequest, ExecuteCommandError,
};

#[derive(serde::Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
enum Receipt {
    Compact {
        #[serde(flatten)]
        result: CompactionReply,
    },
}

#[derive(serde::Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum CompactionReply {
    Completed {
        #[serde(flatten)]
        result: crate::session::command::CommandResult,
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
    })
}

/// Resolve after confirmed compaction and required replacement dispatch, independently of the answer.
pub(super) async fn apply(
    handle: &SessionHandle,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    let command = decode_command(request)?;
    let id = command.id.clone();
    let outcome = handle.execute_command(command, messages).await;
    let response = match outcome {
        Ok(result) => Response::success(
            request.id,
            Receipt::Compact {
                result: CompactionReply::Completed { result },
            },
        )?,
        Err(ExecuteCommandError::Failed(error)) if request.method == "session.active.compact" => {
            Response::failure(request.id, error.code(), error.to_string())
        }
        Err(ExecuteCommandError::Failed(error)) => Response::success(
            request.id,
            Receipt::Compact {
                result: CompactionReply::Failed {
                    id,
                    error: error.to_string(),
                    error_code: error.code(),
                },
            },
        )?,
        Err(
            error @ (ExecuteCommandError::OutcomeUncommitted
            | ExecuteCommandError::OutcomeUncommittedWithCause(_)
            | ExecuteCommandError::ReplyLost),
        ) => Response::success(
            request.id,
            Receipt::Compact {
                result: CompactionReply::OutcomeUnknown {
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
