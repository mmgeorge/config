//! Queue manual compaction in the session and return its recorded result.

use {
  super::*,
  forge_protocol::Message,
  crate::session::command::{
    Command, CommandId, CommandRequest, ContextCompactionRequest, ExecuteCommandError,
  },
};

#[derive(serde::Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
pub(super) enum Receipt {
  Compact {
    #[serde(flatten)]
    result: CompactionReply,
  },
}

#[derive(serde::Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(super) enum CompactionReply {
  Completed {
    #[serde(flatten)]
    result: crate::session::command::CommandResult,
  },
  OutcomeUnknown {
    id: CommandId,
    error: String,
    error_code: &'static str,
  },
}

/// Decode only caller intent and idempotency metadata; lifecycle flags are
/// rejected.
pub(super) fn decode_command(request: &Request) -> Result<CommandRequest> {
  #[derive(Default, serde::Deserialize)]
  #[serde(deny_unknown_fields)]
  struct Selection {
    operation_id: Option<String>,
  }
  let Selection { operation_id } = request
    .decode_params::<Option<Selection>>()?
    .unwrap_or_default();
  Ok(CommandRequest {
    id: CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?,
    command: Command::CompactContext(ContextCompactionRequest::default()),
  })
}

/// Resolve after confirmed compaction and required replacement dispatch,
/// independently of the answer.
pub(super) async fn apply(
  handle: &SessionHandle,
  message: Message<CommandRequest, Receipt>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let (command, reply) = message.into_parts();
  let id = command.id.clone();
  let outcome = handle.execute_command(command, reply.sender(), turn).await;
  let response = match outcome {
    Ok(result) => CompactionReply::Completed { result },
    Err(
      error @ (ExecuteCommandError::OutcomeUncommitted
      | ExecuteCommandError::OutcomeUncommittedWithCause(_)
      | ExecuteCommandError::ReplyLost),
    ) => CompactionReply::OutcomeUnknown { id, error: error.to_string(), error_code: error.code() },
    Err(error) => {
      reply.fail_control(error.code(), error.to_string()).await?;
      return Ok(());
    },
  };
  reply.send_control(Receipt::Compact { result: response }).await?;
  Ok(())
}
