//! Build provider input from a queued draft or a saved prompt.

use crate::{
    attachment::resolve_selections,
    history::pending_messages::PendingMessage,
    session::{
        error::OperationError,
        provider::{ProviderInput, ProviderRequest},
    },
};

use super::super::{InputKind, InputMessage};

/// Reuse the saved provider input when retrying a prompt.
pub(super) fn provider_input(
    message: &InputMessage,
    pending: Option<&PendingMessage>,
    workspace: &std::path::Path,
) -> Result<ProviderInput, OperationError> {
    if let Some(pending) = pending {
        return Ok(pending.input.clone());
    }
    let input = match &message.kind {
        InputKind::Question {
            reply,
            additional_replies,
            ..
        } => ProviderInput::question_replies(reply, additional_replies),
        InputKind::Compact => unreachable!("compaction has no prompt attachments"),
        InputKind::Clarification { .. }
        | InputKind::User
        | InputKind::CheckResult { .. }
        | InputKind::GoalChanged { .. }
        | InputKind::TaskEntry { .. }
        | InputKind::TaskFollowUp { .. } => ProviderInput::from_message(message),
    };
    let attachments = resolve_selections(workspace, &message.attachments)
        .map_err(|error| error.context(crate::session::command::CommandError::AttachmentUnavailable))
        .map_err(OperationError::Validation)?;
    Ok(input.with_attachments(attachments))
}

/// Keep user steering tied to the original prompt saved for recall.
pub(super) fn validate_steering_prompt(
    message: &InputMessage,
    request: &ProviderRequest,
) -> Result<(), OperationError> {
    if matches!(message.kind, InputKind::User)
        && matches!(
            request.input.turn().kind(),
            forge_provider_api::forge::TurnKind::UserMessage { .. }
                | forge_provider_api::forge::TurnKind::PlanDiscussion { .. }
        )
        && request.input.prompt_id().is_none()
    {
        return Err(OperationError::Domain(
            crate::error::HarnessError::Rejected(
                "user steering requires the original prompt before sending".to_owned(),
            ),
        ));
    }
    Ok(())
}
