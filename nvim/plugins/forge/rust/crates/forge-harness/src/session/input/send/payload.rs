//! Build provider input from the queue or the pending inbox.

use crate::{
    attachment::InputAttachment,
    history::pending_messages::PendingMessage,
    session::{
        failure::OperationError,
        provider::{ProviderInput, ProviderRequest},
    },
};

use super::super::{InputKind, InputMessage};

/// Keep the pending inbox's original provider payload when one exists.
pub(super) fn provider_input(
    message: &InputMessage,
    pending: Option<&PendingMessage>,
    attachments: Vec<InputAttachment>,
) -> Result<(ProviderInput, Vec<InputAttachment>), OperationError> {
    if let Some(pending) = pending {
        let input = pending.input.clone();
        let attachments = input.attachments().to_vec();
        return Ok((input, attachments));
    }
    let input = match &message.kind {
        InputKind::ChildResults { .. } => return Err(OperationError::ProviderUnavailable),
        InputKind::Question { reply, additional_replies, .. } => {
            ProviderInput::question_replies(reply, additional_replies)
        }
        InputKind::Compact => unreachable!("compaction has no prompt attachments"),
        InputKind::Clarification { .. }
        | InputKind::User
        | InputKind::CheckResult { .. }
        | InputKind::QuestionContinuation { .. }
        | InputKind::ExplicitQuestionContinuation { .. }
        | InputKind::TaskNotice { .. }
        | InputKind::TaskEntry { .. }
        | InputKind::TaskContinuation { .. } => ProviderInput::from_message(message),
    };
    Ok((input.with_attachments(attachments.clone()), attachments))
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
        return Err(OperationError::Domain(crate::error::HarnessError::Rejected(
            "user steering requires its original authored prompt before dispatch".to_owned(),
        )));
    }
    Ok(())
}
