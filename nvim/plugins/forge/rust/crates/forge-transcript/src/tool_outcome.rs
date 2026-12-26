use forge_exchange::approval::{ApprovalScope, PermissionApprovalEvent};
use forge_exchange::notice_text::approval_line;
use forge_exchange::{Exchange, ThoughtCall, turn::native_outcome_line};

/// Explain how a call ended when it did not succeed, preferring what the host itself decided.
///
/// Harness knows why it refused a call or cancelled its approval. Only when the host decided nothing
/// does the line fall back to the provider's terminal diagnostic, so a provider's generic denial never
/// hides the host's reason.
pub(crate) fn outcome_line(exchange: &Exchange, call: &ThoughtCall<'_>) -> Option<String> {
    if let Some(line) = exchange
        .approval_resolution
        .iter()
        .filter(|event| {
            matches_item(
                event,
                &call.turn.provider().thread_id,
                call.turn.provider().turn_id.as_str(),
                &call.tool.id,
            )
        })
        .find_map(approval_line)
    {
        return Some(line);
    }
    if let Some(diagnostic) = call.tool.saved_diagnostic() {
        return Some(diagnostic.to_owned());
    }
    match exchange
        .tool_execution(call.turn.id(), &call.tool.id)
        .and_then(|execution| execution.outcome.as_ref())
    {
        Some(outcome) => native_outcome_line(outcome),
        None => matches!(
            call.tool.state(),
            forge_exchange::turn::ToolState::Cancelled
                | forge_exchange::turn::ToolState::Interrupted
        )
        .then(|| "Interrupted before it finished.".into()),
    }
}

/// Match an approval by native item within the invocation that requested it.
fn matches_item(
    event: &PermissionApprovalEvent,
    thread: &forge_provider_api::ThreadId,
    turn: &str,
    item: &str,
) -> bool {
    let scope = match event {
        PermissionApprovalEvent::Resolved(resolution) => &resolution.scope,
        PermissionApprovalEvent::Cancelled(cancellation) => &cancellation.scope,
        PermissionApprovalEvent::Requested(_) => return false,
    };
    matches!(scope, ApprovalScope::Item { thread_id, turn_id, item_id }
        if thread_id == thread && turn_id.as_str() == turn && item_id.as_str() == item)
}
