use crate::exchange::{Exchange, ThoughtCall};
use crate::provider::{
    ApprovalCancellationReason, ApprovalDecisionSource, ApprovalScope, PermissionApprovalEvent,
    PermissionDecision,
};

/// Name a timed-out approval in the transcript beside the tool that asked for it.
pub(crate) const APPROVAL_TIMEOUT_HEADING: &str = "◇ An approval timed out";

/// Describe the request and the action that Harness refused on timeout.
pub(crate) fn approval_timeout_body(
    exchange: &Exchange,
    call: &ThoughtCall<'_>,
) -> anyhow::Result<String> {
    let action = execution(exchange, call)
        .map(crate::provider::approval_timeout::execution_display)
        .transpose()?
        .unwrap_or_default();
    Ok(format!(
        "Request\n  {}\n\nAction{action}\n\n{}",
        call.tool.title,
        crate::provider::approval_timeout::TIMEOUT_OUTCOME
    ))
}

/// Report whether this call's item is the one whose tool deadline stopped the exchange.
pub(crate) fn timed_out<'exchange>(
    exchange: &'exchange Exchange,
    call: &ThoughtCall<'_>,
) -> Option<&'exchange crate::provider::tool_timeout::ToolTimeoutRecord> {
    exchange.tool_timeout.iter().find(|record| {
        record.thread_id == call.turn.provider().thread_id
            && record.turn_id == call.turn.provider().turn_id
            && record.item_id.as_str() == call.tool.id
    })
}

/// Choose a row's marker state: a call its tool deadline stopped has failed, whatever the
/// provider still reports.
///
/// Claude Code keeps reporting the stopped call as running until its turn ends, and the timer
/// refresh redrew the row from that state, so the row lost its failure marker beside
/// `Failed: timed out`. Every heading of a timed-out call takes this state.
pub(super) fn heading_state(
    exchange: &Exchange,
    turn: &crate::turn::Turn,
    tool: &crate::turn::ToolCall,
) -> crate::turn::ToolState {
    let stopped = exchange.tool_timeout.iter().any(|record| {
        record.thread_id == turn.provider().thread_id
            && record.turn_id == turn.provider().turn_id
            && record.item_id.as_str() == tool.id
    });
    if stopped {
        crate::turn::ToolState::Failed
    } else {
        tool.state()
    }
}

/// State that a tool deadline stopped the exchange, naming the call as its row does.
///
/// The record keeps the provider's raw title, which for Codex is the whole shell invocation;
/// the notice resolves the recorded call and names it through the row's own display rule.
pub(super) fn timeout_notice(
    exchange: &Exchange,
    record: &crate::provider::tool_timeout::ToolTimeoutRecord,
) -> String {
    let call = exchange
        .tools()
        .find(|(turn, call)| {
            turn.provider().thread_id == record.thread_id
                && turn.provider().turn_id == record.turn_id
                && call.id == record.item_id.as_str()
        })
        .map(|(_, call)| call);
    timeout_notice_for(call, record)
}

/// Render a timeout notice using the original tool's display title when present.
pub(crate) fn timeout_notice_for(
    call: Option<&crate::turn::ToolCall>,
    record: &crate::provider::tool_timeout::ToolTimeoutRecord,
) -> String {
    let title = call.map_or_else(
        || record.title.clone(),
        |call| {
            super::transcript::tool_display_title(
                &call.kind,
                &call.title,
                call.command_shell.as_deref(),
            )
        },
    );
    format!(
        "Stopped: `{title}` exceeded its {} tool timeout.",
        record.timeout_label()
    )
}

/// Explain how a call ended when it did not succeed, preferring what the host itself decided.
///
/// Harness knows why it stopped or refused a call: an elapsed tool deadline, its own approval
/// decision, or an approval it cancelled. Only when the host decided nothing does the line fall
/// back to the provider's terminal diagnostic, so a provider's generic denial never hides the
/// host's reason.
pub(crate) fn outcome_line(exchange: &Exchange, call: &ThoughtCall<'_>) -> Option<String> {
    if let Some(record) = timed_out(exchange, call) {
        return Some(timeout_line(record));
    }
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
    match execution(exchange, call).and_then(|execution| execution.outcome.as_ref()) {
        Some(outcome) => native_outcome_line(outcome),
        None => matches!(
            call.tool.state(),
            crate::turn::ToolState::Cancelled | crate::turn::ToolState::Interrupted
        )
        .then(|| "Interrupted before it finished.".into()),
    }
}

/// Render the provider's terminal diagnostic for a tool without a host decision.
pub(crate) fn native_outcome_line(outcome: &crate::provider::ToolOutcome) -> Option<String> {
    use crate::provider::ToolOutcome;

    match outcome {
        ToolOutcome::Denied { reason } => Some(format!("Denied: {}", reason.as_str())),
        ToolOutcome::Failed { diagnostic } => {
            Some(format!("Failed: {}", diagnostic.message.as_str()))
        }
        ToolOutcome::Cancelled | ToolOutcome::Interrupted => {
            Some("Interrupted before it finished.".into())
        }
        ToolOutcome::Succeeded => None,
    }
}

/// Describe how the watchdog ended the tool in the expanded row.
pub(crate) fn timeout_line(record: &crate::provider::tool_timeout::ToolTimeoutRecord) -> String {
    format!(
        "Failed: timed out after {}; execution stopped.",
        record.timeout_label()
    )
}

/// Match an approval by native item within the invocation that requested it.
pub(crate) fn matches_item(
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

/// Format a Harness decision beside its original tool.
pub(crate) fn approval_line(event: &PermissionApprovalEvent) -> Option<String> {
    match event {
        PermissionApprovalEvent::Resolved(resolution) => {
            resolution
                .targets
                .iter()
                .find_map(|target| match &target.decision {
                    PermissionDecision::Deny { reason, .. } => {
                        let label = match target.source {
                            ApprovalDecisionSource::User => "Rejected by user",
                            ApprovalDecisionSource::SavedPolicy => "Denied by Harness policy",
                            ApprovalDecisionSource::ApprovalMode => "Denied by approval mode",
                            ApprovalDecisionSource::Timeout => "Approval timed out",
                        };
                        Some(format!("{label}: {}", reason.as_str()))
                    }
                    PermissionDecision::TimedOut => {
                        Some("Approval timed out; automatically rejected.".into())
                    }
                    PermissionDecision::Allow { .. } => None,
                })
        }
        PermissionApprovalEvent::Cancelled(cancellation) => {
            Some(cancellation_line(&cancellation.reason).into())
        }
        PermissionApprovalEvent::Requested(_) => None,
    }
}

/// Find the provider-reported execution of `call` in its own turn.
pub(super) fn execution<'exchange>(
    exchange: &'exchange Exchange,
    call: &ThoughtCall<'_>,
) -> Option<&'exchange crate::turn::ToolExecution> {
    exchange.tool_execution(call.turn.id(), &call.tool.id)
}

/// Name who ended a pending approval without a permission decision.
fn cancellation_line(reason: &ApprovalCancellationReason) -> &'static str {
    match reason {
        ApprovalCancellationReason::UserCancelled => "Cancelled by you; the turn stopped.",
        ApprovalCancellationReason::TurnInterrupted => {
            "Approval cancelled because the turn was interrupted."
        }
        ApprovalCancellationReason::ThreadClosed => {
            "Approval cancelled because the session closed."
        }
        ApprovalCancellationReason::RequesterGone => {
            "Approval cancelled because the provider withdrew the request."
        }
        ApprovalCancellationReason::PersistenceFailed(_) => {
            "Approval cancelled because Harness could not save the decision."
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A timed-out call is a failed row, and its stop notice names the command as the row does,
    /// not by the provider's shell wrapper.
    ///
    /// Codex reports a command as its full shell invocation, so the notice read
    /// `"C:\…\pwsh.exe" -Command 'nu -c "sleep 45sec"'` beside a row that showed `sleep 45sec`.
    #[test]
    fn timed_out_call_is_failed_and_named_as_its_row_shows_it() -> anyhow::Result<()> {
        use forge_provider_api::ItemStart;
        let wrapper = r#""C:\Users\user\AppData\Local\Microsoft\WindowsApps\pwsh.exe" -Command 'nu -c "sleep 45sec"'"#;
        let mut exchange: Exchange = serde_json::from_value(serde_json::json!({
            "id":"held", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt":"Run the held command", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "shell".into(),
            title: wrapper.into(),
            arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
        });
        crate::turn::test_support::tool(&mut exchange, &address, "held", start, Vec::new(), 1)?;
        let record = crate::provider::tool_timeout::ToolTimeoutRecord {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: forge_provider_api::ItemId::new("held")?,
            title: wrapper.into(),
            timeout_ms: 15_000,
            observed_at_ms: 0,
        };
        let (turn, call) = exchange
            .tools()
            .next()
            .ok_or_else(|| anyhow::anyhow!("fixture has no tool"))?;
        assert_eq!(
            heading_state(&exchange, turn, call),
            crate::turn::ToolState::Running,
            "a call within its deadline keeps the provider's state"
        );
        exchange.tool_timeout.push(record.clone());
        let (turn, call) = exchange
            .tools()
            .next()
            .ok_or_else(|| anyhow::anyhow!("fixture has no tool"))?;
        assert_eq!(
            heading_state(&exchange, turn, call),
            crate::turn::ToolState::Failed,
            "a call its deadline stopped is failed while the provider still reports it running"
        );
        let (_, call) = exchange
            .tools()
            .next()
            .ok_or_else(|| anyhow::anyhow!("fixture has no tool"))?;
        let row = super::super::transcript::tool_display_title(
            &call.kind,
            &call.title,
            call.command_shell.as_deref(),
        );
        assert!(!row.contains("pwsh.exe"), "{row}");
        assert_eq!(
            timeout_notice(&exchange, &record),
            format!("Stopped: `{row}` exceeded its 15s tool timeout.")
        );
        Ok(())
    }
}
