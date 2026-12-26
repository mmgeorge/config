//! Text that describes approvals and child interactions, shared by saved notices and the transcript.

use crate::agent::ChildSummary;
use crate::approval::{
    ApprovalCancellationReason, ApprovalDecisionSource, PermissionApprovalEvent, PermissionDecision,
};
use crate::error::Result;
use crate::turn::ToolExecution;
use crate::{Exchange, ThoughtCall};

/// Name a timed-out approval in the transcript beside the tool that asked for it.
pub const APPROVAL_TIMEOUT_HEADING: &str = "◇ An approval timed out";

/// The closing lines of every expired-approval notice, distinguishing expiry from a user rejection.
pub const TIMEOUT_OUTCOME: &str =
    "Automatically rejected when the timeout expired.\nNo user decision was recorded.";

/// Describe the request and the action that Harness refused on timeout.
pub fn approval_timeout_body(exchange: &Exchange, call: &ThoughtCall<'_>) -> Result<String> {
    let action = exchange
        .tool_execution(call.turn.id(), &call.tool.id)
        .map(execution_display)
        .transpose()?
        .unwrap_or_default();
    Ok(format!(
        "Request\n  {}\n\nAction{action}\n\n{}",
        call.tool.title, TIMEOUT_OUTCOME
    ))
}

/// Format a Harness decision beside its original tool.
pub fn approval_line(event: &PermissionApprovalEvent) -> Option<String> {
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

/// Name who ended a pending approval without a permission decision.
fn cancellation_line(reason: &ApprovalCancellationReason) -> &'static str {
    match reason {
        ApprovalCancellationReason::UserCancelled => "Cancelled by you; the turn stopped.",
        ApprovalCancellationReason::TurnInterrupted => {
            "Approval cancelled because the turn was interrupted."
        }
        ApprovalCancellationReason::RequesterGone => {
            "Approval cancelled because the provider withdrew the request."
        }
        ApprovalCancellationReason::PersistenceFailed(_) => {
            "Approval cancelled because Harness could not save the decision."
        }
    }
}

/// Format the tool call an expired approval gated: its tool name, arguments, and input.
pub fn execution_display(execution: &ToolExecution) -> Result<String> {
    let mut display = format!(
        "\n  {}\n    {}",
        execution.descriptor.name,
        serde_json::to_string_pretty(execution.descriptor.arguments.value())?
            .replace('\n', "\n    ")
    );
    if !execution.input.is_empty() {
        display.push_str(&format!(
            "\n    {}",
            execution.input.as_ref().replace('\n', "\n    ")
        ));
    }
    Ok(display)
}

/// Format an interaction notice with the child's resolved metadata.
pub fn interaction_heading(child: &ChildSummary) -> String {
    let label = metadata_label(Some(&child.name), distinct_profile(child));
    format!("Interacted with {label}")
}

/// Get the child profile unless it repeats the child name.
pub fn distinct_profile(child: &ChildSummary) -> Option<&str> {
    child
        .profile
        .as_deref()
        .filter(|profile| *profile != child.name)
}

/// Join the reported profile and model settings without empty separators.
pub fn metadata_label(profile: Option<&str>, model: Option<&str>) -> String {
    match (profile, model) {
        (Some(profile), Some(model)) => format!("{profile} · {model}"),
        (profile, model) => profile.or(model).unwrap_or_default().to_owned(),
    }
}
