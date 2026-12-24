use super::invocation::decode_arguments;
use super::{ControlToolInvocation, ControlToolResult, ControlToolRuntime, ToolError, ToolResult};
use crate::session::goals::{GoalControl, GoalTermination};
use forge_tools::goals::{BLOCKED, Blockage, COMPLETE, GoalSummary, STATUS};

pub(crate) use forge_tools::goals::is_tool;

/// Handle goal status and record requests to finish the goal at exchange close.
pub(super) fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let (termination, message, empty, reply) = match invocation.request.name() {
        COMPLETE => {
            let GoalSummary { summary } = decode_arguments(&invocation)?;
            (
                GoalTermination::Complete,
                summary,
                "goal control requires a nonempty summary",
                "Completion requested. Finish this turn so Harness can resolve the request at exchange close.",
            )
        }
        BLOCKED => {
            let Blockage { reason } = decode_arguments(&invocation)?;
            (
                GoalTermination::Blocked,
                reason,
                "goal control requires a nonempty reason",
                "Blocking requested. Finish this turn so Harness can resolve the request at exchange close.",
            )
        }
        STATUS => return Ok(ControlToolResult::goal_status()),
        name => crate::session::tools::error::bail!("unknown goals tool: {name}"),
    };
    let permit = invocation.task_permit.ok_or_else(|| {
        ToolError::Rejected("goal control requires an admitted task".into())
    })?;
    crate::session::tools::error::ensure!(!message.trim().is_empty(), "{empty}");
    let call_id = invocation.call_id.as_ref().map_or("legacy", |id| id.as_str());
    let control = GoalControl {
        request_id: format!("goal:{}:{call_id}", permit.revision().as_str()),
        permit,
        termination,
        message,
        refusal: None,
    };
    runtime.terminal = true;
    Ok(ControlToolResult::goal_termination(reply, control))
}
