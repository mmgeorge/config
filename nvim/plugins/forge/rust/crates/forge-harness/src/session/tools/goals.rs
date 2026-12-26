use super::invocation::decode_arguments;
use super::{ToolError, ToolInvocation, ToolOutput, ToolResult, ToolRuntime};
use crate::task::{GoalRequest, GoalTermination};
use forge_tools::goals::{BLOCKED, Blockage, COMPLETE, GoalSummary, STATUS};

pub(crate) use forge_tools::goals::is_tool;

/// Handle goal status and record requests to finish the goal at exchange close.
pub(super) fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let (termination, message, empty, reply) = match invocation.request.name() {
        COMPLETE => {
            let GoalSummary { summary } = decode_arguments(&invocation)?;
            (
                GoalTermination::Complete,
                summary,
                "goal tool requires a nonempty summary",
                "Completion requested. Finish this turn so Harness can resolve the request at exchange close.",
            )
        }
        BLOCKED => {
            let Blockage { reason } = decode_arguments(&invocation)?;
            (
                GoalTermination::Blocked,
                reason,
                "goal tool requires a nonempty reason",
                "Blocking requested. Finish this turn so Harness can resolve the request at exchange close.",
            )
        }
        STATUS => return Ok(ToolOutput::goal_status()),
        name => crate::session::tools::error::bail!("unknown goals tool: {name}"),
    };
    let permit = invocation
        .task_permit
        .ok_or_else(|| ToolError::Rejected("goal tool requires an admitted task".into()))?;
    crate::session::tools::error::ensure!(!message.trim().is_empty(), "{empty}");
    let goal_request = GoalRequest {
        permit,
        termination,
        message,
    };
    runtime.terminal = true;
    Ok(ToolOutput::goal_termination(reply, goal_request))
}
