use super::invocation::decode_arguments;
use super::{ToolInvocation, ToolOutput, ToolRuntime, ToolError, ToolResult};
use crate::session::goals::{GoalRequest, GoalTermination};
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
    let permit = invocation.task_permit.ok_or_else(|| {
        ToolError::Rejected("goal tool requires an admitted task".into())
    })?;
    crate::session::tools::error::ensure!(!message.trim().is_empty(), "{empty}");
    let call_id = invocation.call_id.as_ref().map_or("legacy", |id| id.as_str());
    let goal_request = GoalRequest {
        request_id: format!("goal:{}:{call_id}", permit.revision().as_str()),
        permit,
        termination,
        message,
        refusal: None,
    };
    runtime.terminal = true;
    Ok(ToolOutput::goal_termination(reply, goal_request))
}
