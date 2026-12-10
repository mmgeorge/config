use crate::tools::ControlToolDefinition;
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "goal_complete";

/// Describe the goal_complete tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Complete an active Goal task only when its objective and all required work are satisfied. Not for \
                Implement tasks, which use plan_complete. This records a request for Harness to resolve when the exchange closes.",
        input_schema: strict_object_input_schema(vec![("summary", string_schema())], &["summary"]),
    }
}

/// Execute goals_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    crate::tools::error::ensure!(
        invocation.arguments["summary"]
            .as_str()
            .is_some_and(|text| !text.trim().is_empty()),
        "goal control requires a nonempty summary"
    );
    runtime.terminal = true;
    Ok(crate::tools::ControlToolResult {
        invocation: Some(invocation),
        message: "Completion requested. Finish this turn so Harness can resolve the request at exchange close.".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    #[derive(serde::Deserialize)]
    struct Input {
        summary: String,
    }
    let input = <Input as serde::Deserialize>::deserialize(invocation.arguments.as_ref())?;
    if let Some(permit) = &invocation.task_permit {
        output.goal_control = Some(crate::goal::GoalControl {
            request_id: format!(
                "goal:{}:{}",
                permit.revision().as_str(),
                invocation
                    .call_id
                    .as_ref()
                    .map(|id| id.as_str())
                    .unwrap_or("legacy")
            ),
            permit: permit.clone(),
            termination: crate::goal::GoalTermination::Complete,
            message: input.summary,
            refusal: None,
        });
    }
    Ok(())
}
