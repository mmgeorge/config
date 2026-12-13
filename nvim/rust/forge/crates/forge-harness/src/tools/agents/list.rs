use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "agent_list";

/// Describe the agent_list tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "List Main and Harness-owned children with execution selections, lifecycle, and latest assignment \
                outcome. Optional path_prefix filters canonical child paths within this root. \
                For a managed child, use agent.id as target in agent tools. To inspect the child's saved \
                timeline when Session history is enabled, pass agent.id as session_id to \
                harness_session_exchange_list, then pass that same session_id and the selected exchange_id \
                to harness_session_exchange. The child's agent.session_id identifies the root session.",
        input_schema: strict_object_input_schema(vec![("path_prefix", string_schema())], &[]),
    }
}

/// Execute agents_list within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .agent
        .as_ref()
        .context("agent tools require an authenticated active root turn")?;
    let message = scope.invoke(NAME, invocation.arguments).await?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
