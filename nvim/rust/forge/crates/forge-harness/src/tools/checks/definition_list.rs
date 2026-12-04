use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;
use crate::tools::schema::strict_object_input_schema;

pub(super) const NAME: &str = "check_definition_list";

/// Describe the check_definition_list tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "List saved checks, their categories, and the operations and selectors each supports. \
                Does not run commands or list test cases. Use check_definition_details with a listed check name \
                for argv templates and directory, or check_run to execute an invocation.",
        input_schema: strict_object_input_schema(vec![], &[]),
    }
}

/// Execute checks_definition_list within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .checks
        .as_ref()
        .context("check tools require an authenticated root interaction")?;
    let message = scope.invoke(NAME, invocation.arguments).await?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
