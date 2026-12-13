use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;

pub(super) const NAME: &str = "check_run";

/// Describe the check_run tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Start one saved check with one operation and one selector. Checks cannot start while delegated \
                agents are active. Active checks hold new launches. Discover supported \
                combinations with check_definition_list. Before using select:{type:\"filter\",filter:\"...\"}, \
                consult check_definition_list or check_definition_details for this check's filter description. \
                What a filter matches varies by check. Never assume it matches names, paths, or regex. \
                Use select:{type:\"case\",ids:[...]} for one or more exact IDs when advertised. For example, \
                {check:\"rust-format\",operation:\"check\",select:{type:\"file\",path:\"src/lib.rs\"}}. \
                Paths are repository-relative. Forge rejects unsupported scopes without widening. \
                Returns run_id after queue acceptance. Harness delivers check_result after collection.",
        input_schema: serde_json::to_value(schemars::schema_for!(
            crate::checks::explicit::Invocation
        ))
        .expect("check run schema is serializable"),
    }
}

/// Execute checks_run within the current turn authority.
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
    let identity = invocation
        .call_id
        .context("check_run requires authenticated tool-call identity")?;
    let message = scope
        .invoke_with_identity(NAME, invocation.arguments, identity)
        .await?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
