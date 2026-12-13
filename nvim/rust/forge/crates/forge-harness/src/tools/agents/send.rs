use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "agent_send";

/// Describe the agent_send tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Supply information to a child by stable ID, canonical path, or child name. Does not start an idle \
                child. Native steering is used only when supported, otherwise information remains in its durable \
                inbox. The delivery field records admission. The outcome reports whether the provider accepted \
                it (steered), it stayed pending, or acceptance is unconfirmed. Acceptance does not prove action.",
        input_schema: strict_object_input_schema(
            vec![("target", string_schema()), ("message", string_schema())],
            &["target", "message"],
        ),
    }
}

/// Execute agents_send within the current turn authority.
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
