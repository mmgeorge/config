use forge_provider_api::tool::ToolSemantics;
use forge_provider_runtime::tool_display::{
    ReadArguments, command_tool, read_tool, tool_name, working_directory,
};
use serde_json::Value;

/// Classify native parser input before choosing its canonical item start.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum NativeToolKind {
    Command,
    FileChange,
    ToolCall,
}

/// Retain native argument normalization privately inside the Copilot parser.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct NativeToolDescription {
    pub(crate) name: String,
    pub(crate) title: String,
    pub(crate) semantics: ToolSemantics,
    pub(crate) arguments: Value,
    pub(crate) kind: NativeToolKind,
}

/// Decode this integration's argument encodings before publishing operation semantics.
///
/// Titles reads by their path relative to `workspace`, the binding's workspace.
pub(crate) fn normalize_invocation(
    mut invocation: NativeToolDescription,
    workspace: &str,
) -> NativeToolDescription {
    if let Some(encoded) = invocation.arguments.as_str()
        && let Ok(decoded) = serde_json::from_str(encoded)
    {
        invocation.arguments = decoded;
    }
    let arguments = &invocation.arguments;
    let name = tool_name(&invocation.name);
    let command_title =
        (invocation.kind == NativeToolKind::Command).then_some(invocation.title.as_str());
    if let Some(semantics) = command_tool(&name, arguments, command_title) {
        if let ToolSemantics::Command { text, .. } = &semantics {
            invocation.title.clone_from(text);
        }
        invocation.kind = NativeToolKind::Command;
        invocation.semantics = semantics;
    } else if let Some((title, semantics)) = read_tool(
        &name,
        ReadArguments::decode(arguments),
        working_directory(arguments),
        workspace,
    ) {
        if let Some(title) = title {
            invocation.title = title;
        }
        invocation.semantics = semantics;
    }
    invocation
}
