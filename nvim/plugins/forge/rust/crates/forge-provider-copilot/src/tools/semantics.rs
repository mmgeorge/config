use forge_provider_api::tool::ToolSemantics;
use forge_provider_runtime::tool_display::ReadArguments;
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
pub fn normalize_invocation(
    mut invocation: NativeToolDescription,
    workspace: &str,
) -> NativeToolDescription {
    if let Some(encoded) = invocation.arguments.as_str()
        && let Ok(decoded) = serde_json::from_str(encoded)
    {
        invocation.arguments = decoded;
    }
    let arguments = &invocation.arguments;
    #[derive(Default, serde::Deserialize)]
    #[serde(default)]
    struct Command<'a> {
        #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
        cwd: Option<&'a str>,
        #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
        workdir: Option<&'a str>,
        #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
        command: Option<&'a str>,
        #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
        cmd: Option<&'a str>,
        #[serde(
            rename = "commandLine",
            borrow,
            deserialize_with = "crate::transport::wire::optional"
        )]
        command_line: Option<&'a str>,
        #[serde(
            rename = "CommandLine",
            borrow,
            deserialize_with = "crate::transport::wire::optional"
        )]
        legacy_command_line: Option<&'a str>,
        #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
        shell: Option<&'a str>,
    }
    let input: Command = crate::transport::wire::fields(arguments);
    let directory = input.cwd.or(input.workdir).map(str::to_owned);
    let name = invocation
        .name
        .split('(')
        .next()
        .unwrap_or(&invocation.name)
        .trim()
        .rsplit('.')
        .next()
        .unwrap_or(&invocation.name)
        .to_ascii_lowercase();
    let command = input
        .command
        .or(input.cmd)
        .or(input.command_line)
        .or(input.legacy_command_line)
        .map(str::to_owned)
        .or_else(|| (invocation.kind == NativeToolKind::Command).then(|| invocation.title.clone()));
    if let Some(text) = command.filter(|_| {
        invocation.kind == NativeToolKind::Command
            || matches!(
                name.as_str(),
                "bash" | "powershell" | "shell" | "exec_command" | "run_shell_command"
            )
    }) {
        let shell = input
            .shell
            .map(str::to_owned)
            .or_else(|| match name.as_str() {
                "bash" | "powershell" => Some(name.clone()),
                _ => None,
            });
        invocation.kind = NativeToolKind::Command;
        invocation.title = text.clone();
        invocation.semantics = ToolSemantics::Command {
            text,
            shell,
            directory,
        };
    } else if let Some((title, semantics)) = forge_provider_runtime::tool_display::read_tool(
        &name,
        ReadArguments::decode(arguments),
        directory,
        workspace,
    ) {
        if let Some(title) = title {
            invocation.title = title;
        }
        invocation.semantics = semantics;
    }
    invocation
}
