//! Normalize ACP tool calls and resolve native permission requests.

pub(crate) mod permission;

use crate::events as wire;
use forge_provider_api::tool::ToolSemantics;
use forge_provider_api::{InspectableArguments, ToolDescriptor};
use forge_provider_runtime::tool_display::ReadArguments;
use forge_shell::shell::CommandShell;
use serde::Deserialize;
use serde_json::Value;
use std::borrow::Cow;

/// Reject malformed command and shell aliases in an ACP tool snapshot.
#[derive(Debug, thiserror::Error)]
pub(crate) enum CommandArgumentsError {
    #[error("{0}")]
    Invalid(&'static str),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
}

/// Classify native ACP descriptor evidence before the immutable ItemStart is admitted.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ToolKind {
    Command,
    FileChange,
    ToolCall,
}

/// Decode provider-encoded arguments for operations while retaining the wire value for inspection.
pub(super) fn decode_arguments(raw: &Value) -> Cow<'_, Value> {
    if let Some(encoded) = raw.as_str()
        && let Ok(decoded) = serde_json::from_str(encoded)
    {
        return Cow::Owned(decoded);
    }
    Cow::Borrowed(raw)
}

/// Recognize provider command names used for display and permission normalization.
pub(super) fn is_command_name(name: &str) -> bool {
    matches!(
        tool_name(name).as_str(),
        "bash"
            | "powershell"
            | "pwsh"
            | "shell"
            | "exec_command"
            | "run_command"
            | "run_shell_command"
    )
}

#[derive(Deserialize, Default)]
#[serde(default)]
struct Command<'a> {
    #[serde(deserialize_with = "supplied_string")]
    command: Option<&'a str>,
    #[serde(rename = "cmd", deserialize_with = "supplied_string")]
    short: Option<&'a str>,
    #[serde(rename = "commandLine", deserialize_with = "supplied_string")]
    command_line: Option<&'a str>,
    #[serde(rename = "CommandLine", deserialize_with = "supplied_string")]
    native_command_line: Option<&'a str>,
}

#[derive(Deserialize, Default)]
struct Shell<'a> {
    #[serde(default, deserialize_with = "supplied_string")]
    shell: Option<&'a str>,
}

#[derive(Deserialize, Default)]
struct Directory<'a> {
    cwd: Option<&'a str>,
    workdir: Option<&'a str>,
}

/// Reject explicit null and non-string command fields. Absent fields use the default.
fn supplied_string<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<&'de str>, D::Error> {
    <&str>::deserialize(input).map(Some)
}

/// Resolve one command and its shell from mutually consistent native argument aliases.
pub(super) fn command_arguments<'input>(
    arguments: &'input Value,
    name: &str,
) -> Result<Option<(&'input str, Option<CommandShell>)>, CommandArgumentsError> {
    if !arguments.is_object() {
        return Ok(None);
    }
    let fields = Command::deserialize(arguments)?;
    let mut command = None;
    for text in [
        fields.command,
        fields.short,
        fields.command_line,
        fields.native_command_line,
    ]
    .into_iter()
    .flatten()
    {
        if text.trim().is_empty() {
            return Err(CommandArgumentsError::Invalid(
                "ACP command argument must be a nonempty string",
            ));
        }
        if !command.is_none_or(|previous| text == previous) {
            return Err(CommandArgumentsError::Invalid(
                "ACP command argument aliases disagree",
            ));
        }
        command = Some(text);
    }
    let Some(command) = command else {
        return Ok(None);
    };
    let named_shell = match tool_name(name).as_str() {
        "bash" => Some(CommandShell::Bash),
        "powershell" | "pwsh" => Some(CommandShell::PowerShell),
        _ => None,
    };
    let explicit_shell = Shell::deserialize(arguments)?
        .shell
        .map(|shell| {
            if shell.trim().is_empty() {
                return Err(CommandArgumentsError::Invalid(
                    "ACP shell argument must be a nonempty string",
                ));
            }
            Ok(CommandShell::from_executable(shell))
        })
        .transpose()?;
    if !(explicit_shell.is_none() || named_shell.is_none() || explicit_shell == named_shell) {
        return Err(CommandArgumentsError::Invalid(
            "ACP command name and shell argument disagree",
        ));
    }
    Ok(Some((command, explicit_shell.or(named_shell))))
}

/// Derive the initial item category and current descriptor from a merged ACP snapshot.
pub(super) fn normalize_descriptor(
    snapshot: &wire::Tool,
    workspace: &str,
) -> (ToolKind, ToolDescriptor) {
    let native_kind = snapshot.kind.as_deref();
    let title = snapshot.title.as_deref().unwrap_or("Tool");
    let name = snapshot.name.as_deref().unwrap_or(title);
    let raw_arguments = &snapshot.raw_input;
    let arguments = decode_arguments(raw_arguments);
    let directory = Directory::deserialize(arguments.as_ref()).unwrap_or_default();
    let directory = directory.cwd.or(directory.workdir).map(str::to_owned);
    let mut descriptor = ToolDescriptor {
        name: name.into(),
        title: title.into(),
        semantics: ToolSemantics::Other,
        arguments: InspectableArguments::new(raw_arguments.clone()),
    };
    let command = if native_kind == Some("execute")
        || matches!(native_kind, Some("other") | None) && is_command_name(name)
    {
        command_arguments(&arguments, name).ok().flatten()
    } else {
        None
    };
    if let Some((text, shell)) = command {
        descriptor.title = text.to_owned();
        descriptor.semantics = ToolSemantics::Command {
            text: text.to_owned(),
            shell: shell.map(|shell| {
                match shell {
                    CommandShell::PowerShell => "powershell",
                    CommandShell::Bash => "bash",
                    CommandShell::Zsh => "zsh",
                    CommandShell::Nushell => "nushell",
                    CommandShell::Unknown => "unknown",
                }
                .to_owned()
            }),
            directory,
        };
        return (ToolKind::Command, descriptor);
    }

    let kind = match native_kind {
        Some("edit" | "delete" | "move") => ToolKind::FileChange,
        Some("execute") => ToolKind::Command,
        _ => ToolKind::ToolCall,
    };
    if native_kind == Some("read")
        || matches!(native_kind, Some("other") | None)
            && forge_provider_runtime::tool_display::is_read_tool(&tool_name(name))
    {
        let locations =
            wire::display_rows(&snapshot.locations).map(|location| location.path.as_str());
        let (title, semantics) = forge_provider_runtime::tool_display::read_paths(
            ReadArguments::decode(arguments.as_ref()),
            locations,
            directory,
            workspace,
        );
        if let Some(title) = title {
            descriptor.title = title;
        }
        descriptor.semantics = semantics;
    }
    (kind, descriptor)
}

/// Normalize native names and legacy function-call titles for operation recognition.
fn tool_name(name: &str) -> String {
    let name = name.split_once('(').map_or(name, |(name, _)| name).trim();
    name.rsplit('.').next().unwrap_or(name).to_ascii_lowercase()
}
