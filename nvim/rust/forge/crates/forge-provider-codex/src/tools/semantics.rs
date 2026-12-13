use crate::events::decode::{CodexToolDescriptor, NativeToolKind};
use forge_provider_api::tool::{InspectableArguments, ToolDescriptor, ToolSemantics};
use forge_provider_runtime::tool_display::ReadArguments;
use serde::Deserialize;
use std::borrow::Cow;

#[derive(Deserialize, Default)]
struct ToolArguments<'a> {
    cwd: Option<&'a str>,
    workdir: Option<&'a str>,
    #[serde(borrow)]
    command: Option<CommandArgument<'a>>,
    cmd: Option<&'a str>,
    #[serde(rename = "commandLine")]
    command_line: Option<&'a str>,
    #[serde(rename = "CommandLine")]
    windows_command_line: Option<&'a str>,
    shell: Option<&'a str>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum CommandArgument<'a> {
    Script(&'a str),
    Other(serde::de::IgnoredAny),
}

/// Resolve a native descriptor against the current tool and own only a changed result.
///
/// Titles reads by their path relative to `workspace`, the binding's workspace.
pub(crate) fn normalize_descriptor(
    incoming: CodexToolDescriptor<'_>,
    kind: NativeToolKind,
    workspace: &str,
    previous: Option<&ToolDescriptor>,
) -> Option<ToolDescriptor> {
    let CodexToolDescriptor {
        name,
        mut title,
        mut arguments,
        arguments_supplied,
    } = incoming;
    if previous.is_some()
        && !arguments_supplied
        && name == "tool"
        && matches!(title.as_str(), "tool" | "command" | "file changes")
    {
        return None;
    }
    if let Some(encoded) = arguments.as_str()
        && let Ok(decoded) = serde_json::from_str(encoded)
    {
        arguments = Cow::Owned(decoded);
    }
    let fields = ToolArguments::deserialize(arguments.as_ref()).unwrap_or_default();
    let directory = fields.cwd.or(fields.workdir).map(str::to_owned);
    let semantic_name = name
        .split('(')
        .next()
        .unwrap_or(name)
        .trim()
        .rsplit('.')
        .next()
        .unwrap_or(name)
        .to_ascii_lowercase();
    let command = match fields.command {
        Some(CommandArgument::Script(script)) => Some(script),
        _ => fields
            .cmd
            .or(fields.command_line)
            .or(fields.windows_command_line),
    }
    .map(str::to_owned)
    .or_else(|| (kind == NativeToolKind::Command).then(|| title.clone()));
    let semantics = if let Some(text) = command.filter(|_| {
        kind == NativeToolKind::Command
            || matches!(
                semantic_name.as_str(),
                "bash" | "powershell" | "shell" | "exec_command" | "run_shell_command"
            )
    }) {
        let mut shell = fields
            .shell
            .map(str::to_owned)
            .or_else(|| match semantic_name.as_str() {
                "bash" | "powershell" => Some(semantic_name.clone()),
                _ => None,
            });
        let mut text = text;
        // A command item carries its argv joined with POSIX quoting, as its approval does; read it
        // the way approval does so the row shows the launched script rather than its launcher.
        if kind == NativeToolKind::Command {
            let script = if fields.command.is_some() {
                crate::tools::approval::provider_command(&arguments, true).ok()
            } else {
                forge_shell::command::command_from_posix_arguments(&text)
                    .map(|(script, shell)| (script, Some(shell)))
            };
            if let Some((script, script_shell)) = script {
                text = script;
                shell = script_shell
                    .and_then(shell_name)
                    .map(str::to_owned)
                    .or(shell);
            }
        }
        title.clone_from(&text);
        ToolSemantics::Command {
            text,
            shell,
            directory,
        }
    } else if let Some((read_title, semantics)) = forge_provider_runtime::tool_display::read_tool(
        &semantic_name,
        ReadArguments::decode(arguments.as_ref()),
        directory,
        workspace,
    ) {
        if let Some(read_title) = read_title {
            title = read_title;
        }
        semantics
    } else {
        ToolSemantics::Other
    };

    let name = previous
        .filter(|_| name == "tool")
        .map_or(name, |descriptor| descriptor.name.as_str());
    let title = previous
        .filter(|_| matches!(title.as_str(), "tool" | "command" | "file changes"))
        .map_or(Cow::Owned(title), |descriptor| {
            Cow::Borrowed(descriptor.title.as_str())
        });
    let retained_arguments = previous.filter(|_| !arguments_supplied);
    let effective_arguments = retained_arguments.map_or(arguments.as_ref(), |descriptor| {
        descriptor.arguments.value()
    });
    let effective_semantics =
        retained_arguments.map_or(&semantics, |descriptor| &descriptor.semantics);
    if previous.is_some_and(|descriptor| {
        descriptor.name == name
            && descriptor.title == title.as_ref()
            && descriptor.arguments.value() == effective_arguments
            && &descriptor.semantics == effective_semantics
    }) {
        return None;
    }
    let shared_arguments = previous
        .filter(|descriptor| descriptor.arguments.value() == effective_arguments)
        .map(|descriptor| descriptor.arguments.clone());
    Some(ToolDescriptor {
        name: name.to_owned(),
        title: title.into_owned(),
        semantics: retained_arguments.map_or(semantics, |descriptor| descriptor.semantics.clone()),
        arguments: shared_arguments
            .unwrap_or_else(|| InspectableArguments::new(arguments.into_owned())),
    })
}

/// Name a shell as `ToolSemantics::Command` consumers read it back through
/// `CommandShell::from_executable`.
fn shell_name(shell: forge_shell::shell::CommandShell) -> Option<&'static str> {
    use forge_shell::shell::CommandShell;
    match shell {
        CommandShell::PowerShell => Some("powershell"),
        CommandShell::Bash => Some("bash"),
        CommandShell::Zsh => Some("zsh"),
        CommandShell::Nushell => Some("nushell"),
        CommandShell::Unknown => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A Codex command item names the script its launcher runs, in the launched shell's language.
    ///
    /// Codex joins a command's argv with POSIX quoting on every platform, so a PowerShell script
    /// containing `$false` arrives as `"…pwsh.exe" -Command "…"'$false)'`. The row read that text
    /// in the platform shell, could not take the launcher apart, and showed the quoted wrapper
    /// instead of the command.
    #[test]
    fn command_items_name_the_launched_script_and_its_shell() {
        let script = "New-Item -ItemType Directory -Force -Path notes | Out-Null\n\
            [System.IO.File]::WriteAllText('notes/wave.txt', 'wave', [System.Text.UTF8Encoding]::new($false))";
        let launcher = r"C:\Users\person\AppData\Local\Microsoft\WindowsApps\pwsh.exe";
        let joined = shlex::try_join([launcher, "-Command", script]).unwrap();
        #[derive(serde::Serialize)]
        struct Command {
            command: String,
            cwd: &'static str,
        }
        let descriptor = normalize_descriptor(
            CodexToolDescriptor {
                name: "commandExecution",
                title: joined.clone(),
                arguments: Cow::Owned(
                    serde_json::to_value(Command {
                        command: joined,
                        cwd: "workspace",
                    })
                    .unwrap(),
                ),
                arguments_supplied: true,
            },
            NativeToolKind::Command,
            "workspace",
            None,
        )
        .unwrap();
        assert_eq!(descriptor.title, script);
        assert_eq!(
            descriptor.semantics,
            ToolSemantics::Command {
                text: script.into(),
                shell: Some("powershell".into()),
                directory: Some("workspace".into()),
            }
        );
    }
}
