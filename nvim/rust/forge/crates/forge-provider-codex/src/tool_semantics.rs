use super::decode::{CodexToolDescriptor, NativeToolKind};
use forge_provider_api::tool::{InspectableArguments, ToolDescriptor, ToolSemantics};
use serde_json::Value;
use std::borrow::Cow;

/// Resolve a native descriptor against the current tool and own only a changed result.
///
/// Titles reads by their path relative to `workspace`, the binding's workspace.
pub(super) fn normalize_descriptor(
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
    let string = |keys: &[&str]| {
        keys.iter()
            .find_map(|key| arguments.get(*key).and_then(Value::as_str))
            .map(str::to_owned)
    };
    let directory = string(&["cwd", "workdir"]);
    let semantic_name = name
        .split('(')
        .next()
        .unwrap_or(name)
        .trim()
        .rsplit('.')
        .next()
        .unwrap_or(name)
        .to_ascii_lowercase();
    let command = string(&["command", "cmd", "commandLine", "CommandLine"])
        .or_else(|| (kind == NativeToolKind::Command).then(|| title.clone()));
    let semantics = if let Some(text) = command.filter(|_| {
        kind == NativeToolKind::Command
            || matches!(
                semantic_name.as_str(),
                "bash" | "powershell" | "shell" | "exec_command" | "run_shell_command"
            )
    }) {
        let mut shell = string(&["shell"]).or_else(|| match semantic_name.as_str() {
            "bash" | "powershell" => Some(semantic_name.clone()),
            _ => None,
        });
        let mut text = text;
        // A command item carries its argv joined with POSIX quoting, as its approval does; read it
        // the way approval does so the row shows the launched script rather than its launcher.
        if kind == NativeToolKind::Command {
            let fallback;
            let params = if arguments.get("command").is_some() {
                arguments.as_ref()
            } else {
                fallback = serde_json::json!({ "command": text });
                &fallback
            };
            if let Ok((script, script_shell)) = super::approval::provider_command(params, true) {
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
        &arguments,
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
        let descriptor = normalize_descriptor(
            CodexToolDescriptor {
                name: "commandExecution",
                title: joined.clone(),
                arguments: Cow::Owned(serde_json::json!({
                    "command": joined,
                    "cwd": "workspace",
                })),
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
