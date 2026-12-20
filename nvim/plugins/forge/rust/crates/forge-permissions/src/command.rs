//! Permission rule patterns derived from parsed shell commands.

pub use forge_shell::command::{
    CommandDisplay, CommandInvocation, CommandNormalization, command_token_list, display_command,
    normalize_command, normalize_command_in, shell_script_argument,
};
use forge_shell::shell::CommandShell;

/// Marks a saved shell rule that matches all parsed tokens, not a command prefix.
pub const EXACT_COMMAND_PREFIX: &str = "= ";

/// Identify a direct tui-test invocation, including executable paths and PowerShell's .exe form.
pub fn invokes_tui_test(invocation: &CommandInvocation) -> bool {
    let name = invocation
        .command_name
        .rsplit(['/', '\\'])
        .next()
        .unwrap_or_default();
    name.eq_ignore_ascii_case("tui-test") || name.eq_ignore_ascii_case("tui-test.exe")
}

/// PowerShell cmdlets that write file contents, which agents must replace with their file-editing tool.
const SHELL_FILE_WRITER_LIST: [&str; 3] = ["Set-Content", "Add-Content", "Out-File"];

/// Name the first shell file writer in a command so Harness can redirect the agent before approval.
///
/// Invocations recovered from partially analyzed commands still count, because a file writer is
/// rejected regardless of whether the rest of the command could be authorized.
pub fn shell_file_writer(command: &str, shell: CommandShell) -> Option<&'static str> {
    normalize_command_in(command, shell)
        .invocation_list
        .iter()
        .find_map(|invocation| {
            SHELL_FILE_WRITER_LIST
                .into_iter()
                .find(|writer| invocation.command_name.eq_ignore_ascii_case(writer))
        })
}

pub fn broad_command_pattern(invocation: &CommandInvocation) -> Option<String> {
    (!invocation.command_name.is_empty()).then(|| format!("{} *", invocation.command_name))
}

/// Encode the full invocation as a literal rule, including any literal `*` argument.
pub fn exact_command_pattern(invocation: &CommandInvocation) -> Option<String> {
    if invocation.token_list.is_empty() {
        return None;
    }
    let tokens = invocation
        .token_list
        .iter()
        .map(|token| {
            if token.is_empty()
                || token.chars().any(|character| {
                    character.is_whitespace() || matches!(character, ';' | '|' | '&' | '\'' | '"')
                })
            {
                format!("\"{}\"", token.replace('\\', "\\\\").replace('"', "\\\""))
            } else {
                token.clone()
            }
        })
        .collect::<Vec<_>>()
        .join(" ");
    Some(format!("{EXACT_COMMAND_PREFIX}{tokens}"))
}
