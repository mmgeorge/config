//! Permission rule patterns derived from parsed shell commands.

pub use forge_shell::command::{
    CommandDisplay, CommandInvocation, CommandNormalization, command_token_list, display_command,
    normalize_command, normalize_command_in, shell_script_argument,
};
use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::PermissionTarget;
use std::path::Path;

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

/// Add file checks alongside the original commands so both sets of rules apply.
pub fn include_file_targets(targets: &mut Vec<PermissionTarget>) {
    for index in 0..targets.len() {
        let PermissionTarget::Command { command, shell } = &targets[index] else {
            continue;
        };
        let parsed = normalize_command_in(command, shell.unwrap_or_default());
        if parsed
            .failure
            .is_some_and(|failure| failure.is_dynamic_command())
        {
            include_path(targets, "", DirectoryOperation::Write);
        }
        for invocation in parsed.invocation_list {
            if !invocation.structural {
                include_arguments(&invocation, targets);
            }
        }
    }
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

/// Treat ambiguous file arguments as writes. Content values are data, even when they look like paths.
fn include_arguments(invocation: &CommandInvocation, targets: &mut Vec<PermissionTarget>) {
    use DirectoryOperation::{Read, Write};

    let name = invocation.command_name.to_ascii_lowercase();
    let name = name.as_str();
    let content_writer = matches!(name, "set-content" | "add-content" | "out-file");
    let file_command = matches!(
        name,
        "rm" | "rmdir" | "mkdir" | "mv" | "cp" | "touch" | "tee" | "chmod" | "chown"
            | "remove-item" | "move-item" | "copy-item" | "rename-item" | "new-item"
            | "clear-content" | "set-item" | "tee-object"
    );
    let reader = matches!(
        name,
        "get-content" | "get-childitem" | "get-item" | "get-itemproperty" | "get-acl"
            | "get-filehash" | "test-path" | "resolve-path" | "split-path" | "join-path"
            | "select-string" | "set-location" | "cd" | "cat" | "bat" | "head" | "tail"
            | "more" | "type" | "ls" | "exa" | "eza" | "stat" | "file" | "wc" | "du"
            | "df" | "readlink" | "realpath" | "basename" | "dirname" | "cmp" | "comm"
            | "cut" | "nl" | "grep" | "egrep" | "fgrep" | "rg" | "ag" | "ack"
            | "strings" | "shasum" | "sha256sum" | "md5sum" | "get-location"
    ) || (name == "open" && invocation.shell == forge_shell::shell::CommandShell::Nushell);
    let operation = if reader { Read } else { Write };
    let mut arguments = invocation.token_list.iter().skip(1);
    let mut found_path = false;
    let mut pattern = matches!(
        name,
        "rg" | "grep" | "egrep" | "fgrep" | "ag" | "ack" | "select-string"
    );
    while let Some(argument) = arguments.next() {
        let option = argument.to_ascii_lowercase();
        let (path, access) = match option.as_str() {
            "-value" | "-inputobject" | "-encoding" | "-width" if content_writer => {
                arguments.next();
                continue;
            }
            "-totalcount" | "-tail" | "-encoding" | "-readcount" if name == "get-content" => {
                arguments.next();
                continue;
            }
            "-n" | "-c" if matches!(name, "head" | "tail") => {
                arguments.next();
                continue;
            }
            "-g" | "--glob" | "--iglob" | "-t" | "--type" if name == "rg" => {
                arguments.next();
                continue;
            }
            "-pattern" | "--regexp" | "-e" if pattern => {
                arguments.next();
                pattern = false;
                continue;
            }
            "--files" if name == "rg" => {
                pattern = false;
                continue;
            }
            "-path" | "-literalpath" | "-filepath" | "--file" => (arguments.next(), operation),
            "-destination" | "--output" | "-outfile" => (arguments.next(), Write),
            _ if argument.starts_with('-') => {
                if let Some((_, value)) = argument.split_once('=') {
                    if looks_like_path(value) || option.starts_with("--output=") {
                        include_path(targets, value, Write);
                    }
                }
                continue;
            }
            _ if pattern => {
                pattern = false;
                continue;
            }
            _ if content_writer && found_path => continue,
            _ if content_writer || file_command || reader || looks_like_path(argument) => {
                (Some(argument), operation)
            }
            _ => continue,
        };
        include_path(targets, path.map_or("", String::as_str), access);
        found_path = true;
    }
    if content_writer && !found_path {
        include_path(targets, "", Write);
    }
}

/// Recognize relative filenames and directory components without interpreting URLs as local files.
fn looks_like_path(value: &str) -> bool {
    !value.contains("://")
        && (value.contains(['/', '\\', '$', '\x60'])
            || value.starts_with(['.', '~'])
            || Path::new(value).extension().is_some())
}

/// Leave expansions to one-time approval instead of resolving their spelling as a literal file.
fn include_path(targets: &mut Vec<PermissionTarget>, path: &str, operation: DirectoryOperation) {
    let target = if path.is_empty()
        || path.starts_with('~')
        || path.contains(['$', '\x60', '*', '?', '%'])
    {
        PermissionTarget::UnknownFile { operation }
    } else {
        match operation {
            DirectoryOperation::Read => PermissionTarget::Read { path: path.into() },
            DirectoryOperation::Write => PermissionTarget::Write { path: path.into() },
        }
    };
    if !targets.contains(&target) {
        targets.push(target);
    }
}
