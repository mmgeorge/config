use forge_permissions::command::*;
use forge_permissions::matcher::PermissionTarget;
use forge_provider_api::access::DirectoryOperation;
use forge_shell::shell::CommandShell;

/// Check input and output paths independently while preserving the submitted command.
#[test]
fn shell_file_targets_follow_invocations() {
    let read = |path: &str| PermissionTarget::Read { path: path.into() };
    let write = |path: &str| PermissionTarget::Write { path: path.into() };
    let unresolved = PermissionTarget::UnknownFile {
        operation: DirectoryOperation::Write,
    };
    for (command, expected) in [
        ("Get-Content ledger", read("ledger")),
        ("Get-FileHash ledger", read("ledger")),
        ("rg -g '*.rs' needle ../src", read("../src")),
        ("'text' | Set-Content -Encoding utf8 report", write("report")),
        ("Add-Content -LiteralPath report -Value './data.txt'", write("report")),
        (r#"pwsh -Command "'x' | Out-File notes.md""#, write("notes.md")),
        ("render ../draft.svg", write("../draft.svg")),
        ("rm ledger", write("ledger")),
        ("Set-Content -Path $destination -Value blue", unresolved),
    ] {
        let original = PermissionTarget::Command {
            command: command.into(),
            shell: Some(CommandShell::PowerShell),
        };
        let mut targets = vec![original.clone()];
        include_file_targets(&mut targets);
        assert_eq!(targets, [original, expected], "{command}");
    }
}

#[test]
fn approval_patterns_preserve_quoted_command_boundaries() {
    let original = normalize_command_in(
        r#"tool "a;b" "a|b" "a&b" "a'b" "a\"b" """#,
        CommandShell::Bash,
    );
    assert!(original.failure.is_none());
    assert_eq!(original.invocation_list.len(), 1);
    let pattern = exact_command_pattern(&original.invocation_list[0]).unwrap();
    assert_eq!(
        command_token_list(pattern.strip_prefix(EXACT_COMMAND_PREFIX).unwrap()).unwrap(),
        original.invocation_list[0].token_list
    );
}
