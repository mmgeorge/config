use forge_permissions::command::*;
use forge_shell::shell::CommandShell;

/// Find file writers in pipelines, sequences, and Windows launchers without flagging reads.
#[test]
fn shell_file_writers_are_found_inside_pipelines_and_launchers() {
    for (command, writer) in [
        (
            "'text' | Set-Content -Encoding utf8 'D:/plan/docs/overview.md'",
            "Set-Content",
        ),
        ("Get-Date; add-content log.txt 'entry'", "Add-Content"),
        (
            r#""C:\Program Files\PowerShell\7\pwsh.exe" -NoProfile -Command "'x' | Out-File notes.md""#,
            "Out-File",
        ),
    ] {
        assert_eq!(
            shell_file_writer(command, CommandShell::PowerShell),
            Some(writer),
            "{command}"
        );
    }
    assert_eq!(
        shell_file_writer("Get-Content -Raw src/main.rs", CommandShell::PowerShell),
        None
    );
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
