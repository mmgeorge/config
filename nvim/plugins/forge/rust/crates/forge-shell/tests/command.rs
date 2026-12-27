use forge_shell::command::{CommandInvocation, display_command, normalize_command_in};
use forge_shell::shell::CommandShell;

#[test]
fn powershell_index_ranges_are_arguments_to_the_selector() {
    let result = normalize_command_in(
        "Get-Content garden.txt | Select-Object -Index (2..4+7..9+12..14+18..20)",
        CommandShell::PowerShell,
    );
    assert_eq!(result.failure, None);
    assert_eq!(result.invocation_list.len(), 2, "{result:?}");
    assert_eq!(
        result.invocation_list[1].token_list,
        ["Select-Object", "-Index", "(2..4+7..9+12..14+18..20)"]
    );
}

#[test]
fn powershell_ranges_compose_with_other_expressions() {
    for expression in ["3..$limit", "2..6+9", "8..4+1..2", "1..(2+3)"] {
        let source = format!("Write-Output ({expression})");
        let result = normalize_command_in(&source, CommandShell::PowerShell);
        assert_eq!(result.failure, None, "{source}");
        assert_eq!(result.invocation_list.len(), 1, "{result:?}");
    }
}

#[test]
fn powershell_ranges_depend_on_pipeline_position() {
    let range = normalize_command_in("4..9", CommandShell::PowerShell);
    assert_eq!(range.failure, None);
    assert!(range.invocation_list.is_empty());

    let pipeline = normalize_command_in("Write-Output item | 4..9", CommandShell::PowerShell);
    assert_eq!(pipeline.failure, None);
    assert_eq!(pipeline.invocation_list[1].command_name, "4..9");
}

#[test]
fn powershell_digit_prefixed_commands_remain_visible() {
    for (name, command) in [("7z", "7z"), ("42.exe", "42"), ("tool..backup", "tool..backup")] {
        let source = format!("{name} archive");
        let result = normalize_command_in(&source, CommandShell::PowerShell);
        assert_eq!(result.failure, None, "{source}");
        assert_eq!(result.invocation_list[0].source, source);
        assert_eq!(result.invocation_list[0].command_name, command);
    }
}

#[test]
fn command_summaries_preserve_unrecognized_or_compound_sources() {
    for (shell, source) in [
        (CommandShell::PowerShell, "rg -n TODO src"),
        (CommandShell::Bash, "rg -n TODO src"),
        (CommandShell::Nushell, "rg -n TODO src"),
        (
            CommandShell::PowerShell,
            "Get-Content src/main.rs; Remove-Item other.rs",
        ),
        (
            CommandShell::PowerShell,
            "Get-Content src/main.rs | Select-Object -First 5",
        ),
        (CommandShell::PowerShell, "Get-Content src/main.rs -Unknown"),
        (CommandShell::Bash, "cat src/main.rs && touch other.rs"),
        (CommandShell::Bash, "cat $(find src)"),
        (CommandShell::Bash, "cat src/main.rs > other.rs"),
        (CommandShell::Bash, "head -N 40 src/main.rs"),
        (CommandShell::Bash, "grep -n TODO src/main.rs other.rs"),
        (CommandShell::Bash, "grep -e TODO src/main.rs"),
        (CommandShell::Bash, "open src/main.rs"),
        (CommandShell::Nushell, "open --raw src/main.rs | lines"),
        (CommandShell::Nushell, "ls --unknown src"),
    ] {
        let display = display_command(source, shell);
        assert!(display.summary().is_none(), "{source}");
        assert_eq!(display.source, source);
    }
}

/// A launcher is hidden only when it is the whole command, so the display matches execution.
#[test]
fn display_strips_only_launchers_that_are_the_whole_command() {
    for (shell, source) in [
        (
            CommandShell::PowerShell,
            r#"nu -c "sleep 45sec"; "exit code: $LASTEXITCODE""#,
        ),
        (
            CommandShell::Bash,
            r#"nu -c "sleep 45sec"; echo "exit code: $?""#,
        ),
        (CommandShell::PowerShell, r#"nu -c "sleep 45sec";"#),
        (CommandShell::Bash, "bash -c 'git status'|tee out.txt"),
        (CommandShell::Bash, "bash -c echo hi"),
        (CommandShell::PowerShell, "pwsh -Command git status"),
    ] {
        assert_eq!(display_command(source, shell).source, source, "{source}");
    }
    for (shell, source, expected) in [
        (
            CommandShell::PowerShell,
            r#"pwsh -NoProfile -Command "git status""#,
            "git status",
        ),
        (CommandShell::Bash, "bash -lc 'git status'", "git status"),
        (
            CommandShell::PowerShell,
            r#"nu -c "sleep 45sec""#,
            "sleep 45sec",
        ),
    ] {
        assert_eq!(display_command(source, shell).source, expected, "{source}");
    }
}

/// Text after an unquoted operator belongs to the outer shell, not to the launched script.
#[test]
fn analyzes_commands_after_a_launcher_in_the_outer_shell() {
    let result = normalize_command_in("nu -c 'ls';ri", CommandShell::PowerShell);
    let alias = result
        .invocation_list
        .iter()
        .find(|invocation| invocation.command_name.eq_ignore_ascii_case("ri"))
        .unwrap_or_else(|| panic!("ri was not analyzed: {result:?}"));
    assert_eq!(alias.shell, CommandShell::PowerShell);
}

#[test]
fn splits_compounds_without_splitting_quoted_separators() {
    let result = normalize_command_in(
        "git status && rg \"a|b\" src | Select-Object -First 1",
        CommandShell::default(),
    );
    assert!(result.failure.is_none());
    assert_eq!(result.invocation_list.len(), 3);
    assert_eq!(result.invocation_list[0].token_list[0], "git");
    assert_eq!(result.invocation_list[2].token_list[0], "Select-Object");
}

#[test]
fn unwraps_windows_shell_launchers_without_losing_path_separators() {
    let result = normalize_command_in(
        r#""C:\Program Files\PowerShell\7\pwsh.exe" -NoProfile -Command "git commit -m test""#,
        CommandShell::default(),
    );
    assert!(result.failure.is_none());
    assert_eq!(
        result.invocation_list,
        vec![CommandInvocation {
            shell: CommandShell::PowerShell,
            command_name: "git".into(),
            structural: false,
            source: "git commit -m test".into(),
            source_range: 62..80,
            token_list: vec!["git".into(), "commit".into(), "-m".into(), "test".into()],
        }]
    );
}
