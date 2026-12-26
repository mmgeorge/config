use super::{command_request, target_request};
use forge_permissions::document::PermissionDecision;
use forge_permissions::document::parse_permission_document;
use forge_permissions::matcher::{CompiledPermissionDocument, PermissionTarget};
use forge_shell::shell::CommandShell;

fn compiled(source: &str) -> CompiledPermissionDocument {
    CompiledPermissionDocument::compile(parse_permission_document(source).unwrap(), "D:/repo")
}

/// Windows keeps the verbatim drive prefix on long descendants of a short grant.
#[cfg(windows)]
#[test]
fn long_descendant_keeps_directory_grant() {
    use forge_permissions::matcher::path_starts_with;
    use std::path::Path;

    let root = Path::new(r"d:\Library\Scores");
    let file = Path::new(r"\\?\D:\library\scores")
        .join("concert".repeat(20))
        .join("quartet".repeat(20));
    assert!(path_starts_with(dunce::simplified(&file), root));
    assert!(!path_starts_with(&file, Path::new(r"D:\library\score")));
    assert!(!path_starts_with(&file, Path::new(r"E:\library\scores")));
    assert!(!path_starts_with(Path::new(r"\\.\D:\library\scores"), root));
    assert!(!path_starts_with(&file, Path::new("")));
    assert!(path_starts_with(
        Path::new(r"\\archive\music\scores"),
        Path::new("//Archive/Music"),
    ));
}

/// An unreadable denial must not fall through to a permissive wildcard.
#[test]
fn invalid_permission_pattern_preserves_token_error() {
    use forge_permissions::matcher::PermissionEvaluationError;
    use forge_shell::command::CommandTokenError;
    let rules = compiled(
        r#"[permission.bash]
"*" = "allow"
"git 'push" = "deny"
"#,
    );
    assert!(matches!(
        rules.evaluate(&command_request("git push", CommandShell::Zsh)),
        Err(PermissionEvaluationError::Pattern(
            CommandTokenError::AmbiguousQuoting
        ))
    ));
}

/// Constrain exact approvals without changing the meaning of older prefix rules.
#[test]
fn exact_shell_rules_match_only_the_full_invocation() {
    let policy = compiled(
        r#"[permission.bash]
"= copilot --version" = "allow"
"copilot --version" = "ask"
"= copilot '*'" = "deny"
"git ls-files" = "allow"
"= git branch --list" = "allow"
"#,
    );
    for (command, expected) in [
        ("copilot --version", PermissionDecision::Allow),
        ("copilot --version extra", PermissionDecision::Ask),
        ("copilot --help", PermissionDecision::Ask),
        ("copilot '*'", PermissionDecision::Deny),
        ("copilot '*' extra", PermissionDecision::Ask),
        ("git ls-files --cached", PermissionDecision::Allow),
        ("git -C repo branch --list", PermissionDecision::Ask),
    ] {
        let result = policy
            .evaluate(&command_request(command, CommandShell::Zsh))
            .unwrap();
        assert_eq!(result.decision, expected, "{command}");
    }

    let policy = compiled(
        r#"[permission.bash]
"= copilot --version" = "allow"
"copilot --version" = "deny"
"#,
    );
    let result = policy
        .evaluate(&command_request("copilot --version", CommandShell::Zsh))
        .unwrap();
    assert_eq!(result.decision, PermissionDecision::Deny);
}

/// Match Git operations through supported prefixes in every shell without changing source.
#[test]
fn git_adapter_matches_supported_prefixes_and_preserves_source() {
    let policy = compiled(
        r#"[permission.bash]
"git ls-files" = "allow"
"git commit" = "deny"
"#,
    );
    for shell in [
        CommandShell::PowerShell,
        CommandShell::Bash,
        CommandShell::Zsh,
        CommandShell::Nushell,
    ] {
        for command in [
            "git -C repo ls-files",
            "git --no-pager ls-files",
            "git -C 'repo space' --no-pager ls-files --cached",
            "git --no-pager -C root -C child ls-files",
            "git -C '' ls-files",
        ] {
            let result = policy.evaluate(&command_request(command, shell)).unwrap();
            assert_eq!(
                result.decision,
                PermissionDecision::Allow,
                "{shell:?}: {command}"
            );
        }
    }
    for (command, decision) in [
        (r"git -C D:\config ls-files", PermissionDecision::Allow),
        (
            "git -C repo ls-files; git --no-pager -C repo commit -m test",
            PermissionDecision::Deny,
        ),
        ("git --no-pager -C repo clean -fd", PermissionDecision::Ask),
    ] {
        let result = policy
            .evaluate(&command_request(command, CommandShell::PowerShell))
            .unwrap();
        assert_eq!(result.decision, decision, "{command}");
        if decision == PermissionDecision::Ask {
            assert_eq!(result.pending_command_list[0].source, command);
            assert_eq!(
                result.pending_command_list[0].source_range,
                0..command.len()
            );
            assert_eq!(
                result.pending_target_list[0],
                PermissionTarget::Command {
                    command: command.into(),
                    shell: Some(CommandShell::PowerShell),
                }
            );
        }
    }
}

/// Keep unknown global options and all subcommand arguments visible to ordinary rules.
#[test]
fn git_adapter_does_not_strip_unrecognized_or_subcommand_options() {
    let policy = compiled(
        r#"[permission.bash]
"git ls-files" = "allow"
"git branch --list" = "allow"
"git -c color.ui=false ls-files" = "allow"
"#,
    );
    for (command, expected) in [
        ("git -c color.ui=false ls-files", PermissionDecision::Allow),
        (
            "git -c core.sshCommand=custom ls-files",
            PermissionDecision::Ask,
        ),
        (
            "git -C repo -c color.ui=false ls-files",
            PermissionDecision::Ask,
        ),
        (
            "git --config-env=name=ENV ls-files",
            PermissionDecision::Ask,
        ),
        ("git --exec-path=custom ls-files", PermissionDecision::Ask),
        ("git --git-dir=custom ls-files", PermissionDecision::Ask),
        ("git --work-tree=custom ls-files", PermissionDecision::Ask),
        ("git --paginate ls-files", PermissionDecision::Ask),
        ("git -Crepo ls-files", PermissionDecision::Ask),
        ("git -C", PermissionDecision::Ask),
        ("git --no-pager", PermissionDecision::Ask),
        ("git -C repo branch --list", PermissionDecision::Allow),
        ("git -C repo branch --delete topic", PermissionDecision::Ask),
        (
            "git -C repo branch --no-pager --list",
            PermissionDecision::Ask,
        ),
    ] {
        let result = policy
            .evaluate(&command_request(command, CommandShell::PowerShell))
            .unwrap();
        assert_eq!(result.decision, expected, "{command}");
    }
}

/// Retain context constraints and priority when options are reordered or repeated.
#[test]
fn git_adapter_preserves_explicit_context_rules() {
    let policy = compiled(
        r#"[permission.bash]
"git ls-files" = "allow"
"git -C secret ls-files" = "deny"
"git --no-pager diff" = "deny"
"git diff" = "allow"
"git -C root -C child ls-files" = "deny"
"#,
    );
    for (command, expected) in [
        (
            "git --no-pager -C secret ls-files",
            PermissionDecision::Deny,
        ),
        ("git -C public ls-files", PermissionDecision::Allow),
        (
            "git -C root --no-pager -C child ls-files",
            PermissionDecision::Deny,
        ),
        ("git -C root -C other ls-files", PermissionDecision::Allow),
        ("git -C repo --no-pager diff", PermissionDecision::Deny),
        ("git -C repo diff", PermissionDecision::Allow),
    ] {
        let result = policy
            .evaluate(&command_request(command, CommandShell::PowerShell))
            .unwrap();
        assert_eq!(result.decision, expected, "{command}");
    }
}

#[test]
fn built_in_tools_default_to_allow_without_prompting() {
    let defaults = compiled("permission = {}");
    for name in [
        "lsp_status",
        "lsp_rename_symbol",
        "harness_config",
        "goal_status",
    ] {
        let evaluation = defaults
            .evaluate(&target_request(PermissionTarget::HostTool {
                name: name.into(),
            }))
            .unwrap();
        assert_eq!(evaluation.decision, PermissionDecision::Allow);
        assert!(evaluation.pending_target_list.is_empty());
    }
}

#[test]
fn built_in_defaults_do_not_grant_external_or_file_access() {
    let defaults = compiled("permission = {}");
    for target in [
        PermissionTarget::Tool {
            target: "external_tool".into(),
        },
        PermissionTarget::Mcp {
            target: "server/tool".into(),
        },
        PermissionTarget::Write {
            path: "D:/repo/source.rs".into(),
        },
    ] {
        assert_eq!(
            defaults.evaluate(&target_request(target)).unwrap().decision,
            PermissionDecision::Ask
        );
    }
}

#[test]
fn explicit_rules_override_built_in_tool_defaults() {
    let explicit = compiled(
        r#"[permission.tool]
"lsp_*" = "deny"
"harness_config" = "ask"
"#,
    );
    for (name, decision) in [
        ("lsp_status", PermissionDecision::Deny),
        ("harness_config", PermissionDecision::Ask),
    ] {
        assert_eq!(
            explicit
                .evaluate(&target_request(PermissionTarget::HostTool {
                    name: name.into()
                }))
                .unwrap()
                .decision,
            decision
        );
    }
}

/// Deny unclassified operations even when the user allows every known tool.
#[test]
fn unknown_operations_cannot_match_a_wildcard_allow() {
    let permission = compiled(
        r#"[permission.tool]
"*" = "allow"

[permission.mcp]
"*" = "allow"

[permission.bash]
"*" = "allow"
"#,
    );
    let request = target_request(PermissionTarget::Unknown);
    assert_eq!(
        permission.evaluate(&request).unwrap().decision,
        PermissionDecision::Deny
    );
}

#[test]
fn nushell_script_files_retain_exact_rules_and_pipeline_denials() {
    let permission = compiled(
        r#"[permission.bash]
"nu *" = "allow"
"nu --no-config-file forbidden.nu" = "deny"
"git reset *" = "deny"
"#,
    );
    for (command, expected) in [
        ("nu --no-config-file checks.nu", PermissionDecision::Allow),
        ("nu --no-config-file forbidden.nu", PermissionDecision::Deny),
        (
            "nu --no-config-file checks.nu | git reset --hard",
            PermissionDecision::Deny,
        ),
    ] {
        let request = command_request(command, CommandShell::Zsh);
        assert_eq!(
            permission.evaluate(&request).unwrap().decision,
            expected,
            "{command}"
        );
    }
}

#[test]
fn specific_command_rules_override_catch_all_and_compounds_keep_denials() {
    let permission = compiled(
        r#"[permission.bash]
"*" = "deny"
"git" = "allow"
"git push" = "ask"
"#,
    );
    let command_request = |command: &str| {
        target_request(PermissionTarget::Command {
            command: command.into(),
            shell: None,
        })
    };
    for (command, expected) in [
        ("git status", PermissionDecision::Allow),
        ("git push origin main", PermissionDecision::Ask),
        ("git status && cargo test", PermissionDecision::Deny),
        ("git $(echo status)", PermissionDecision::Deny),
    ] {
        let request = command_request(command);
        assert_eq!(
            permission.evaluate(&request).unwrap().decision,
            expected,
            "command: {command}"
        );
    }
    let request = command_request("git status");
    assert_eq!(
        compiled(
            r#"[permission.bash]
"*" = "allow"
"git status" = "deny"
"#
        )
        .evaluate(&request)
        .unwrap()
        .decision,
        PermissionDecision::Deny
    );
}
