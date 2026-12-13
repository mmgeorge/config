use forge_permissions::document::PermissionDecision;
use forge_permissions::document::parse_permission_document;
use forge_permissions::matcher::{CompiledPermissionDocument, PermissionRequest, PermissionTarget};
use forge_shell::shell::CommandShell;

/// Evaluate one command with the same request shape used for provider approvals.
fn command_request(command: &str, shell: CommandShell) -> PermissionRequest {
    PermissionRequest {
        id: "policy".into(),
        provider: forge_provider_api::ProviderId::new("test").unwrap(),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: command.into(),
            shell: Some(shell),
        }],
    }
}

fn compiled(source: &str) -> CompiledPermissionDocument {
    CompiledPermissionDocument::compile(parse_permission_document(source).unwrap(), "D:/repo")
}

/// Constrain exact approvals without changing the meaning of older prefix rules.
#[test]
fn exact_shell_rules_match_only_the_full_invocation() {
    let policy = compiled(
        r#"{"permission":{"bash":{"= copilot --version":"allow","copilot --version":"ask","= copilot '*'":"deny","git ls-files":"allow","= git branch --list":"allow"}}}"#,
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
        r#"{"permission":{"bash":{"= copilot --version":"allow","copilot --version":"deny"}}}"#,
    );
    let result = policy
        .evaluate(&command_request("copilot --version", CommandShell::Zsh))
        .unwrap();
    assert_eq!(result.decision, PermissionDecision::Deny);
}

/// Match Git operations through supported prefixes in every shell without changing source.
#[test]
fn git_adapter_matches_supported_prefixes_and_preserves_source() {
    let policy =
        compiled(r#"{"permission":{"bash":{"git ls-files":"allow","git commit":"deny"}}}"#);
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
        r#"{"permission":{"bash":{"git ls-files":"allow","git branch --list":"allow","git -c color.ui=false ls-files":"allow"}}}"#,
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
        r#"{"permission":{"bash":{"git ls-files":"allow","git -C secret ls-files":"deny","git --no-pager diff":"deny","git diff":"allow","git -C root -C child ls-files":"deny"}}}"#,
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

/// Allow built-in tools by default while retaining explicit policy and resource checks.
#[test]
fn built_in_tools_default_to_allow_without_bypassing_saved_rules() {
    let request = |target| PermissionRequest {
        id: "built-in".into(),
        provider: forge_provider_api::ProviderId::new("fixture").unwrap(),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list: vec![target],
    };
    let defaults = compiled(r#"{"permission":{}}"#);
    for name in [
        "lsp_status",
        "lsp_rename_symbol",
        "harness_config",
        "goal_status",
    ] {
        let evaluation = defaults
            .evaluate(&request(PermissionTarget::HostTool { name: name.into() }))
            .unwrap();
        assert_eq!(evaluation.decision, PermissionDecision::Allow);
        assert!(evaluation.pending_target_list.is_empty());
    }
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
            defaults.evaluate(&request(target)).unwrap().decision,
            PermissionDecision::Ask
        );
    }
    let explicit = compiled(r#"{"permission":{"tool":{"lsp_*":"deny","harness_config":"ask"}}}"#);
    for (name, decision) in [
        ("lsp_status", PermissionDecision::Deny),
        ("harness_config", PermissionDecision::Ask),
    ] {
        assert_eq!(
            explicit
                .evaluate(&request(PermissionTarget::HostTool { name: name.into() }))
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
        r#"{"permission":{"tool":{"*":"allow"},"mcp":{"*":"allow"},"bash":{"*":"allow"}}}"#,
    );
    let request = PermissionRequest {
        id: "unknown".into(),
        provider: forge_provider_api::ProviderId::new("fixture").unwrap(),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Unknown],
    };
    assert_eq!(
        permission.evaluate(&request).unwrap().decision,
        PermissionDecision::Deny
    );
}

#[test]
fn nushell_script_files_retain_exact_rules_and_pipeline_denials() {
    let permission = compiled(
        r#"{"permission":{"bash":{"nu *":"allow","nu --no-config-file forbidden.nu":"deny","git reset *":"deny"}}}"#,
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
    let permission =
        compiled(r#"{"permission":{"bash":{"*":"deny","git":"allow","git push":"ask"}}}"#);
    let mut request = PermissionRequest {
        id: "1".into(),
        provider: forge_provider_api::ProviderId::new("test")
            .expect("static provider identity is valid"),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: String::new(),
            shell: None,
        }],
    };
    for (command, expected) in [
        ("git status", PermissionDecision::Allow),
        ("git push origin main", PermissionDecision::Ask),
        ("git status && cargo test", PermissionDecision::Deny),
        ("git $(echo status)", PermissionDecision::Deny),
    ] {
        request.target_list = vec![PermissionTarget::Command {
            command: command.into(),
            shell: None,
        }];
        assert_eq!(
            permission.evaluate(&request).unwrap().decision,
            expected,
            "command: {command}"
        );
    }
    request.target_list = vec![PermissionTarget::Command {
        command: "git status".into(),
        shell: None,
    }];
    assert_eq!(
        compiled(r#"{"permission":{"bash":{"*":"allow","git status":"deny"}}}"#)
            .evaluate(&request)
            .unwrap()
            .decision,
        PermissionDecision::Deny
    );
}
