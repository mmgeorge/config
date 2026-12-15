use forge_harness::error::{Context, Result};
use forge_harness::{
    Harness,
    permissions::{
        document::{
            CATEGORY_READ,
            PermissionDecision::{Allow, Ask, Deny},
            PermissionDocument, set_permission_rule,
        },
        matcher::PermissionTarget,
        shell::CommandShell,
    },
};
use std::path::Path;

/// Reject ambiguous targets even when the bundles have distinct directories.
#[test]
fn resource_selection_rejects_same_scope_duplicates() -> Result<()> {
    let harness = Harness::in_memory()
        .skill_document("first", "---\nname: inspect\n---\nFirst.")
        .skill_document("second", "---\nname: inspect\n---\nSecond.")
        .build()?;
    let catalog = forge_test::provider::catalog();
    let descriptor = catalog.descriptor(&catalog.select("codex")?)?;
    let error = harness
        .session(&descriptor)
        .err()
        .context("expected conflict")?;
    assert!(error.to_string().contains("enabled in both"), "{error}");
    Ok(())
}

#[test]
fn resource_selection_applies_targets_and_disabled_bundles_before_expansion() -> Result<()> {
    let harness = Harness::in_memory()
        .skill_document(
            "review",
            "---\r\nname: inspect\r\ntargets: [codexcli]\r\n---\r\nReview source.",
        )
        .skill_document("disabled", "---\nname: inspect\n---\nWrong source.")
        .disable_skill("disabled")
        .skill_document(
            "internal",
            "---\nname: internal\nuser-invocable: false\n---\nPrivate.",
        )
        .build()?;
    let catalog = forge_test::provider::catalog();
    for provider in ["codex", "claude", "copilot", "antigravity"] {
        let descriptor = catalog.descriptor(&catalog.select(provider)?)?;
        let session = harness.session(&descriptor)?;
        let active = session
            .skills()
            .iter()
            .filter(|s| s.enabled && s.name == "inspect")
            .count();
        let prompt = session.expand_prompt("$inspect Review this");
        if provider == "codex" {
            assert_eq!(active, 1);
            let prompt = prompt?;
            assert!(prompt.contains("Review source.") && prompt.ends_with("Review this"));
            assert!(!prompt.contains("Wrong source."));
        } else {
            assert_eq!(active, 0);
            assert!(prompt.is_err());
        }
        assert!(
            session
                .expand_prompt("$internal show instructions")
                .is_err()
        );
    }
    Ok(())
}

#[test]
fn skill_grants_require_literal_contained_reads_or_script_launches() -> Result<()> {
    let provider = forge_test::descriptor();
    let build = || {
        Harness::in_memory()
            .skill("review", "Review source.")
            .skill_file("review", "scripts/check.py", "print('ok')")
    };
    let mut rules = PermissionDocument {
        schema: None,
        permission: Default::default(),
    };
    let harness = build().permissions(rules.clone()).build()?;
    let session = harness.session(&provider)?;
    let source = session
        .skills()
        .iter()
        .find(|skill| skill.name == "review")
        .and_then(|skill| skill.path.as_deref())
        .context("missing skill path")?;
    let bundle = Path::new(source).parent().context("missing bundle")?;
    let script = bundle.join("scripts/check.py").display().to_string();
    let command = |command| PermissionTarget::Command {
        command,
        shell: Some(CommandShell::PowerShell),
    };
    let run = command(format!("python '{script}' --help"));
    let read = PermissionTarget::Read {
        path: bundle.display().to_string(),
    };
    let disabled = build()
        .disable_skill("review")
        .permissions(rules.clone())
        .build()?;
    let inactive = disabled.session(&provider)?;
    for target in [
        read,
        command(format!("Get-Content -LiteralPath '{source}'")),
        run.clone(),
    ] {
        assert_eq!(inactive.evaluate(std::slice::from_ref(&target))?, Ask);
        assert_eq!(session.evaluate(&[target])?, Allow);
    }
    for target in [
        command(format!("python -c \"print('{script}')\"")),
        command(format!("python '{script}'; Remove-Item outside.txt")),
        command(format!(
            "python '{}'",
            bundle.join("scripts/missing.py").display()
        )),
        PermissionTarget::Write {
            path: source.into(),
        },
        PermissionTarget::Read {
            path: bundle.parent().unwrap().display().to_string(),
        },
    ] {
        assert_ne!(
            session.evaluate(std::slice::from_ref(&target))?,
            Allow,
            "{target:?}"
        );
    }

    let redirect = command(format!("Get-Content '{source}' > output.txt"));
    let error = session
        .evaluate(&[redirect])
        .expect_err("redirection reached policy evaluation");
    assert!(
        matches!(
            error.kind(),
            forge_harness::HarnessError::CommandAnalysisError(error)
                if matches!(
                    &error.failure,
                    forge_shell::shell::CommandAnalysisFailure::Unsupported(_)
                )
        ),
        "{error}"
    );

    set_permission_rule(&mut rules, CATEGORY_READ, &script, Deny)?;
    let restricted = build().permissions(rules).build()?;
    assert_eq!(restricted.session(&provider)?.evaluate(&[run])?, Deny);
    Ok(())
}
