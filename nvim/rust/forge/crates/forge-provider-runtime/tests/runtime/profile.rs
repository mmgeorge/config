use forge_provider_api::catalog::SkillDefinition;
use forge_provider_runtime::profile::{ProfileError, ResourceProfile};
use std::path::Path;

use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};

/// Preserve the named selection problem.
#[test]
fn startup_diagnostic_skill_profile_rejection() {
    let operation = ProviderOperation::ThreadOpen;
    let invalid = skill("invalid\x1b", Path::new("skills/example/SKILL.md"), true);
    let root = tempfile::tempdir().unwrap();
    let selected = skill("example", &root.path().join("SKILL.md"), true);
    let mut missing = selected.clone();
    missing.path = None;
    let no_parent = skill("example", Path::new("/"), true);
    for (skills, expected) in [
        (vec![invalid], "Rename the skill"),
        (vec![selected.clone(), selected], "Disable one definition"),
        (vec![missing], "is unavailable"),
        (vec![no_parent], "has no directory"),
    ] {
        let mut profile = ResourceProfile::create(root.path(), "fixture").unwrap();
        let error = profile
            .bind_skills(&skills, "skills")
            .unwrap_err()
            .into_provider_error(operation);
        let text = error.to_string();
        assert!(text.contains(&format!("{:?}", skills[0].name)), "{text}");
        assert!(text.contains(expected), "{text}");
        assert!(!text.contains('\x1b'), "{text:?}");
        assert!(
            matches!(error, ProviderError::Failure { failure, message: Some(_), .. }
            if failure.kind() == ProviderFailureKind::Rejected && failure.operation() == operation)
        );
    }
}

#[test]
fn profile_permission_denials_do_not_expose_private_paths() {
    let operation = ProviderOperation::ThreadOpen;
    let error = ProfileError::Io(std::io::Error::new(
        std::io::ErrorKind::PermissionDenied,
        "/private/fixture-path",
    ))
    .into_provider_error(operation);
    assert!(!error.to_string().contains("/private/fixture-path"));
    assert!(
        matches!(error, ProviderError::Failure { failure, message: None, .. }
        if failure.kind() == ProviderFailureKind::Authorization)
    );
}

fn skill(name: &str, path: &Path, enabled: bool) -> SkillDefinition {
    SkillDefinition {
        resource_id: None,
        scope: None,
        name: name.into(),
        description: String::new(),
        enabled,
        user_invocable: true,
        path: Some(path.to_string_lossy().into_owned()),
        source: None,
        argument_hint: None,
    }
}

#[test]
fn selected_skill_links_exclude_siblings_and_drop_preserves_sources() {
    let root = tempfile::tempdir().unwrap();
    let selected = root.path().join("source/selected");
    let unselected = root.path().join("source/unselected");
    std::fs::create_dir_all(&selected).unwrap();
    std::fs::create_dir_all(&unselected).unwrap();
    let selected_file = selected.join("SKILL.md");
    let unselected_file = unselected.join("SKILL.md");
    std::fs::write(&selected_file, "selected content").unwrap();
    std::fs::write(&unselected_file, "unselected content").unwrap();

    let mut profile = ResourceProfile::create(root.path(), "fixture").unwrap();
    profile
        .bind_skills(&[skill("selected", &selected_file, true)], "skills")
        .unwrap();
    let profile_path = profile.path().to_owned();
    assert_eq!(
        std::fs::read_to_string(profile_path.join("skills/selected/SKILL.md")).unwrap(),
        "selected content",
    );
    assert!(!profile_path.join("skills/unselected").exists());

    drop(profile);
    assert!(!profile_path.exists());
    assert_eq!(
        std::fs::read_to_string(selected_file).unwrap(),
        "selected content"
    );
    assert_eq!(
        std::fs::read_to_string(unselected_file).unwrap(),
        "unselected content"
    );
}
