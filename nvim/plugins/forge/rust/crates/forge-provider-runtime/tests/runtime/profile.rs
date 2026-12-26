use forge_provider_runtime::profile::{ProfileError, ResourceProfile};

use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};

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
        if failure.kind() == ProviderErrorKind::Authorization)
    );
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
    std::fs::create_dir(profile.path().join("skills")).unwrap();
    profile.bind(&selected, "skills/selected").unwrap();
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
