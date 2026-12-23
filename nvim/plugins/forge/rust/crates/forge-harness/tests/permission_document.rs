use forge_harness::session::approvals::document::{
    PermissionDecision, default_permission_document,
};

#[test]
fn preserves_toml_comments_on_rule_edits() -> forge_harness::error::Result<()> {
    use forge_harness::session::approvals::store::PermissionStore;

    let root = tempfile::tempdir()?;
    let path = root.path().join("permissions.toml");
    std::fs::write(
        &path,
        "# Fixture policy\n[permission.read]\n\"fixture.txt\" = \"deny\"\n",
    )?;

    let mut store = PermissionStore::load(&path, root.path())?;
    store.set_rule_list(&[("read".into(), "notes.txt".into(), PermissionDecision::Ask)])?;
    let persisted = std::fs::read_to_string(path)?;
    assert!(persisted.starts_with("# Fixture policy\n"));
    assert!(persisted.contains("fixture.txt"));
    assert!(persisted.contains("notes.txt"));
    Ok(())
}

#[test]
fn ignores_the_legacy_json_policy() -> forge_harness::error::Result<()> {
    use forge_harness::session::approvals::store::PermissionStore;

    let root = tempfile::tempdir()?;
    let path = root.path().join("permissions.toml");
    let legacy = path.with_extension("json");
    let source = r#"{"permission":{"read":{"*":"deny"}}}"#;
    std::fs::write(&legacy, source)?;
    let store = PermissionStore::load(&path, root.path())?;
    assert_eq!(store.compiled().document, default_permission_document());
    assert_eq!(std::fs::read_to_string(legacy)?, source);
    Ok(())
}
