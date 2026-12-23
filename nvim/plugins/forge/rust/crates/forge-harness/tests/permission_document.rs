use forge_harness::session::ApprovalMode;
use forge_harness::session::approvals::document::{
    PermissionDecision, default_permission_document, serialize_permission_document,
    set_permission_rule,
};
use forge_harness::session::provider::ProviderLaunch;
use forge_harness::session::state::{HarnessBroker, InitializeRequest};
use forge_protocol::RpcRequest;

#[derive(serde::Serialize)]
struct SavePermissions<'a> {
    source: &'a str,
}
impl RpcRequest for SavePermissions<'_> {
    const METHOD: &'static str = "permissions.document.save";
    type Response = forge_harness::protocol::settings::PermissionDocument;
}

fn broker_fixture() -> (tempfile::TempDir, HarnessBroker) {
    let temporary = tempfile::tempdir().unwrap();
    let workspace = temporary.path().join("workspace");
    std::fs::create_dir_all(&workspace).unwrap();
    let broker = HarnessBroker::initialize(
        forge_test::provider::catalog(),
        InitializeRequest {
            background: false,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            source_locations: Default::default(),
            data_root: temporary.path().join("data").to_string_lossy().into_owned(),
            permission_file: Some(
                temporary
                    .path()
                    .join("permissions.toml")
                    .to_string_lossy()
                    .into_owned(),
            ),
            workspace: workspace.to_string_lossy().into_owned(),
            client_id: "permission-test".into(),
            provider: ProviderLaunch {
                kind: forge_test::provider::catalog()
                    .nonselectable_id()
                    .expect("registry fixture"),
                command: vec!["mock".into()],
            },
            model: "mock".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
        },
    )
    .unwrap();
    (temporary, broker)
}

#[tokio::test]
async fn opens_validates_and_atomically_replaces_the_permission_document()
-> forge_harness::error::Result<()> {
    let (temporary, mut broker) = broker_fixture();
    assert_eq!(
        broker.snapshot().unwrap().session.approval_mode,
        ApprovalMode::Ask
    );

    let opened = broker
        .dispatch(forge_harness::protocol::settings::OpenPermissions {}.into_request(1)?)
        .await;
    assert!(opened.response.error().is_none());

    let mut document = default_permission_document();
    set_permission_rule(&mut document, "bash", "git *", PermissionDecision::Allow)?;
    set_permission_rule(
        &mut document,
        "bash",
        "git commit *",
        PermissionDecision::Deny,
    )?;
    let source = serialize_permission_document(&document)?;
    let saved = broker
        .dispatch(SavePermissions { source: &source }.into_request(2)?)
        .await;
    assert!(saved.response.error().is_none());

    let invalid = broker
        .dispatch(
            SavePermissions {
                source: r#"{"permission":{"read":{"*":"deny"}}}"#,
            }
            .into_request(3)?,
        )
        .await;
    assert!(invalid.response.error().is_some());
    let persisted = std::fs::read_to_string(temporary.path().join("permissions.toml")).unwrap();
    assert_eq!(
        forge_harness::session::approvals::document::parse_permission_document(&persisted)?,
        document
    );
    Ok(())
}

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
