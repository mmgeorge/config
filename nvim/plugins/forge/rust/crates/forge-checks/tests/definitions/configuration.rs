use forge_checks::explicit::{Definition, definitions};

fn check_file<T: serde::Serialize>(checks: Vec<T>) -> forge_checks::error::Result<Vec<u8>> {
    #[derive(serde::Serialize)]
    struct Project<T> {
        checks: Vec<T>,
    }
    let source = toml::to_string(&Project { checks }).map_err(std::io::Error::other)?;
    Ok(source.into_bytes())
}

/// Exercise the saved configuration reader, including validation of each named entry.
pub(super) fn read_definition(
    check: impl serde::Serialize,
) -> forge_checks::error::Result<Definition> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    std::fs::write(
        root.join(forge_checks::config::CHECK_CONFIG_PATH),
        check_file(vec![check])?,
    )?;
    let document = forge_checks::config::read_document(root)?;
    Ok(definitions(&document)?.remove(0))
}

/// Read a builtin check that sets no other fields.
pub(super) fn builtin_check(
    name: &'static str,
    builtin: forge_checks::explicit::Builtin,
) -> forge_checks::error::Result<Definition> {
    #[derive(serde::Serialize)]
    struct ProjectCheck {
        name: &'static str,
        builtin: forge_checks::explicit::Builtin,
    }
    read_definition(ProjectCheck { name, builtin })
}

/// Report errors in the supported document.
#[test]
fn check_document_reads_toml() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    let load = || forge_checks::config::read_document(root).and_then(|doc| definitions(&doc));
    assert!(load()?.is_empty());

    let path = root.join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::write(&path, "[[checks]]\nname='unit'\nbuiltin='rust-nextest'")?;
    assert_eq!(load()?[0].name(), "unit");
    std::fs::write(&path, "checks = []")?;
    assert!(load()?.is_empty());
    std::fs::write(&path, "{")?;
    assert!(
        load()
            .unwrap_err()
            .to_string()
            .contains(".forge/checks.toml")
    );
    Ok(())
}

#[test]
fn check_document_rejects_legacy_definitions_in_toml() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    let path = root.join(forge_checks::config::CHECK_CONFIG_PATH);
    for (source, diagnostic) in [
        (
            "[checks.cargo]\nbuiltin = 'rust-build'\n",
            "checks must be a list",
        ),
        (
            "[[checks]]\nname = 'unit'\nbuiltin = 'rust-nextest'\nignore = true\n",
            "unknown field `ignore`",
        ),
    ] {
        std::fs::write(&path, source)?;
        let document = forge_checks::config::read_document(root)?;
        let message = definitions(&document).unwrap_err().to_string();
        assert!(message.contains(diagnostic), "{message}");
    }
    Ok(())
}

/// Read shared definitions and helper digests through `.forge`, but not through nested links.
#[cfg(unix)]
#[test]
fn check_document_reads_a_linked_forge_directory() -> forge_checks::error::Result<()> {
    use forge_checks::{ConfigSnapshot, explicit::Builtin};

    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let config = shared.path().join("checks.toml");
    std::fs::write(
        &config,
        check_file(vec![builtin_check("shared", Builtin::RustNextest)?])?,
    )?;
    std::fs::create_dir(shared.path().join("checks"))?;
    std::fs::write(shared.path().join("checks/sample.nu"), "print 'shared'")?;
    std::os::unix::fs::symlink(shared.path(), workspace.path().join(".forge"))?;

    let snapshot = ConfigSnapshot::load(workspace.path())?;
    assert_eq!(snapshot.definitions[0].name(), "shared");
    assert!(
        snapshot
            .helper_digest
            .contains_key(".forge/checks/sample.nu")
    );
    std::os::unix::fs::symlink(config, shared.path().join("checks/linked.nu"))?;
    let error = ConfigSnapshot::load(workspace.path()).unwrap_err();
    assert!(error.to_string().contains("symlinks"));
    Ok(())
}
