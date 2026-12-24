use forge_checks::{
    CheckCategory, CheckConfig,
    adapter::{AdapterConfig, ScriptAdapterConfig},
    explicit::{Definition, definitions},
    spec::{Action, Check, Command},
};
use std::collections::BTreeMap;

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

/// Ignore old JSON files and report errors in the supported document.
#[test]
fn check_document_reads_only_toml() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    let legacy = root.join(".forge.json");
    let dedicated_json = root.join(".forge/checks.json");
    let old = r#"{"checks":[{"name":"old","builtin":"rust-nextest"}]}"#;
    std::fs::write(&legacy, old)?;
    std::fs::write(&dedicated_json, old)?;
    let load = || forge_checks::config::read_document(root).and_then(|doc| definitions(&doc));
    assert!(load()?.is_empty());

    let path = root.join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::write(&path, "[[checks]]\nname='unit'\nbuiltin='rust-nextest'")?;
    assert_eq!(load()?[0].name(), "unit");
    std::fs::write(&path, "checks = []")?;
    assert!(load()?.is_empty());
    std::fs::write(&path, "{")?;
    assert!(load().unwrap_err().to_string().contains(".forge/checks.toml"));
    assert_eq!(std::fs::read_to_string(legacy)?, old);
    assert_eq!(std::fs::read_to_string(dedicated_json)?, old);
    Ok(())
}

#[test]
fn check_document_rejects_legacy_definitions_in_toml() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    let path = root.join(forge_checks::config::CHECK_CONFIG_PATH);
    for (source, diagnostic) in [
        ("[checks.cargo]\nbuiltin = 'rust-build'\n", "checks must be a list"),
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
        check_file(vec![Definition::for_builtin(
            "shared",
            Builtin::RustNextest,
        )?])?,
    )?;
    std::fs::create_dir(shared.path().join("checks"))?;
    std::fs::write(shared.path().join("checks/sample.nu"), "print 'shared'")?;
    std::os::unix::fs::symlink(shared.path(), workspace.path().join(".forge"))?;

    let snapshot = ConfigSnapshot::load(workspace.path())?;
    assert_eq!(snapshot.explicit.unwrap()[0].name(), "shared");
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

fn adapter(category: CheckCategory, config: AdapterConfig) -> Check {
    Check {
        enabled: true,
        trigger: Default::default(),
        action: Action {
            category: Some(category),
            adapter: Some(config),
            command: None,
            directory: ".".into(),
            label: None,
            inputs: None,
            input: false,
            edits_sources: false,
            after: vec![],
        },
    }
}

fn script() -> AdapterConfig {
    AdapterConfig::Script(ScriptAdapterConfig {
        command: vec!["nu".into(), "tests.nu".into()],
    })
}

pub(super) fn script_checks<const N: usize>(checks: [(&str, CheckCategory); N]) -> CheckConfig {
    let checks = checks.map(|(name, category)| (name.to_owned(), adapter(category, script())));
    CheckConfig::try_from(BTreeMap::from(checks)).unwrap()
}

#[test]
fn adapter_configuration_errors_name_the_check_and_original_cause() {
    for (category, options, cause) in [
        (
            CheckCategory::Test,
            AdapterConfig::Script(ScriptAdapterConfig { command: vec![] }),
            "script command requires a nonempty executable",
        ),
        (
            CheckCategory::Format,
            AdapterConfig::RustNextest(Default::default()),
            "rust_nextest requires the test category",
        ),
        (
            CheckCategory::Build,
            AdapterConfig::RustFormat(Default::default()),
            "rust_format requires the format category",
        ),
    ] {
        let checks = BTreeMap::from([("unit".to_owned(), adapter(category, options))]);
        let message = CheckConfig::try_from(checks).unwrap_err().to_string();
        assert!(message.contains("unit: invalid adapter:"), "{message}");
        assert!(message.contains(cause), "{message}");
        assert!(message.contains("check_definition_list"), "{message}");
    }
}

#[test]
fn adapters_reject_ambiguous_or_category_incompatible_configuration() {
    let base = adapter(CheckCategory::Test, script());
    for action in [
        Action {
            command: Some(Command::Arguments(vec!["other".into()])),
            ..base.action.clone()
        },
        Action {
            input: true,
            ..base.action.clone()
        },
        Action {
            inputs: Some(BTreeMap::new()),
            ..base.action.clone()
        },
        Action {
            edits_sources: true,
            ..base.action.clone()
        },
        Action {
            category: Some(CheckCategory::Custom),
            ..base.action.clone()
        },
    ] {
        let check = Check {
            action,
            ..base.clone()
        };
        assert!(CheckConfig::try_from(BTreeMap::from([("unit".to_owned(), check)])).is_err());
    }
}
