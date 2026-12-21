use forge_checks::{
    CheckCategory, CheckConfig, ConfigSnapshot,
    adapter::{AdapterConfig, ScriptAdapterConfig},
    explicit::{Builtin, Definition, definitions},
    spec::{Action, Check, Command},
};
use std::collections::BTreeMap;

fn check_file<T: serde::Serialize>(checks: Vec<T>) -> forge_checks::error::Result<Vec<u8>> {
    #[derive(serde::Serialize)]
    struct Project<T> {
        checks: Vec<T>,
    }
    Ok(serde_json::to_vec(&Project { checks })?)
}

/// Exercise the saved configuration reader, including validation of each named entry.
pub(super) fn read_definition(
    check: impl serde::Serialize,
) -> forge_checks::error::Result<Definition> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::create_dir(root.join(".forge"))?;
    std::fs::write(
        root.join(".forge/checks.json"),
        check_file(vec![check])?,
    )?;
    let document = forge_checks::config::read_document(root)?;
    Ok(definitions(&document)?.remove(0))
}

/// Prefer the dedicated file, including an explicit empty list, and surface parse errors.
#[test]
fn check_document_prefers_dedicated_file_over_legacy_settings() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    let unit = Definition::for_builtin("unit", Builtin::RustNextest)?;
    std::fs::write(root.join(".forge.json"), check_file(vec![unit.clone()])?)?;
    let load = || forge_checks::config::read_document(root).and_then(|doc| definitions(&doc));
    assert_eq!(load()?, [unit]);

    std::fs::create_dir(root.join(".forge"))?;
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

/// Read shared definitions and helper digests through `.forge`, but not through nested links.
#[cfg(unix)]
#[test]
fn check_document_reads_a_linked_forge_directory() -> forge_checks::error::Result<()> {
    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let config = shared.path().join("checks.json");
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
            prepare: false,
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

/// Preserve legacy configuration when reporting the required upgrade.
#[test]
fn legacy_checks_are_rejected_without_rewriting_the_file() -> forge_checks::error::Result<()> {
    #[derive(serde::Serialize)]
    struct LegacyProject {
        checks: BTreeMap<String, Check>,
    }
    let root = tempfile::tempdir()?;
    let path = root.path().join(".forge.json");
    let original = serde_json::to_vec(&LegacyProject {
        checks: BTreeMap::from([("unit".into(), adapter(CheckCategory::Test, script()))]),
    })?;
    std::fs::write(&path, &original)?;
    let error = ConfigSnapshot::load(root.path()).unwrap_err();
    let message = format!("{error:#}");
    assert!(message.contains("checks_format_outdated"), "{message}");
    assert!(message.contains("Recreate"), "{message}");
    assert_eq!(std::fs::read(path)?, original);
    Ok(())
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
            prepare: true,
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
