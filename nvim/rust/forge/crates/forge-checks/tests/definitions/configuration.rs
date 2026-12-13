use forge_checks::{CheckConfig, CheckDefinition, ConfigSnapshot};

/// Prefer the dedicated file, including an explicit empty list, and surface parse errors.
#[test]
fn check_document_prefers_dedicated_file_over_legacy_settings() -> anyhow::Result<()> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    std::fs::write(
        root.join(".forge.json"),
        r#"{"checks":[{"name":"unit","builtin":"rust-nextest"}]}"#,
    )?;
    assert_eq!(
        forge_checks::config::read_document(root)?["checks"][0]["name"],
        "unit"
    );

    std::fs::create_dir(root.join(".forge"))?;
    let path = root.join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::write(&path, r#"{"checks":[]}"#)?;
    assert_eq!(
        forge_checks::config::read_document(root)?["checks"],
        serde_json::json!([])
    );
    std::fs::write(&path, "{")?;
    let error = forge_checks::config::read_document(root).unwrap_err();
    assert!(error.to_string().contains(".forge/checks.json"));
    Ok(())
}

/// Read shared definitions and helper digests through `.forge`, but not through nested links.
#[cfg(unix)]
#[test]
fn check_document_reads_a_linked_forge_directory() -> anyhow::Result<()> {
    let workspace = tempfile::tempdir()?;
    let shared = tempfile::tempdir()?;
    let config = shared.path().join("checks.json");
    std::fs::write(
        &config,
        r#"{"checks":[{"name":"shared","builtin":"rust-nextest"}]}"#,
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

/// Preserve authored preparation policy inside the custom operation and reject obsolete records.
#[test]
fn custom_preparation_policy_round_trips_in_the_runner() {
    for prepare in [false, true] {
        let authored = serde_json::json!({"custom":{"action":{
            "category":"custom", "command":["unused"], "prepare":prepare
        }}});
        let config: CheckConfig = serde_json::from_value(authored).unwrap();
        let operation = config.definitions[0].runner.command().unwrap();
        assert_eq!(operation.prepare, prepare);
        assert_eq!(
            operation.purpose(),
            if prepare {
                forge_checks::CheckPurpose::Prepare
            } else {
                forge_checks::CheckPurpose::Verify
            }
        );
        let encoded = serde_json::to_value(&config).unwrap();
        assert_eq!(
            encoded["custom"]["action"]["prepare"]
                .as_bool()
                .unwrap_or(false),
            prepare
        );
        let restored: CheckConfig = serde_json::from_value(encoded).unwrap();
        assert_eq!(restored, config);
        let definition = serde_json::to_value(&config.definitions[0]).unwrap();
        assert!(definition.get("purpose").is_none());
        assert_eq!(definition["runner"]["command"]["prepare"], prepare);
        let mut obsolete = definition.clone();
        obsolete["purpose"] = "verify".into();
        assert!(serde_json::from_value::<CheckDefinition>(obsolete).is_err());
        let mut incomplete = definition;
        incomplete["runner"]["command"]
            .as_object_mut()
            .unwrap()
            .remove("prepare");
        assert!(serde_json::from_value::<CheckDefinition>(incomplete).is_err());
    }
}

/// Saving an edit must keep disabled checks, trigger exclusions and command argument boundaries.
#[test]
fn saving_reordered_definitions_preserves_authored_settings() -> anyhow::Result<()> {
    let authored = serde_json::json!({
        "adapter": {"trigger":{}, "action":{"category":"test","adapter":{"script":{"command":["nu","unit.nu"]}}}},
        "direct": {"trigger":{}, "action":{"category":"custom","command":["unused","two words"]}},
        "shell": {
            "enabled":false,
            "trigger":{"auto":true,"paths":["src/**"],"exclude":["src/fixtures/**"]},
            "action":{"category":"custom","command":"echo hello","directory":"src",
                "label":"Shell","after":["adapter"],"prepare":true}
        }
    });
    let mut config: CheckConfig = serde_json::from_value(authored.clone())?;
    config.validate_selection(&["shell".into()])?;
    assert!(config.validate_selection(&["missing".into()]).is_err());
    config.definitions.reverse();
    let encoded = serde_json::to_string(&config)?;
    assert!(encoded.starts_with(r#"{"adapter":"#));
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&encoded)?,
        authored
    );
    Ok(())
}

/// Preserve the adapter's rejection cause through Serde's configuration boundary.
#[test]
fn adapter_configuration_errors_name_the_check_and_original_cause() {
    for (category, options, cause) in [
        (
            "test",
            serde_json::json!({"script":{"command":[]}}),
            "script command requires a nonempty executable",
        ),
        (
            "format",
            serde_json::json!({"rust_nextest":{}}),
            "rust_nextest requires the test category",
        ),
        (
            "build",
            serde_json::json!({"rust_format":{}}),
            "rust_format requires the format category",
        ),
    ] {
        let value = serde_json::json!({"unit":{"action":{"category":category,"adapter":options}}});
        let message = serde_json::from_value::<CheckConfig>(value)
            .unwrap_err()
            .to_string();
        assert!(message.contains("unit: invalid adapter:"), "{message}");
        assert!(message.contains(cause), "{message}");
        assert!(message.contains("check_definition_list"), "{message}");
    }
}

/// Preserve legacy configuration when reporting the required upgrade.
#[test]
fn legacy_checks_are_rejected_without_rewriting_the_file() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let path = root.path().join(".forge.json");
    for source in [
        r#"{"checks":{"unit":{"action":{"command":["unit"]}}}}"#,
        r#"{"checks":{"compiler":{"action":{"category":"check","command":["compiler"]}}}}"#,
        r#"{"checks":{"legacy":{"action":{"category":"custom","command":["script"],"input":true}}}}"#,
    ] {
        std::fs::write(&path, source)?;
        let error = ConfigSnapshot::load(root.path()).unwrap_err();
        let message = format!("{error:#}");
        assert!(message.contains("checks_format_outdated"), "{message}");
        assert!(message.contains("Recreate"), "{message}");
        assert_eq!(std::fs::read_to_string(&path)?, source);
    }
    Ok(())
}

/// Create a configured test adapter at the external configuration boundary.
fn adapter() -> serde_json::Value {
    serde_json::json!({"unit":{"action":{"category":"test","adapter":{"script":{"command":["nu","tests.nu"]}}}}})
}

#[test]
fn adapters_reject_ambiguous_or_category_incompatible_configuration() {
    let schema = serde_json::to_value(schemars::schema_for!(CheckConfig)).unwrap();
    let action = &schema["$defs"]["Action"];
    assert!(
        action["required"]
            .as_array()
            .unwrap()
            .contains(&serde_json::json!("category"))
    );
    assert!(action["properties"].get("input").is_none());
    for (field, value) in [
        ("command", serde_json::json!(["other"])),
        ("input", serde_json::json!(true)),
        ("inputs", serde_json::json!({})),
        ("prepare", serde_json::json!(true)),
        ("category", serde_json::json!("custom")),
    ] {
        let mut config = adapter();
        config["unit"]["action"][field] = value;
        assert!(
            serde_json::from_value::<CheckConfig>(config).is_err(),
            "accepted {field}"
        );
    }
}
