mod configuration;
mod discovery;
mod selection;

use anyhow::Result;
use forge_checks::explicit::{
    CaseAddress, Definition, Invocation, Operation, OutdatedChecksFormat, Selector, definitions,
};
use forge_checks::{
    CheckCategory,
    adapter::{AdapterConfig, RustNextestOptions, ScriptAdapterConfig},
};
use std::path::Path;

use serde_json::json;

/// Preserve the ordered setup recipe and reject invalid executables and directories.
#[test]
fn before_commands_round_trip_and_validate() -> Result<()> {
    let document = json!({
        "name": "core-vitest",
        "directory": "packages/core",
        "builtin": "vitest",
        "before": [
            {"directory": ".", "argv": ["pnpm", "turbo", "run", "@arcgis/core#build-test-deps"]},
            {"argv": ["pnpm", "verify", "literal argument"]}
        ]
    });
    let definition: Definition = serde_json::from_value(document.clone())?;
    assert_eq!(serde_json::to_value(definition)?, document);

    for invalid in [
        json!({"argv": []}),
        json!({"directory": "../outside", "argv": ["pnpm"]}),
        json!({"argv": ["pnpm", "\0"]}),
    ] {
        let mut invalid_document = document.clone();
        invalid_document["before"][0] = invalid;
        let error = serde_json::from_value::<Definition>(invalid_document).unwrap_err();
        assert!(error.to_string().contains("core-vitest: before step 1"));
    }
    Ok(())
}

/// Resolve the builtin default without writing it into the saved definition.
#[test]
fn serial_group_round_trips_for_commands_and_builtins() -> Result<()> {
    for (mut value, default_group) in [
        (
            json!({"name":"tests", "builtin":"rust-nextest"}),
            Some("cargo"),
        ),
        (json!({"name":"tests", "builtin":"vitest"}), None),
        (
            json!({"name":"build", "command":{"type":"build", "run":{"select":[
                {"type":"all","argv":["cargo","build"]}
            ]}}}),
            None,
        ),
    ] {
        let definition: Definition = serde_json::from_value(value.clone())?;
        assert_eq!(definition.serial_group(), default_group);
        assert_eq!(serde_json::to_value(definition)?, value);

        value["serial_group"] = json!("custom");
        let definition: Definition = serde_json::from_value(value.clone())?;
        assert_eq!(definition.serial_group(), Some("custom"));
        assert_eq!(serde_json::to_value(definition)?, value);
        value["serial_group"] = json!(" ");
        assert!(serde_json::from_value::<Definition>(value).is_err());
    }
    Ok(())
}

/// Advertise only selectors the Vitest builtin will admit.
#[test]
fn vitest_accepts_all_file_and_exact_case_runs() -> Result<()> {
    let definition: Definition = serde_json::from_value(json!({
        "name": "core-vitest",
        "directory": "packages/core",
        "builtin": "vitest"
    }))?;
    let mut request = Invocation {
        check: "core-vitest".into(),
        operation: Operation::Run,
        select: Selector::All,
    };
    assert!(definition.validate_invocation(&request).is_ok());
    request.select = Selector::File {
        path: "packages/core/two words.spec.ts".into(),
    };
    assert!(definition.validate_invocation(&request).is_ok());
    request.select = Selector::Filter {
        filter: "case name".into(),
    };
    assert!(definition.validate_invocation(&request).is_err());
    request.select = Selector::Case(CaseAddress::Ids {
        ids: vec!["case:one".into(), "case:two".into()],
    });
    assert!(definition.validate_invocation(&request).is_ok());
    assert_eq!(
        definition.capabilities()["run"],
        json!([
            {"type":"all", "fields":[]},
            {"type":"file", "fields":["path"]},
            {"type":"case", "fields":["ids"]}
        ])
    );
    Ok(())
}

#[test]
fn rejects_old_maps_and_distinguishes_empty_lists() -> Result<()> {
    let error = definitions(&json!({"checks":{}})).unwrap_err();
    assert!(error.is::<OutdatedChecksFormat>());
    assert!(definitions(&json!({"checks":[]}))?.is_empty());
    assert!(definitions(&json!({}))?.is_empty());
    Ok(())
}

#[test]
fn case_address_accepts_file_and_name_but_rejects_a_conflicting_id() -> Result<()> {
    let both = json!({"check":"tests","operation":"run","select":{
        "type":"case","id":"case-id","path":"test.rs","name":"case"
    }});
    assert!(serde_json::from_value::<Invocation>(both).is_err());
    let exact: Invocation = serde_json::from_value(json!({
        "check":"tests","operation":"run",
        "select":{"type":"case","path":"test.rs","name":"case"}
    }))?;
    assert!(matches!(
        exact.select,
        Selector::Case(CaseAddress::InFile { .. })
    ));
    Ok(())
}

#[test]
fn format_check_requires_a_file_selector_and_does_not_imply_fix() -> Result<()> {
    let missing_file = json!({"checks":[{"name":"format","command":{"type":"format","check":{
        "select":[{"type":"all","argv":["formatter","--check"]}]
    }}}]});
    assert!(
        format!("{:#}", definitions(&missing_file).unwrap_err()).contains("missing file selector")
    );
    let command = json!({"checks":[{"name":"format","command":{"type":"format","check":{
        "select":[{"type":"all","argv":["formatter","--check"]},
                  {"type":"file","argv":["formatter","--check","{path}"]}]
    }}}]});
    let definition = definitions(&command)?.pop().unwrap();
    assert!(
        definition
            .validate_invocation(&Invocation {
                check: "format".into(),
                operation: Operation::Fix,
                select: Selector::All,
            })
            .is_err()
    );
    Ok(())
}

#[test]
fn checks_capabilities_and_keeps_paths_as_one_argument() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join("two words"), "")?;
    let config = definitions(
        &json!({"checks":[{"name":"tests","command":{"type":"test","run":{
            "select":[{"type":"all","argv":["tool"]},{"type":"file","argv":["tool","--","{path}"]}]
        }}}]}),
    )?;
    let definition = &config[0];
    let mut request = Invocation {
        check: "tests".into(),
        operation: Operation::Run,
        select: Selector::File {
            path: "two words".into(),
        },
    };
    let operation = definition.bind(root.path(), &request)?.unwrap();
    let args = operation.args.unwrap();
    assert_eq!(args[0], "--");
    assert_eq!(Path::new(&args[1]).file_name().unwrap(), "two words");
    request.select = Selector::Case(CaseAddress::Ids {
        ids: vec!["unknown".into()],
    });
    assert!(definition.bind(root.path(), &request).is_err());
    Ok(())
}

#[test]
fn case_ids_and_check_specific_filters_bind_literal_arguments() -> Result<()> {
    let declaration = json!({"checks":[{"name":"tests","command":{"type":"test","run":{
        "select":[{"type":"all","argv":["tool"]},{"type":"file","argv":["tool","{path}"]},
                  {"type":"case","argv":["tool","{ids}"]},
                  {"type":"filter","argv":["tool","--filter","{filter}"],"description":"Match spec paths."}]
    }}}]});
    let definition = definitions(&declaration)?.pop().unwrap();
    let info = definition.capabilities();
    assert_eq!(info["run"][3]["description"], "Match spec paths.");
    let args = |select| -> Result<_> {
        let request =
            serde_json::from_value(json!({"check":"tests","operation":"run","select":select}))?;
        Ok(definition
            .bind(Path::new("."), &request)?
            .unwrap()
            .args
            .unwrap())
    };
    assert_eq!(
        args(json!({"type":"case","ids":["a test","b"]}))?,
        ["a test", "b"]
    );
    assert_eq!(
        args(json!({"type":"filter","filter":"some path"}))?,
        ["--filter", "some path"]
    );
    assert!(args(json!({"type":"case","ids":[]})).is_err());
    assert!(args(json!({"type":"filter","filter":"  "})).is_err());
    let mut missing = declaration;
    missing["checks"][0]["command"]["run"]["select"][3]
        .as_object_mut()
        .unwrap()
        .remove("description");
    assert!(definitions(&missing).is_err());
    Ok(())
}

#[test]
fn script_launchers_reject_empty_programs_and_nul_arguments() {
    for command in [
        vec![],
        vec![" ".into()],
        vec!["nu".into(), "bad\0argument".into()],
    ] {
        let script = AdapterConfig::Script(ScriptAdapterConfig { command });
        assert_eq!(
            script
                .validate(CheckCategory::Test)
                .unwrap_err()
                .to_string(),
            "adapter protocol error: script command requires a nonempty executable and NUL-free arguments"
        );
    }
}

#[test]
fn nextest_rejects_incompatible_categories_and_invalid_target_patterns() {
    let defaults = AdapterConfig::RustNextest(RustNextestOptions::default());
    defaults.validate(CheckCategory::Test).unwrap();
    assert_eq!(
        defaults
            .validate(CheckCategory::Build)
            .unwrap_err()
            .to_string(),
        "adapter protocol error: rust_nextest requires the test category"
    );
    let invalid = AdapterConfig::RustNextest(RustNextestOptions {
        cargo_args: vec!["--bin=[".into()],
        ..Default::default()
    });
    assert!(
        invalid
            .validate(CheckCategory::Test)
            .unwrap_err()
            .to_string()
            .contains("invalid --bin target pattern")
    );
}

/// Preview explicit invocations in plan order and preserve the selected operation's diagnostic.
#[test]
fn explicit_preview_uses_the_configured_selector_contract() -> Result<()> {
    let definitions: Vec<Definition> = serde_json::from_value(json!([
        {"name":"rust", "builtin":"rust-nextest"},
        {"name":"web", "builtin":"vitest"}
    ]))?;
    let mut requests = ["web", "rust"].map(|name| Invocation {
        check: name.into(),
        operation: Operation::Run,
        select: Selector::All,
    });
    let preview = forge_checks::preview::explicit(&definitions, &requests)?;
    assert_eq!(
        preview
            .iter()
            .map(|check| check.id.as_str())
            .collect::<Vec<_>>(),
        ["web", "rust"]
    );
    assert!(preview.iter().all(|check| check.selected && !check.pending));
    assert_eq!(preview[1].command, "rust-nextest");
    requests[0].check = "missing".into();
    assert_eq!(
        forge_checks::preview::explicit(&definitions, &requests)
            .unwrap_err()
            .to_string(),
        "unknown planned check: missing"
    );
    Ok(())
}
