use anyhow::Result;
use forge_checks::invocation::{resolve, validate};
use std::{collections::BTreeMap, path::Path};

/// Expand complete argv bindings while preserving shell metacharacters as literal values.
#[test]
fn custom_inputs_preserve_argument_boundaries_and_reject_shell_bindings() -> Result<()> {
    let config: CheckConfig = serde_json::from_value(serde_json::json!({
        "custom": {"action": {
            "category": "custom", "command": ["tool", "{values}", "prefix-{values}"],
            "inputs": {"values": {"type": "array", "description": "Literal values", "required": true}}
        }}
    }))?;
    let mut operation = config.definitions[0].runner.command().unwrap().clone();
    let selection = CheckSelection::Inputs {
        inputs: BTreeMap::from([(
            "values".into(),
            serde_json::json!([
                "with spaces",
                "$(never-execute); \"quoted\" & literal",
                42,
                true
            ]),
        )]),
    };
    let resolved = resolve(Path::new("."), ".", &operation, &selection, &[])?;
    assert_eq!(resolved.len(), 1);
    assert_eq!(
        resolved[0].args,
        [
            "with spaces",
            "$(never-execute); \"quoted\" & literal",
            "42",
            "true",
            "prefix-{values}"
        ]
    );
    operation.args = None;
    let error = validate(&operation).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("shell commands cannot bind named inputs")
    );
    Ok(())
}

use forge_checks::{CheckConfig, CheckRunRequest, CheckSelection, RunRequest, SelectedChecks};

/// Preserve the requested operation through public selection and owner receipt encoding.
#[test]
fn apply_round_trips_without_selecting_every_check() {
    let request: CheckRunRequest = serde_json::from_value(serde_json::json!({
        "check":["format","lint"], "apply":true, "all":true
    }))
    .unwrap();
    let request = RunRequest::try_from(request).unwrap();
    assert!(!request.is_all());
    assert_eq!(request.purpose, forge_checks::CheckPurpose::Prepare);
    assert_eq!(request.selections.len(), 2);
    assert!(
        request
            .selections
            .values()
            .all(|selection| *selection == CheckSelection::All)
    );
    let encoded = serde_json::to_value(&request).unwrap();
    let restored: RunRequest = serde_json::from_value(encoded).unwrap();
    assert_eq!(restored.purpose, forge_checks::CheckPurpose::Prepare);
    assert_eq!(restored.ids, request.ids);
    assert_eq!(restored.selections, request.selections);
    for invalid in [
        serde_json::json!({"apply":true,"all":true}),
        serde_json::json!({"apply":true,"include":["format"]}),
        serde_json::json!({"apply":true,"ids":["format"],"include":["lint"]}),
    ] {
        assert!(serde_json::from_value::<RunRequest>(invalid).is_err());
    }
}

/// Validate the entire selected set before any adapter receives incompatible selectors.
#[test]
fn paths_are_normalized_and_category_checked_for_every_selected_check() {
    let config: CheckConfig = serde_json::from_value(serde_json::json!({
        "compiler":{"action":{"category":"typecheck","adapter":{"script":{"command":["nu","compiler.nu"]}}}},
        "unit":{"action":{"category":"test","adapter":{"script":{"command":["nu","test.nu"]}}}}
    })).unwrap();
    let request: CheckRunRequest = serde_json::from_value(
        serde_json::json!({"check":"compiler","paths":["src/b.rs","src/a.rs","src/a.rs"]}),
    )
    .unwrap();
    let request = RunRequest::try_from(request).unwrap();
    let selected = request
        .selections(&config, &forge_checks::ChangeInventory::Untracked)
        .unwrap();
    assert_eq!(
        selected["compiler"],
        CheckSelection::Paths {
            paths: forge_checks::adapter::PathSelection {
                paths: vec!["src/a.rs".into(), "src/b.rs".into()]
            }
        }
    );
    for value in [
        serde_json::json!({"check":["compiler","unit"],"paths":["src/a.rs"]}),
        serde_json::json!({"check":"compiler","tests":{}}),
    ] {
        let request =
            RunRequest::try_from(serde_json::from_value::<CheckRunRequest>(value).unwrap())
                .unwrap();
        assert!(
            request
                .selections(&config, &forge_checks::ChangeInventory::Untracked)
                .is_err()
        );
    }
    let request = RunRequest::try_from(
        serde_json::from_value::<CheckRunRequest>(
            serde_json::json!({"check":"compiler","paths":[],"all":true}),
        )
        .unwrap(),
    );
    assert!(request.is_err());
}

/// Preserve opaque IDs while deriving implicit affected-path selections without widening emptiness.
#[test]
fn adapter_ids_and_implicit_affected_paths_keep_distinct_empty_semantics() {
    let config: CheckConfig = serde_json::from_value(serde_json::json!({
        "unit":{"action":{"category":"test","adapter":{"script":{"command":["nu","tests.nu"]}}}}
    }))
    .unwrap();
    let selection = CheckSelection::Tests {
        tests: forge_checks::adapter::TestSelection {
            ids: vec!["opaque ID".to_owned().try_into().unwrap()],
            affected: Vec::new(),
        },
    };
    let request = RunRequest::Selected(SelectedChecks {
        ids: vec!["unit".into()],
        selections: [("unit".into(), selection.clone())].into(),
        ..Default::default()
    });
    assert_eq!(
        request
            .selections(&config, &forge_checks::ChangeInventory::Known(Vec::new()))
            .unwrap()["unit"],
        selection
    );
    let request = RunRequest::default();
    let empty = request
        .selections(&config, &forge_checks::ChangeInventory::Known(Vec::new()))
        .unwrap();
    assert!(empty["unit"].default_empty());
    let selected = request
        .selections(
            &config,
            &forge_checks::ChangeInventory::Known(vec!["tests/unit.lua".into()]),
        )
        .unwrap();
    assert_eq!(
        selected["unit"],
        CheckSelection::Tests {
            tests: forge_checks::adapter::TestSelection {
                ids: Vec::new(),
                affected: vec!["tests/unit.lua".into()]
            }
        }
    );
    assert!(!selected["unit"].default_empty());
}

#[test]
fn empty_explicit_test_arrays_mean_all_and_conflicts_are_rejected() {
    let request: CheckRunRequest =
        serde_json::from_value(serde_json::json!({"check":"unit","tests":{}})).unwrap();
    let resolved = RunRequest::try_from(request).unwrap();
    let CheckSelection::Tests { tests } = &resolved.selections["unit"] else {
        panic!("missing explicit test selection")
    };
    assert!(tests.is_all());
    assert!(!resolved.selections["unit"].empty());
    for conflicting in [
        serde_json::json!({"check":"unit","tests":{},"all":true}),
        serde_json::json!({"check":"unit","tests":{},"inputs":{}}),
    ] {
        let request: CheckRunRequest = serde_json::from_value(conflicting).unwrap();
        assert!(RunRequest::try_from(request).is_err());
    }
}
