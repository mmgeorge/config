use super::configuration::script_checks;
use anyhow::Result;
use forge_checks::invocation::{resolve, validate};
use forge_checks::{CheckCategory, CheckInput, CheckInputType, CheckNames, CheckOperation};
use std::{collections::BTreeMap, path::Path};

/// Expand complete argv bindings while preserving shell metacharacters as literal values.
#[test]
fn custom_inputs_preserve_argument_boundaries_and_reject_shell_bindings() -> Result<()> {
    let mut operation = CheckOperation {
        command: "tool".into(),
        args: Some(vec!["{values}".into(), "prefix-{values}".into()]),
        prepare: false,
        inputs: Some(
            [(
                "values".into(),
                CheckInput {
                    kind: CheckInputType::Array,
                    description: "Literal values".into(),
                    required: true,
                    default: None,
                    source: None,
                },
            )]
            .into(),
        ),
    };
    let selection = CheckSelection::Inputs {
        inputs: BTreeMap::from([(
            "values".into(),
            serde_json::to_value((
                "with spaces",
                "$(never-execute); \"quoted\" & literal",
                42,
                true,
            ))?,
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

/// Automatic inclusions cannot expand the set of checks allowed to modify source.
#[test]
fn preparation_rejects_implicit_targets() {
    #[derive(serde::Serialize)]
    struct Preparation {
        apply: bool,
        all: bool,
        ids: Vec<&'static str>,
        include: Vec<&'static str>,
    }
    for request in [
        Preparation {
            apply: true,
            all: true,
            ids: vec![],
            include: vec![],
        },
        Preparation {
            apply: true,
            all: false,
            ids: vec![],
            include: vec!["format"],
        },
        Preparation {
            apply: true,
            all: false,
            ids: vec!["format"],
            include: vec!["lint"],
        },
    ] {
        assert!(
            serde_json::from_value::<RunRequest>(serde_json::to_value(request).unwrap()).is_err()
        );
    }
}

use forge_checks::{CheckRunRequest, CheckSelection, RunRequest, SelectedChecks};

fn run(check: &str) -> CheckRunRequest {
    CheckRunRequest {
        check: CheckNames::One(check.into()),
        apply: false,
        all: false,
        inputs: None,
        tests: None,
        paths: None,
    }
}

/// Preparation applies only to the explicitly selected checks.
#[test]
fn apply_does_not_select_every_check() {
    let request = RunRequest::try_from(CheckRunRequest {
        check: CheckNames::Many(vec!["format".into(), "lint".into()]),
        apply: true,
        all: true,
        inputs: None,
        tests: None,
        paths: None,
    })
    .unwrap();
    assert!(!request.is_all());
    assert_eq!(request.purpose, forge_checks::CheckPurpose::Prepare);
    assert_eq!(request.selections.len(), 2);
    assert!(
        request
            .selections
            .values()
            .all(|selection| *selection == CheckSelection::All)
    );
}

/// Validate the entire selected set before any adapter receives incompatible selectors.
#[test]
fn paths_are_normalized_and_category_checked_for_every_selected_check() {
    let config = script_checks([
        ("compiler", CheckCategory::TypeCheck),
        ("unit", CheckCategory::Test),
    ]);
    let request = RunRequest::try_from(CheckRunRequest {
        paths: Some(vec![
            "src/b.rs".into(),
            "src/a.rs".into(),
            "src/a.rs".into(),
        ]),
        ..run("compiler")
    })
    .unwrap();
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
    for incompatible in [
        CheckRunRequest {
            check: CheckNames::Many(vec!["compiler".into(), "unit".into()]),
            paths: Some(vec!["src/a.rs".into()]),
            ..run("compiler")
        },
        CheckRunRequest {
            tests: Some(Default::default()),
            ..run("compiler")
        },
    ] {
        let request = RunRequest::try_from(incompatible).unwrap();
        assert!(
            request
                .selections(&config, &forge_checks::ChangeInventory::Untracked)
                .is_err()
        );
    }
    assert!(
        RunRequest::try_from(CheckRunRequest {
            all: true,
            paths: Some(vec![]),
            ..run("compiler")
        })
        .is_err()
    );
}

/// Preserve opaque IDs while deriving implicit affected-path selections without widening emptiness.
#[test]
fn adapter_ids_and_implicit_affected_paths_keep_distinct_empty_semantics() {
    let config = script_checks([("unit", CheckCategory::Test)]);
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
    let request = CheckRunRequest {
        tests: Some(Default::default()),
        ..run("unit")
    };
    let resolved = RunRequest::try_from(request.clone()).unwrap();
    let CheckSelection::Tests { tests } = &resolved.selections["unit"] else {
        panic!("missing explicit test selection")
    };
    assert!(tests.is_all());
    assert!(!resolved.selections["unit"].empty());
    assert!(
        RunRequest::try_from(CheckRunRequest {
            all: true,
            ..request.clone()
        })
        .is_err()
    );
    assert!(
        RunRequest::try_from(CheckRunRequest {
            inputs: Some(BTreeMap::new()),
            ..request
        })
        .is_err()
    );
}
