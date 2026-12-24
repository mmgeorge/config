use super::configuration::script_checks;
use forge_checks::error::Result;
use forge_checks::invocation::{resolve, validate};
use forge_checks::{
    CheckCategory, CheckInput, CheckInputSource, CheckInputType, CheckOperation,
    CheckSelection, RunRequest, RunRequestWire, SelectedChecks,
};
use std::{collections::BTreeMap, path::Path};

/// Expand complete argv bindings while preserving shell metacharacters as literal values.
#[test]
fn custom_inputs_preserve_argument_boundaries_and_reject_shell_bindings() -> Result<()> {
    let input = |kind, source| CheckInput {
        kind,
        description: "Literal argument".into(),
        required: true,
        default: None,
        source,
    };
    let mut operation = CheckOperation {
        command: "tool".into(),
        args: Some(vec![
            "{values}".into(),
            "{count}".into(),
            "{enabled}".into(),
            "prefix-{values}".into(),
        ]),
        edits_sources: false,
        inputs: Some(BTreeMap::from([
            (
                "values".into(),
                input(CheckInputType::Array, Some(CheckInputSource::ChangedFiles)),
            ),
            ("count".into(), input(CheckInputType::Integer, None)),
            ("enabled".into(), input(CheckInputType::Boolean, None)),
        ])),
    };
    let selection = CheckSelection::Inputs {
        inputs: BTreeMap::from([("count".into(), 42.into()), ("enabled".into(), true.into())]),
    };
    let files = [
        "with spaces".into(),
        "$(never-execute); \"quoted\" & literal".into(),
    ];
    let resolved = resolve(Path::new("."), ".", &operation, &selection, &files)?;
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

/// Saved fix requests must name the checks allowed to edit files.
#[test]
fn fixes_require_explicit_checks() {
    for (all, ids, include) in [
        (true, vec![], vec![]),
        (false, vec![], vec!["format".into()]),
        (false, vec!["format".into()], vec!["lint".into()]),
    ] {
        let request = RunRequestWire { apply: true, all, ids, include, ..Default::default() };
        assert!(RunRequest::try_from(request).is_err());
    }
    let request = RunRequest::try_from(RunRequestWire {
        apply: true,
        ids: vec!["format".into()],
        ..Default::default()
    }).unwrap();
    assert_eq!(request.purpose, forge_checks::CheckPurpose::Edit);
    assert_eq!(request.ids, ["format"]);
}

/// Reject incompatible selectors before returning any resolved selections.
#[test]
fn paths_are_normalized_and_category_checked_for_every_selected_check() {
    let config = script_checks([
        ("compiler", CheckCategory::TypeCheck),
        ("unit", CheckCategory::Test),
    ]);
    let paths = |files| CheckSelection::Paths {
        paths: forge_checks::adapter::PathSelection { paths: files },
    };
    let limits = |selections: BTreeMap<String, CheckSelection>| {
        RunRequest::try_from(RunRequestWire {
            ids: selections.keys().cloned().collect(),
            selections,
            ..Default::default()
        }).unwrap()
    };
    let request = limits([("compiler".into(), paths(vec![
        "src/b.rs".into(),
        "src/a.rs".into(),
        "src/a.rs".into(),
    ]))].into());
    let selected = request.selections(&config, None).unwrap();
    assert_eq!(selected["compiler"], paths(vec!["src/a.rs".into(), "src/b.rs".into()]));
    assert!(limits([
        ("compiler".into(), paths(vec!["src/a.rs".into()])),
        ("unit".into(), paths(vec!["src/a.rs".into()])),
    ].into()).selections(&config, None).is_err());
    assert!(limits([
        ("compiler".into(), CheckSelection::Tests { tests: Default::default() }),
    ].into()).selections(&config, None).is_err());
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
            .selections(&config, Some(&[]))
            .unwrap()["unit"],
        selection
    );
    let request = RunRequest::default();
    let empty = request
        .selections(&config, Some(&[]))
        .unwrap();
    assert!(empty["unit"].no_changed_paths());
    let selected = request
        .selections(
            &config,
            Some(&["tests/unit.lua".into()]),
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
    assert!(!selected["unit"].no_changed_paths());
}

#[test]
fn empty_saved_test_selection_means_all_tests() {
    let selection = CheckSelection::Tests { tests: Default::default() };
    let request = RunRequestWire {
        ids: vec!["unit".into()],
        selections: [("unit".into(), selection.clone())].into(),
        ..Default::default()
    };
    let config = script_checks([("unit", CheckCategory::Test)]);
    let resolved = RunRequest::try_from(request.clone()).unwrap().selections(&config, None).unwrap();
    assert_eq!(resolved["unit"], selection);
    assert!(RunRequest::try_from(RunRequestWire { all: true, ..request }).is_err());
}
