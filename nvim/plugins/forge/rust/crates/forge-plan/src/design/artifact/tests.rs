use super::*;
use super::checks::parse_check_ids;
use super::test_cases::{parse as parse_tests, render as tests_text};
use crate::design_document::DesignWalkthroughComment;
use crate::test_selection::{PlanTestCase, PlanTestChange, PlanTestFile};
use serde_json::value::RawValue;

fn report(diagnostic: &mut Vec<DeclarationDiagnostic>) -> ArtifactReport<'_> {
    ArtifactReport {
        path: "plan:test.md",
        diagnostic,
    }
}

fn lines(diagnostic: &[DeclarationDiagnostic]) -> Vec<(u32, &str)> {
    diagnostic
        .iter()
        .map(|diagnostic| (diagnostic.line, diagnostic.kind.code()))
        .collect()
}

#[test]
fn walkthrough_keeps_order_and_resolves_moved_and_deleted_declarations() -> Result<()> {
    let mut design = DeclarationDesign::scratch(BTreeMap::from([(
        "src/worker.rs".into(),
        "struct Worker;\nimpl Worker { fn start(&self); }\n".into(),
    )]))?;
    for (path, text) in [
        ("old.rs", "struct Worker;\n"),
        ("deleted.rs", "enum Old { Gone }\n"),
    ] {
        design.baseline.insert(
            path.into(),
            crate::DeclarationFile {
                text: text.into(),
                editable_text: text.into(),
                source_digest: String::new(),
            },
        );
    }
    design.moved.insert("old.rs".into(), "src/worker.rs".into());
    let input = r#"[
  {"path":"src/worker.rs","symbol":"Worker","comment":"Register the new worker."},
  {"path":"deleted.rs","symbol":"Old","comment":"Retire the old job type."},
  {"path":"src/worker.rs","symbol":"start","title":"Acquire the lease","comment":"Acquire the `lease` first."}
]"#;
    let mut diagnostic = Vec::new();
    let comments = walkthrough::validate(
        &design,
        walkthrough::parse(input, &mut report(&mut diagnostic)),
        &mut report(&mut diagnostic),
    )?;
    assert!(diagnostic.is_empty());
    assert_eq!(comments[0].symbol, "Worker");
    assert_eq!(comments[0].title, None);
    assert_eq!(comments[1].symbol, "Old");
    assert_eq!(comments[2].symbol, "Worker::start");
    assert_eq!(comments[2].title.as_deref(), Some("Acquire the lease"));
    design.document.walkthrough = comments;
    let rendered = authored_text(PlanArtifact::Walkthrough, "", &design)?;
    assert_eq!(
        rendered,
        serde_json::to_string_pretty(&design.document.walkthrough)?
    );
    assert_eq!(
        serde_json::from_str::<Vec<DesignWalkthroughComment>>(&rendered)?,
        design.document.walkthrough
    );
    Ok(())
}

#[test]
fn walkthrough_reports_json_locations_and_invalid_anchors() -> Result<()> {
    let proposed = "struct First;\nimpl First { fn start(&self); }\nstruct Second;\nimpl Second { fn start(&self); }\n";
    let unchanged = "struct Unchanged;\n";
    let mut design = DeclarationDesign::scratch(BTreeMap::from([
        ("worker.rs".into(), proposed.into()),
        ("same.rs".into(), unchanged.into()),
    ]))?;
    design.baseline.insert(
        "same.rs".into(),
        crate::DeclarationFile {
            text: unchanged.into(),
            editable_text: unchanged.into(),
            source_digest: String::new(),
        },
    );
    let mut diagnostic = Vec::new();
    let invalid = r#"[
  {"path":"worker.rs","symbol":"start","comment":"Ambiguous."},
  {"path":"worker.rs","symbol":"run","comment":"Missing."},
  {"path":"worker.rs","symbol":"First::start","comment":"Valid."},
  {"path":"worker.rs","symbol":"First::start","comment":"Duplicate."},
  {"path":"same.rs","symbol":"Unchanged","comment":"Unchanged."},
  {"path":"missing.rs","symbol":"Missing","comment":"Missing."},
  {"path":"worker.rs","symbol":"First","comment":"  "},
  {"path":"worker.rs","symbol":"Second","comment":"\u0000"},
  {"path":"worker.rs","symbol":"First","comment":"Unknown field.","caption":"No"},
  ["worker.rs", null, "Array entry"],
  {"path":"worker.rs","comment":"Wrong type.","symbol":null},
  {"path":"worker.rs","symbol":"Second::start","title":"\u0000","comment":"Invalid title."},
  {"path":"worker.rs","comment":"Missing symbol."},
  {"path":"worker.rs","symbol":"","comment":"Empty symbol."}
]"#;
    let valid_json = walkthrough::parse(invalid, &mut report(&mut diagnostic));
    assert_eq!(
        diagnostic.iter().map(|item| item.line).collect::<Vec<_>>(),
        [10, 11, 12, 14]
    );
    assert!(diagnostic[0].reason.contains("unknown field `caption`"));
    assert!(diagnostic[0].column > 2);
    assert!(diagnostic[3].reason.contains("missing field `symbol`"));
    diagnostic.clear();
    walkthrough::validate(&design, valid_json, &mut report(&mut diagnostic))?;
    assert_eq!(
        diagnostic.iter().map(|item| item.line).collect::<Vec<_>>(),
        [2, 3, 5, 6, 7, 8, 9, 13, 15]
    );
    assert_eq!(diagnostic[7].reason, "title must contain no NUL bytes");
    for item in &diagnostic[..2] {
        assert!(item.reason.contains("First::start"));
        assert!(item.reason.contains("Second::start"));
    }
    diagnostic.clear();
    let broken = "[\n  { \"path\": ? }\n]";
    let error = serde_json::from_str::<Vec<&RawValue>>(broken).unwrap_err();
    assert!(walkthrough::parse(broken, &mut report(&mut diagnostic)).is_empty());
    assert_eq!(diagnostic[0].line, error.line() as u32);
    assert_eq!(diagnostic[0].column + 1, error.column() as u32);
    assert!(walkthrough::parse(" \n\t", &mut report(&mut diagnostic)).is_empty());
    assert_eq!(diagnostic.len(), 1);
    Ok(())
}

/// Keep headings and list items in examples out of the Verify checklist.
#[test]
fn overview_extracts_only_authored_manual_actions() {
    let example = "~~~markdown\n# Example title\n## Manual checks\n- Sample item.\n~~~\n\n";
    let narrative = "# Plan title\n\nA free-form plan.\n";
    let checks = "## Manual checks\n- Open the view.\n  Confirm the title.\n\n```text\n- Sample item.\n```\n\n";
    let following = "## Notes\nKeep this section.";
    let text = format!("{example}{narrative}{checks}{following}");
    assert_eq!(overview_title(&text), Some("Plan title"));
    assert_eq!(manual_checks(&text), ["Open the view.\nConfirm the title."]);
    assert_eq!(
        without_manual_checks(text),
        format!("{example}{narrative}{following}")
    );
}

/// Flow Markdown is kept exactly as written, with no diagnostics for a well-formed flow.
#[test]
fn flows_keep_their_authored_markdown() {
    let text = "## Submit a plan\n\nRuns when the agent calls `plan_submit`.\nA rejection changes nothing.\n\n```mermaid\nsequenceDiagram\n    Agent->>Runtime: plan_submit(version)\n    Runtime-->>Agent: submitted\n```\n";
    let mut diagnostic = Vec::new();
    assert_eq!(parse_flows(text, &mut report(&mut diagnostic)), text);
    assert_eq!(diagnostic, Vec::new());
    assert_eq!(crate::design_flows::heading_rows(text).count(), 1);
}

/// Flow parsing reports trailing text, unknown diagram types, misfenced blocks, and missing
/// descriptions or diagrams, each at its line.
#[test]
fn flows_report_each_malformed_block_at_its_line() {
    let mut diagnostic = Vec::new();
    parse_flows(
        "## Flow\n\nRuns once.\n\n```mermaid\ngraph TD\n  a --> b\n```\ntrailing\n\n## Other\n\n```text\nflowchart TD\n```\n\n## Bare\n\nOnly prose.\n",
        &mut report(&mut diagnostic),
    );
    assert_eq!(
        lines(&diagnostic),
        vec![
            (9, "invalid_plan_artifact"),
            (6, "invalid_plan_content"),
            (11, "invalid_plan_content"),
            (13, "invalid_plan_artifact"),
            (17, "invalid_plan_content"),
        ]
    );

    let mut diagnostic = Vec::new();
    parse_flows(
        "## Open\n\nRuns.\n\n```mermaid\nflowchart TD\n",
        &mut report(&mut diagnostic),
    );
    assert_eq!(lines(&diagnostic), vec![(5, "invalid_plan_artifact")]);
}

/// Test inventories round-trip, and malformed or duplicate items are reported at their line.
#[test]
fn tests_round_trip_and_report_bad_items() {
    let files = vec![PlanTestFile {
        file: "src/main.rs".into(),
        cases: vec![
            PlanTestCase {
                name: "waves_spawn".into(),
                target: None,
                change: PlanTestChange::New,
                description: "Timers spawn waves.\nEnemies pursue.".into(),
            },
            PlanTestCase {
                name: "arena_bounds".into(),
                target: Some("integration".into()),
                change: PlanTestChange::Reused,
                description: "Clamp is unchanged.".into(),
            },
        ],
    }];
    let text = tests_text(&files);
    assert!(
        text.contains("- reused `arena_bounds` [target: integration]: Clamp is unchanged.")
    );
    let mut diagnostic = Vec::new();
    assert_eq!(
        parse_tests(&text, None, &mut report(&mut diagnostic)),
        files
    );
    assert_eq!(diagnostic, Vec::new());
    let mut diagnostic = Vec::new();
    parse_tests(
        "- new `orphan`: no file\n## src/a.rs\n- added `x`: y\n- new `x`: y\n- new `x`: z\n",
        None,
        &mut report(&mut diagnostic),
    );
    assert_eq!(
        lines(&diagnostic),
        vec![
            (1, "invalid_plan_artifact"),
            (3, "invalid_plan_artifact"),
            (5, "invalid_plan_content"),
        ]
    );
}

/// Report unknown check IDs and append valid prerequisites after authored checks.
#[test]
fn checks_report_unknown_ids_and_keep_prerequisite_order() {
    use forge_checks::{
        CheckCategory, CheckConfig, CheckDefinition, CheckOperation, CheckScope, CheckTrigger,
    };
    let definition = |id: &str, depends_on: &[&str]| CheckDefinition {
        auto: false,
        id: id.into(),
        name: id.into(),
        category: CheckCategory::Custom,
        enabled: true,
        area: "Project".into(),
        trigger: CheckTrigger::AnyChange,
        scope: CheckScope::All,
        directory: ".".into(),
        runner: forge_checks::CheckRunner::Command(CheckOperation {
            edits_sources: false,
            args: None,
            inputs: None,
            command: "true".into(),
        }),
        depends_on: depends_on.iter().map(|id| (*id).to_owned()).collect(),
    };
    let config = CheckConfig {
        version: 2,
        definitions: vec![definition("build", &[]), definition("unit", &["build"])],
    };
    let mut diagnostic = Vec::new();
    let selected = parse_check_ids(
        "unit\n- unit-tests\n\nnot a check\n- [x] build\n",
        &config,
        &mut report(&mut diagnostic),
    );
    assert_eq!(
        selected,
        vec![
            "unit".to_owned(),
            "unit-tests".to_owned(),
            "build".to_owned()
        ],
        "the unlisted prerequisite follows the listed checks"
    );
    assert_eq!(
        lines(&diagnostic),
        vec![
            (4, "invalid_plan_artifact"),
            (5, "invalid_plan_artifact"),
            (2, "invalid_plan_check"),
        ]
    );
    assert!(
        diagnostic[2]
            .reason
            .contains("configured checks are build, unit")
    );
}

/// A test target names a configured test check by ID or label; submission refuses any other
/// target at its line and lists the valid targets.
#[test]
fn submission_refuses_a_test_target_that_names_no_test_check() -> Result<()> {
    let config = forge_checks::CheckConfig {
        version: 2,
        definitions: vec![
            crate::design::review_check("lint", "ESLint", forge_checks::CheckCategory::Lint),
            crate::design::review_check("test", "Vitest", forge_checks::CheckCategory::Test),
        ],
    };
    let target_diagnostics = |target: &str| -> Result<Vec<DeclarationDiagnostic>> {
        let mut design = DeclarationDesign::default();
        design.artifact_text.insert(
            PlanArtifact::Tests.path().into(),
            format!(
                "## tests/money.test.ts
- new `splits evenly` [target: {target}]: scenario
"
            ),
        );
        Ok(parse("Money", &design, &config, None)?
            .diagnostic
            .into_iter()
            .filter(|diagnostic| diagnostic.path == PlanArtifact::Tests.path())
            .collect())
    };
    for valid in ["test", "Vitest", "vitest"] {
        assert_eq!(
            target_diagnostics(valid)?,
            Vec::new(),
            "{valid} was refused"
        );
    }
    for invalid in ["Jest", "ESLint"] {
        let diagnostic = target_diagnostics(invalid)?;
        assert_eq!(
            lines(&diagnostic),
            vec![(2, "invalid_plan_check")],
            "{invalid}"
        );
        assert!(
            diagnostic[0].reason.contains("`test` (Vitest)"),
            "{}",
            diagnostic[0].reason
        );
    }
    Ok(())
}
