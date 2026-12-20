use forge_checks::{CheckScope, CheckState};
use forge_checks::{
    adapter_result::AdapterResult,
    results::{
        CaseStatus, Diagnostic, DiagnosticResult, FormatFileResult, FormatOperation, FormatResult,
        FormatStatus, Severity, SourcePosition, SourceRange, TestFailure, TestRunResult,
        pending_case,
    },
};
use forge_exchange::checks::{CheckRun, CommandCheck, completion::result, model::CheckRunContext};
use forge_provider_api::forge::{CheckResultState, CheckSeverity, CheckTestCounts};
use std::collections::BTreeMap;

/// Preserve task coverage policy when authored definitions omit their derived scope.
#[test]
fn restored_context_preserves_task_scopes_and_rejects_invalid_scopes() {
    use forge_checks::{
        CheckCategory, CheckConfig, CheckDefinition, CheckRunner, CheckTrigger, ConfigSnapshot,
        adapter::{AdapterConfig, ScriptAdapterConfig},
    };
    let mut context = CheckRunContext {
        automatic: false,
        trigger: "test".into(),
        task_id: Some("task".into()),
        snapshot: ConfigSnapshot {
            explicit: None,
            digest: "digest".into(),
            helper_digest: Default::default(),
            config: CheckConfig {
                version: 2,
                definitions: vec![CheckDefinition {
                    id: "unit".into(),
                    name: "unit".into(),
                    category: CheckCategory::Test,
                    enabled: true,
                    auto: true,
                    area: "tests".into(),
                    trigger: CheckTrigger::AnyChange,
                    scope: CheckScope::All,
                    directory: ".".into(),
                    runner: CheckRunner::Adapter(AdapterConfig::Script(ScriptAdapterConfig {
                        command: vec!["unused".into()],
                    })),
                    depends_on: Vec::new(),
                }],
            },
        },
        overrides: Default::default(),
        task_overrides: Default::default(),
        changed_files: Vec::new(),
    };
    let restore = |context: &CheckRunContext| {
        serde_json::from_slice::<CheckRunContext>(&serde_json::to_vec(context).unwrap())
    };
    context
        .task_overrides
        .scopes
        .insert("unit".into(), CheckScope::Tests);
    let restored = restore(&context).unwrap();
    assert_eq!(
        restored.snapshot.config.definitions[0].scope,
        CheckScope::Tests
    );

    for (id, scope, expected) in [
        ("unit", CheckScope::Paths, "incompatible"),
        ("unknown", CheckScope::Tests, "unknown check"),
    ] {
        context.task_overrides.scopes.clear();
        context.task_overrides.scopes.insert(id.into(), scope);
        let error = restore(&context).unwrap_err();
        assert!(error.to_string().contains(expected), "{error}");
    }
}

/// Create a completed check with no captured output.
fn completed(id: &str, command: &str, result: AdapterResult) -> CommandCheck {
    CommandCheck {
        selected: true,
        evidence: None,
        reused_from: None,
        id: id.into(),
        command: command.into(),
        context: None,
        state: CheckState::Failed,
        started_at_ms: Some(1),
        completed_at_ms: Some(2),
        exit_code: Some(1),
        error: None,
        output_bytes: 0,
        live_output: Default::default(),
        preview: String::new(),
        result: Some(result),
        adapter_progress: None,
    }
}

/// Create a failed run in command order.
fn failed_run(commands: Vec<CommandCheck>) -> CheckRun {
    CheckRun {
        id: "run".into(),
        owner: Box::new(forge_exchange::timeline::TimelineOwner::session("session")),
        revision: 0,
        context: None,
        lifecycle: Vec::new(),
        shell: Default::default(),
        executable: None,
        workspace: ".".into(),
        environment_digest: "test".into(),
        started_at_ms: 1,
        completed_at_ms: Some(2),
        cancelled_inputs: None,
        cancelled_run_id: None,
        state: CheckState::Failed,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands,
    }
}

/// Keep missing locations distinguishable from a reported source point.
fn diagnostic(
    severity: Severity,
    message: &str,
    path: Option<&str>,
    point: Option<(u32, u32)>,
    code: Option<&str>,
) -> Diagnostic {
    Diagnostic {
        severity,
        message: message.into(),
        path: path.map(str::to_owned),
        range: point.map(|(line, column)| {
            SourceRange::new(SourcePosition::new(line, column).unwrap(), None).unwrap()
        }),
        code: code.map(str::to_owned),
        source: None,
        target: None,
        rendered: None,
        fixes: Vec::new(),
        related: Vec::new(),
    }
}

/// Retain omitted errors alongside the visible diagnostics.
fn diagnostics(diagnostics: Vec<Diagnostic>) -> DiagnosticResult {
    DiagnosticResult {
        selection: Default::default(),
        widened: None,
        targets: Vec::new(),
        diagnostics,
        truncated: BTreeMap::from([(Severity::Error, 2)]),
        truncated_bytes: 0,
        artifacts: Vec::new(),
        error: None,
        protocol_error: None,
        exit: Some(1),
        cancelled: false,
        unsupported: false,
    }
}

/// Exercise findings across command states with identical diagnostic evidence.
fn command(state: CheckState) -> CommandCheck {
    let mut result = diagnostics(vec![
        diagnostic(
            Severity::Error,
            "wrong type",
            Some("src/π.rs"),
            Some((3, 5)),
            Some("E0308"),
        ),
        diagnostic(Severity::Error, "linker unavailable", None, None, None),
        diagnostic(
            Severity::Error,
            "cannot parse file",
            Some("src/bad.rs"),
            None,
            None,
        ),
        diagnostic(
            Severity::Warning,
            "unused value",
            Some("src/π.rs"),
            Some((2, 1)),
            None,
        ),
        diagnostic(Severity::Info, "additional context", None, None, None),
    ]);
    result.truncated.insert(Severity::Warning, 1);
    result.truncated_bytes = 9;
    result.error = Some("compiler failed".into());
    let mut check = completed(
        "compiler",
        "cargo check",
        AdapterResult::Diagnostics(result),
    );
    check.error = Some("compiler failed".into());
    check.state = state;
    check
}

/// Preserve failures and unknown locations without promoting advisory diagnostics.
#[test]
fn diagnostic_findings_preserve_locations_unlocated_errors_and_omissions() {
    let check = command(CheckState::Failed);
    let findings = check.findings();
    assert_eq!(findings.len(), 2);
    assert_eq!(findings[1], "src/π.rs:3:5: wrong type [E0308]");
    for expected in [
        "cargo check: Failed, exit status 1",
        "compiler failed",
        "The command printed nothing on standard output or standard error.",
        "Error: linker unavailable",
        "Error: src/bad.rs: cannot parse file",
        "2 additional error diagnostics omitted",
        "9 bytes of diagnostic text omitted",
    ] {
        assert!(findings[0].contains(expected), "{}", findings[0]);
    }
    assert!(!findings.join("\n").contains("unused value"));
    assert!(!findings.join("\n").contains("additional context"));
    for state in [
        CheckState::Passed,
        CheckState::Skipped,
        CheckState::Interrupted,
        CheckState::Pending,
        CheckState::Running,
        CheckState::Stopped,
    ] {
        assert!(command(state).findings().is_empty(), "{state:?}");
    }
}

/// A failed formatter names each file it reported, because an adapter's structured result,
/// not its saved command output, holds the outcome.
#[test]
fn format_findings_name_each_unsuccessful_file() {
    let files = [
        ("tests/money.test.ts", FormatStatus::Unformatted, None),
        (
            "src/broken.ts",
            FormatStatus::Failed,
            Some("unexpected token"),
        ),
        ("src/money.ts", FormatStatus::Formatted, None),
    ]
    .into_iter()
    .map(|(path, status, message)| FormatFileResult {
        path: path.into(),
        status: Some(status),
        message: message.map(str::to_owned),
        diff: None,
    })
    .collect();
    let check = completed(
        "formatter",
        "prettier",
        AdapterResult::Format(FormatResult {
            diagnostics: Vec::new(),
            truncated: Default::default(),
            operation: FormatOperation::Check,
            selection: Default::default(),
            widened: None,
            files,
            truncated_bytes: 0,
            error: None,
            protocol_error: None,
            exit: Some(1),
            cancelled: false,
            unsupported: false,
        }),
    );
    let findings = check.findings().join("\n");
    assert!(
        findings.contains("tests/money.test.ts: Unformatted"),
        "{findings}"
    );
    assert!(
        findings.contains("src/broken.ts: Failed: unexpected token"),
        "{findings}"
    );
    assert!(!findings.contains("src/money.ts"), "{findings}");
}

/// A failed command that printed nothing says so with its exit status and command, instead
/// of pointing the model at an empty saved output it would report as missing.
#[test]
fn findings_of_a_command_that_printed_nothing_say_so() {
    let mut check = command(CheckState::Failed);
    check.result = None;
    assert_eq!(
        check.findings(),
        vec![
            "cargo check: Failed, exit status 1. compiler failed\nThe command printed nothing on standard output or standard error."
                .to_owned()
        ]
    );
    check.output_bytes = 12;
    check.exit_code = None;
    assert_eq!(
        check.findings(),
        vec![
            "cargo check: Failed, no exit status. compiler failed\nUse check_detail to see the command output while the run is live."
                .to_owned()
        ]
    );
}

/// Keep declaration findings before each failed command's summary and located diagnostics.
#[test]
fn run_findings_keep_declaration_and_command_failure_order() {
    let mut run = failed_run(vec![
        command(CheckState::Failed),
        command(CheckState::Passed),
    ]);
    run.progress.missing.push("missing.rs".into());
    let findings = run.findings();
    assert_eq!(findings.len(), 3);
    assert_eq!(findings[0], "missing.rs: missing planned file");
    assert!(findings[1].starts_with("cargo check: Failed"));
    assert_eq!(findings[2], "src/π.rs:3:5: wrong type [E0308]");
}

/// Keep failure locations, severities, incomplete cases, and reused identity in the notification.
#[test]
fn completion_preserves_diagnostics_and_test_coverage() {
    let mut warning = diagnostic(
        Severity::Warning,
        "warning text",
        Some("src/lib.rs"),
        None,
        Some("W1"),
    );
    warning.range = Some(
        SourceRange::new(
            SourcePosition::new(3, 4).unwrap(),
            Some(SourcePosition::new(3, 5).unwrap()),
        )
        .unwrap(),
    );
    let mut report = diagnostics(vec![warning]);
    report.protocol_error = Some("missing completion".into());
    let mut compiler = completed(
        "diagnostics",
        "compiler",
        AdapterResult::Diagnostics(report),
    );
    compiler.reused_from = Some(("earlier".into(), "diagnostics".into()));
    let mut passed = pending_case("passed".to_owned().try_into().unwrap(), None).unwrap();
    passed.status = Some(CaseStatus::Passed);
    passed.duration_ms = Some(1);
    let mut failed = pending_case("failed".to_owned().try_into().unwrap(), None).unwrap();
    failed.status = Some(CaseStatus::Failed);
    failed.duration_ms = Some(1);
    failed.failures.push(TestFailure {
        message: "assertion failed".into(),
        path: Some("src/test.rs".into()),
        line: Some(9),
    });
    let missing = pending_case("missing".to_owned().try_into().unwrap(), None).unwrap();
    let tests = completed(
        "tests",
        "tests",
        AdapterResult::Tests(TestRunResult {
            diagnostics: Vec::new(),
            truncated: Default::default(),
            selection: Default::default(),
            items: Vec::new(),
            widened: None,
            cases: vec![passed, failed, missing],
            not_found: Vec::new(),
            error: None,
            protocol_error: None,
            exit: Some(1),
            cancelled: false,
            unsupported: false,
            output_truncated_bytes: 0,
        }),
    );
    let run = failed_run(vec![compiler, tests]);
    let result = result(&run, "exchange");
    assert_eq!(result.state, CheckResultState::Failed);
    let compiler = &result.checks[0];
    assert!(compiler.reused);
    assert_eq!(compiler.source_identity, None);
    assert_eq!(compiler.omitted_diagnostics, 2);
    assert_eq!(compiler.error.as_deref(), Some("missing completion"));
    assert_eq!(compiler.diagnostics[0].severity, CheckSeverity::Warning);
    assert_eq!(compiler.diagnostics[0].line, Some(3));
    assert_eq!(compiler.diagnostics[0].column, Some(4));
    let tests = &result.checks[1];
    assert_eq!(
        tests.tests,
        Some(CheckTestCounts {
            total: 3,
            passed: 1,
            failed: 1,
            skipped: 0,
            unfinished: 1
        })
    );
    assert_eq!(tests.diagnostics[0].test_id.as_deref(), Some("failed"));
    assert_eq!(tests.diagnostics[0].path.as_deref(), Some("src/test.rs"));
    assert_eq!(tests.diagnostics[0].line, Some(9));
}

/// Preserve full evidence across history while showing each actionable location once.
#[test]
fn completion_groups_compiler_errors_before_any_test_executes() {
    let mut error = diagnostic(
        Severity::Error,
        "mismatch",
        Some("src/lib.rs"),
        Some((4, 8)),
        Some("E0308"),
    );
    error
        .related
        .push(forge_checks::results::RelatedInformation {
            path: Some("src/other.rs".into()),
            range: error.range,
            message: "declared here".into(),
        });
    let mut other = error.clone();
    other.path = Some("src/main.rs".into());
    let warning = diagnostic(Severity::Warning, "unused", None, None, None);
    let command = completed(
        "tests",
        "nextest",
        AdapterResult::Tests(TestRunResult {
            diagnostics: vec![warning, error.clone(), error, other],
            truncated: BTreeMap::from([(Severity::Warning, 2)]),
            selection: Default::default(),
            items: Vec::new(),
            widened: None,
            cases: Vec::new(),
            not_found: Vec::new(),
            error: None,
            protocol_error: None,
            exit: Some(1),
            cancelled: false,
            unsupported: false,
            output_truncated_bytes: 0,
        }),
    );
    let mut saved = serde_json::to_value(command).unwrap();
    let restored: CommandCheck = serde_json::from_value(saved.clone()).unwrap();
    let run = failed_run(vec![restored]);
    let summary = &result(&run, "exchange").checks[0];
    assert!(summary.tests.is_none() && summary.test_report.is_none());
    assert_eq!(summary.counts[&CheckSeverity::Error], 3);
    assert_eq!(summary.counts[&CheckSeverity::Warning], 3);
    assert_eq!(summary.omitted_diagnostics, 2);
    assert_eq!(summary.summary_omitted, 1);
    assert_eq!(summary.diagnostics.len(), 3);
    assert_eq!(summary.diagnostics[2].severity, CheckSeverity::Warning);
    assert_eq!(summary.diagnostics[2].message, "unused");
    assert_eq!(
        summary.diagnostics[0].related.as_ref().unwrap().path,
        "src/other.rs"
    );
    assert_eq!(summary.diagnostics[1].path.as_deref(), Some("src/main.rs"));
    assert_eq!(
        run.commands[0].result.as_ref().unwrap().diagnostics().len(),
        4
    );
    saved["result"]["diagnostics"][1]["related"][0]["path"] = "../outside".into();
    assert!(serde_json::from_value::<CommandCheck>(saved).is_err());
}

/// A passing build includes the warning alongside the artifact and totals.
#[test]
fn completion_summarizes_successful_build() {
    let mut report = diagnostics(vec![diagnostic(
        Severity::Warning,
        "unused",
        None,
        None,
        None,
    )]);
    report.truncated.clear();
    report.exit = Some(0);
    report.artifacts.push(("target/debug/forge".into(), None));
    let mut command = completed("build", "cargo build", AdapterResult::Diagnostics(report));
    command.state = CheckState::Passed;
    command.exit_code = Some(0);
    let mut run = failed_run(vec![command]);
    run.state = CheckState::Passed;
    let summary = &result(&run, "exchange").checks[0];
    assert_eq!(summary.duration_ms, Some(1));
    assert_eq!(summary.artifacts, ["target/debug/forge"]);
    assert_eq!(summary.counts[&CheckSeverity::Warning], 1);
    assert_eq!(summary.summary_omitted, 0);
    assert_eq!(summary.diagnostics.len(), 1);
    assert_eq!(summary.diagnostics[0].severity, CheckSeverity::Warning);
    assert_eq!(summary.diagnostics[0].message, "unused");
}
