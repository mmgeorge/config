use forge_check_adapters::{
    AdapterError, RunExit,
    events::{Diagnostic, DiagnosticResult, DiagnosticSink, TestPhase},
};
use forge_checks::CheckState;
use serde_json::json;

fn exit(code: i32) -> Option<RunExit> {
    Some(RunExit {
        code: Some(code),
        success: code == 0,
    })
}

/// Finish a run that reported the given severities.
fn result(severities: &[&str], complete: bool, code: i32) -> DiagnosticResult {
    let mut sink = DiagnosticSink::new();
    for severity in severities {
        sink.diagnostic(finding(json!({ "severity": severity, "message": "found" })))
            .unwrap();
    }
    if complete {
        sink.complete();
    }
    sink.finish(exit(code), false)
}

fn finding(record: serde_json::Value) -> Diagnostic {
    serde_json::from_value(record).unwrap()
}

/// Severity, process exit and truncated output each prevent a passing result.
#[test]
fn severity_exit_and_completion_determine_the_outcome() {
    for (severities, complete, code, expected) in [
        (&[][..], true, 0, CheckState::Passed),
        (&["warning"], true, 0, CheckState::Passed),
        (&["error"], true, 0, CheckState::Failed),
        (&["warning"], true, 7, CheckState::Failed),
        (&[], false, 0, CheckState::ConfigurationError),
        (&["warning"], false, 0, CheckState::ConfigurationError),
    ] {
        assert_eq!(
            result(severities, complete, code).state(),
            expected,
            "{severities:?} complete={complete} code={code}"
        );
    }
    assert!(
        result(&["warning"], true, 7)
            .error
            .unwrap()
            .contains("without reporting an error")
    );
    let mut sink = DiagnosticSink::new();
    sink.error("compiler unavailable".into());
    assert_eq!(sink.finish(exit(1), false).state(), CheckState::Failed);
}

/// Findings and artifacts cannot point outside the repository.
#[test]
fn locations_outside_the_repository_are_rejected() {
    let start = json!({ "line": 1, "column": 1 });
    for record in [
        json!({ "path": "../escape.rs" }),
        json!({ "path": "/outside.rs" }),
        json!({ "range": { "start": start } }),
        json!({ "fixes": [{ "message": "fix", "edits": [
            { "path": "../escape", "range": { "start": start }, "replacement": "x" },
        ] }] }),
    ] {
        let mut diagnostic = json!({ "severity": "error", "message": "x" });
        diagnostic
            .as_object_mut()
            .unwrap()
            .extend(record.as_object().unwrap().clone());
        let error = DiagnosticSink::new()
            .diagnostic(finding(diagnostic))
            .expect_err(&record.to_string());
        assert!(matches!(error, AdapterError::Protocol(_)), "{error}");
    }
    assert!(
        DiagnosticSink::new()
            .artifact("../escape".into(), "executable")
            .is_err()
    );
}

/// Keep cancellation and timeout causes while preserving already reported work.
#[test]
fn progress_and_interrupted_results_preserve_observations() {
    let mut sink = DiagnosticSink::new();
    let progress = sink.progress_subscribe();
    sink.phase(TestPhase::Build, Some("parser".into()));
    sink.diagnostic(finding(
        json!({ "severity": "warning", "message": "careful" }),
    ))
    .unwrap();
    sink.artifact("target/program".into(), "executable")
        .unwrap();
    assert_eq!(progress.borrow().message.as_deref(), Some("parser"));
    assert_eq!(progress.borrow().warnings, 1);
    let run = sink.finish(None, true);
    assert_eq!(run.state(), CheckState::Interrupted);
    assert_eq!(run.diagnostics.len(), 1);
    assert_eq!(run.artifacts.len(), 1);

    let mut sink = DiagnosticSink::new();
    sink.failure(&AdapterError::Timeout);
    let run = sink.finish(None, false);
    assert_eq!(run.state(), CheckState::Failed);
    assert!(run.error.unwrap().contains("deadline"));
}
