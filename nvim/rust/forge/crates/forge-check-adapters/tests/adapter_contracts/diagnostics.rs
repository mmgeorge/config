use forge_check_adapters::{
    AdapterError, PathSelection, RunExit,
    events::{DiagnosticCategory, DiagnosticResult, DiagnosticSink, SourcePosition, SourceRange},
};
use forge_checks::CheckState;

/// Reconcile fixture records while preserving the first protocol failure.
fn result(lines: &[&str], code: i32) -> DiagnosticResult {
    let mut sink =
        DiagnosticSink::new(DiagnosticCategory::TypeCheck, PathSelection::default()).unwrap();
    for line in lines {
        let _ = sink.accept_line(line);
    }
    sink.finish(
        Some(RunExit {
            code: Some(code),
            success: code == 0,
        }),
        false,
    )
}

/// Independent severity, process, and coverage failures all prevent a passing result.
#[test]
fn completion_and_failures_follow_the_diagnostic_contract() {
    let complete = r#"{"event":"complete"}"#;
    let warning = r#"{"event":"diagnostic","severity":"warning","message":"warning"}"#;
    let error = r#"{"event":"diagnostic","severity":"error","message":"type mismatch"}"#;
    let target = r#"{"event":"plan","targets":["crate"]}"#;
    for (lines, code, expected) in [
        (vec![complete], 0, CheckState::Passed),
        (vec![warning, complete], 0, CheckState::Passed),
        (vec![error, complete], 0, CheckState::Failed),
        (vec![warning, complete], 7, CheckState::Failed),
        (vec![], 0, CheckState::ConfigurationError),
        (vec![warning], 0, CheckState::ConfigurationError),
        (vec![target, complete], 0, CheckState::Failed),
        (
            vec![r#"{"event":"target_started","id":"crate"}"#, complete],
            0,
            CheckState::Failed,
        ),
        (
            vec![r#"{"event":"error","message":"compiler unavailable"}"#],
            1,
            CheckState::Failed,
        ),
    ] {
        assert_eq!(result(&lines, code).state(), expected, "{lines:?}");
    }
    assert!(
        result(&[warning, complete], 7)
            .error
            .unwrap()
            .contains("without reporting an error")
    );
    let run = result(&[target, complete], 0);
    assert_eq!(run.targets.len(), 1);
    assert_eq!(run.targets[0].status, None);
}

/// Reject illegal event transitions even if the caller ignores an earlier parser error.
#[test]
fn malformed_order_and_invalid_locations_are_latched() {
    let complete = r#"{"event":"complete"}"#;
    let plan = r#"{"event":"plan","targets":["crate"]}"#;
    let started = r#"{"event":"target_started","id":"crate"}"#;
    let finished = r#"{"event":"target_finished","id":"crate","status":"passed"}"#;
    for lines in [
        vec![plan, plan],
        vec![started, plan],
        vec![plan, r#"{"event":"target_started","id":"other"}"#],
        vec![started, started],
        vec![finished, finished],
        vec![finished, started],
        vec![complete, complete],
        vec![complete, r#"{"event":"future"}"#],
        vec![
            r#"{"event":"phase","name":"build"}"#,
            r#"{"event":"unsupported"}"#,
        ],
        vec![r#"{"event":"diagnostic","severity":"error","message":"x","path":"../escape.rs"}"#],
        vec![r#"{"event":"diagnostic","severity":"error","message":"x","path":"/outside.rs"}"#],
        vec![
            r#"{"event":"diagnostic","severity":"error","message":"x","path":"src/x.rs","range":{"start":{"line":0,"column":1}}}"#,
        ],
        vec![
            r#"{"event":"diagnostic","severity":"error","message":"x","range":{"start":{"line":1,"column":1}}}"#,
        ],
        vec![
            r#"{"event":"diagnostic","severity":"error","message":"x","path":"src/x.rs","range":{"start":{"line":2,"column":1},"end":{"line":1,"column":2}}}"#,
        ],
        vec![
            r#"{"event":"diagnostic","severity":"error","message":"x","fixes":[{"message":"fix","edits":[{"path":"../escape","range":{"start":{"line":1,"column":1}},"replacement":"x"}]}]}"#,
        ],
        vec![r#"{"event":"plan","targets":["crate","crate"]}"#],
    ] {
        let mut records = lines.clone();
        records.push(complete);
        let run = result(&records, 0);
        assert_eq!(run.state(), CheckState::ConfigurationError, "{lines:?}");
        assert!(run.protocol_error.is_some());
    }
    assert!(serde_json::from_str::<SourcePosition>(r#"{"line":1,"column":0}"#).is_err());
    let range: SourceRange =
        serde_json::from_str(r#"{"start":{"line":1,"column":3},"end":{"line":2,"column":1}}"#)
            .unwrap();
    assert_eq!(range.start().column(), 3);
    assert_eq!(range.end().unwrap().line(), 2);
}

/// Reject returned unsupported errors after an adapter has already emitted events.
#[test]
fn returned_unsupported_cannot_hide_prior_diagnostic_events() {
    let mut sink = DiagnosticSink::new(DiagnosticCategory::Lint, PathSelection::default()).unwrap();
    sink.accept_line(r#"{"event":"output","text":"already working"}"#)
        .unwrap();
    sink.failure(&AdapterError::Unsupported("fix".into()));
    assert!(sink.finish(None, false).protocol_error.is_some());
}

/// Keep cancellation and timeout causes while preserving already reported work.
#[test]
fn progress_and_interrupted_results_preserve_observations() {
    let mut sink =
        DiagnosticSink::new(DiagnosticCategory::Build, PathSelection::default()).unwrap();
    let progress = sink.progress_subscribe();
    for line in [
        r#"{"event":"phase","name":"build"}"#,
        r#"{"event":"plan","targets":["crate","next"]}"#,
        r#"{"event":"target_finished","id":"crate","status":"passed","duration_ms":5}"#,
        r#"{"event":"diagnostic","severity":"warning","message":"careful"}"#,
        r#"{"event":"artifact","path":"target/program","kind":"binary"}"#,
    ] {
        sink.accept_line(line).unwrap();
    }
    assert_eq!(progress.borrow().targets_total, Some(2));
    assert_eq!(progress.borrow().targets_finished, 1);
    assert_eq!(progress.borrow().warnings, 1);
    let run = sink.finish(None, true);
    assert_eq!(run.state(), CheckState::Interrupted);
    assert_eq!(run.diagnostics.len(), 1);
    assert_eq!(run.targets[0].duration_ms, Some(5));
    assert_eq!(run.artifacts.len(), 1);
    let mut sink =
        DiagnosticSink::new(DiagnosticCategory::TypeCheck, PathSelection::default()).unwrap();
    sink.failure(&AdapterError::Timeout);
    let run = sink.finish(None, false);
    assert_eq!(run.state(), CheckState::Failed);
    assert!(run.error.unwrap().contains("deadline"));
    assert_eq!(
        result(&[r#"{"event":"artifact","path":"target/program"}"#], 0).state(),
        CheckState::ConfigurationError
    );
}
