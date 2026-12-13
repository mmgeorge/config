use forge_check_adapters::{
    AdapterError, RunExit, TestItemId, TestSelection,
    events::{CaseStatus, TestEventSink, TestRunResult},
};
use forge_checks::CheckState;
use std::{path::Path, sync::Arc};

/// Create an all-tests sink without producing output files.
fn sink() -> TestEventSink {
    TestEventSink::new(TestSelection::default(), Path::new("unused-test-output")).unwrap()
}

/// Deliver fixture JSON through the real decoder and lifecycle validator.
fn events(sink: &mut TestEventSink, records: &[&str]) {
    for record in records {
        sink.accept_line(record).unwrap();
    }
}

/// Reconcile a sink with an ordinary successful process exit.
fn finish(sink: TestEventSink) -> TestRunResult {
    sink.finish(
        Some(RunExit {
            code: Some(0),
            success: true,
        }),
        false,
    )
}

#[test]
fn complete_case_results_and_opaque_parent_coverage_pass() {
    let selection = TestSelection {
        ids: vec![TestItemId::try_from("group!".to_owned()).unwrap()],
        affected: vec![],
    };
    let mut sink = TestEventSink::new(selection, Path::new("unused-test-output")).unwrap();
    events(
        &mut sink,
        &[
            r#"{"event":"phase","name":"build"}"#,
            r#"{"event":"plan","cases":["opaque"],"items":[{"id":"group!","label":"group"},{"id":"opaque","parent":"group!","label":"case","case":true}]}"#,
            r#"{"event":"started","id":"opaque"}"#,
        ],
    );
    assert_eq!(sink.progress().running.len(), 1);
    events(
        &mut sink,
        &[
            r#"{"event":"finished","id":"opaque","status":"passed"}"#,
            r#"{"event":"complete"}"#,
        ],
    );
    let result = finish(sink);
    assert!(result.not_found.is_empty());
    assert_eq!(result.state(), CheckState::Passed);
}

#[test]
fn progress_preserves_running_cases_and_renews_the_watchdog_on_output() {
    let mut sink = sink();
    let mut progress = sink.progress_subscribe();
    events(
        &mut sink,
        &[
            r#"{"event":"plan","cases":["z","a","b"]}"#,
            r#"{"event":"started","id":"z"}"#,
            r#"{"event":"started","id":"a"}"#,
        ],
    );
    let running = Arc::clone(&progress.borrow_and_update());
    assert_eq!(
        running
            .running
            .iter()
            .map(TestItemId::as_str)
            .collect::<Vec<_>>(),
        ["a", "z"],
    );
    sink.accept_line(r#"{"event":"output","id":"a","text":""}"#)
        .unwrap();
    assert!(
        progress.has_changed().unwrap(),
        "output renews the watchdog"
    );

    sink.accept_line(r#"{"event":"finished","id":"b","status":"failed"}"#)
        .unwrap();
    let finished = sink.progress();
    assert_eq!((finished.finished, finished.failed), (1, 1));
    sink.accept_line(r#"{"event":"finished","id":"z","status":"skipped"}"#)
        .unwrap();
    let finished = sink.progress();
    assert_eq!((finished.finished, finished.failed), (2, 1));
    assert_eq!(finished.running[0].as_str(), "a");
    assert_eq!(finished.running.len(), 1);
    assert_eq!((running.finished, running.failed), (0, 0));
}

#[test]
fn incomplete_success_cannot_pass() {
    for records in [
        vec![],
        vec![r#"{"event":"plan","cases":[]}"#],
        vec![r#"{"event":"plan","cases":["case"]}"#],
        vec![
            r#"{"event":"plan","cases":["case"]}"#,
            r#"{"event":"finished","id":"case","status":"failed"}"#,
            r#"{"event":"complete"}"#,
        ],
    ] {
        let mut sink = sink();
        events(&mut sink, &records);
        assert_eq!(finish(sink).state(), CheckState::ConfigurationError);
    }
}

#[test]
fn empty_affected_selection_skips_but_missing_explicit_ids_fail() {
    for (selection, expected) in [
        (TestSelection::default(), CheckState::Failed),
        (
            TestSelection {
                ids: vec![],
                affected: vec!["src/lib.rs".into()],
            },
            CheckState::Skipped,
        ),
        (
            TestSelection {
                ids: vec![TestItemId::try_from("missing".to_owned()).unwrap()],
                affected: vec![],
            },
            CheckState::Failed,
        ),
    ] {
        let mut sink = TestEventSink::new(selection, Path::new("unused-test-output")).unwrap();
        events(
            &mut sink,
            &[r#"{"event":"plan","cases":[]}"#, r#"{"event":"complete"}"#],
        );
        assert_eq!(finish(sink).state(), expected);
    }
}

#[test]
fn invalid_event_order_is_latched_even_if_caller_ignores_error() {
    for (prefix, invalid) in [
        (vec![], r#"{"event":"plan","cases":["a","a"]}"#),
        (
            vec![],
            r#"{"event":"plan","cases":["a"],"items":[{"id":"a","label":"group"}]}"#,
        ),
        (
            vec![
                r#"{"event":"plan","cases":["a"]}"#,
                r#"{"event":"started","id":"a"}"#,
            ],
            r#"{"event":"started","id":"a"}"#,
        ),
        (
            vec![
                r#"{"event":"plan","cases":["a"]}"#,
                r#"{"event":"finished","id":"a","status":"passed"}"#,
            ],
            r#"{"event":"finished","id":"a","status":"passed"}"#,
        ),
        (
            vec![
                r#"{"event":"plan","cases":["a"]}"#,
                r#"{"event":"finished","id":"a","status":"passed"}"#,
            ],
            r#"{"event":"started","id":"a"}"#,
        ),
        (vec![], r#"{"event":"started","id":"case"}"#),
        (
            vec![r#"{"event":"plan","cases":[]}"#],
            r#"{"event":"plan","cases":[]}"#,
        ),
        (
            vec![r#"{"event":"plan","cases":[]}"#],
            r#"{"event":"finished","id":"unknown","status":"passed"}"#,
        ),
        (
            vec![r#"{"event":"plan","cases":[]}"#, r#"{"event":"complete"}"#],
            r#"{"event":"future_event"}"#,
        ),
        (
            vec![r#"{"event":"unsupported"}"#],
            r#"{"event":"complete"}"#,
        ),
        (
            vec![r#"{"event":"future_event"}"#],
            r#"{"event":"unsupported"}"#,
        ),
        (
            vec![r#"{"event":"plan","cases":["case"]}"#],
            r#"{"event":"complete"}"#,
        ),
    ] {
        let mut sink = sink();
        events(&mut sink, &prefix);
        assert!(sink.accept_line(invalid).is_err());
        assert_eq!(finish(sink).state(), CheckState::ConfigurationError);
    }
}

#[test]
fn cancellation_and_run_errors_preserve_completed_cases() {
    for cancelled in [false, true] {
        let mut sink = sink();
        events(
            &mut sink,
            &[
                r#"{"event":"plan","cases":["done","pending"]}"#,
                r#"{"event":"finished","id":"done","status":"passed"}"#,
                r#"{"event":"error","message":"worker died"}"#,
            ],
        );
        let result = sink.finish(None, cancelled);
        assert_eq!(
            result.state(),
            if cancelled {
                CheckState::Interrupted
            } else {
                CheckState::Failed
            }
        );
        assert_eq!(result.cases[0].status, Some(CaseStatus::Passed));
        assert_eq!(result.cases[1].status, None);
    }
}

#[test]
fn inactivity_after_the_final_case_fails_the_check_and_retains_its_results() {
    let mut sink = sink();
    events(
        &mut sink,
        &[
            r#"{"event":"plan","cases":["done"]}"#,
            r#"{"event":"finished","id":"done","status":"passed"}"#,
            r#"{"event":"error","message":"runner teardown failed"}"#,
            r#"{"event":"complete"}"#,
        ],
    );
    sink.failure(&AdapterError::InactivityTimeout);
    let result = sink.finish(None, false);
    assert_eq!(result.state(), CheckState::Failed);
    assert_eq!(result.cases[0].status, Some(CaseStatus::Passed));
    assert_eq!(
        result.error.as_deref(),
        Some(
            "critical timeout: check produced no output or progress for 300 seconds\nrunner teardown failed"
        )
    );
}

#[test]
fn startup_error_may_complete_without_a_plan() {
    let mut sink = sink();
    events(
        &mut sink,
        &[
            r#"{"event":"error","message":"compiler unavailable"}"#,
            r#"{"event":"complete"}"#,
        ],
    );
    let result = finish(sink);
    assert_eq!(result.state(), CheckState::Failed);
    assert!(result.protocol_error.is_none());
}

#[test]
fn exit_failure_cannot_be_hidden_by_passing_cases() {
    let mut sink = sink();
    events(
        &mut sink,
        &[
            r#"{"event":"plan","cases":["case"],"future_field":true}"#,
            r#"{"event":"future_event","payload":[]}"#,
            r#"{"event":"finished","id":"case","status":"passed"}"#,
            r#"{"event":"complete"}"#,
        ],
    );
    let result = sink.finish(
        Some(RunExit {
            code: Some(7),
            success: false,
        }),
        false,
    );
    assert_eq!(result.state(), CheckState::Failed);
    assert!(result.error.unwrap().contains('7'));
}
