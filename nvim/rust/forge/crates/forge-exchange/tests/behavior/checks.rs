use forge_checks::{CheckScope, CheckState};
use forge_exchange::checks::{CheckRun, CommandCheck, completion::result, model::CheckRunContext};
use forge_provider_api::forge::{CheckResultState, CheckSeverity, CheckTestCounts};
use serde_json::json;

/// Preserve task coverage policy when authored definitions omit their derived scope.
#[test]
fn restored_context_preserves_task_scopes_and_rejects_invalid_scopes() {
    let source = json!({
        "trigger":"test", "task_id":"task",
        "snapshot":{"digest":"digest", "helper_digest":{}, "config":{
            "unit":{"action":{"category":"test","adapter":{"script":{"command":["unused"]}}}}
        }},
        "overrides":{}, "task_overrides":{"scopes":{"unit":"all"}},
        "changed_files":[]
    });
    let context: CheckRunContext = serde_json::from_value(source.clone()).unwrap();
    assert_eq!(
        context.snapshot.config.definitions[0].scope,
        CheckScope::All
    );
    let restored: CheckRunContext =
        serde_json::from_value(serde_json::to_value(&context).unwrap()).unwrap();
    assert_eq!(restored, context);
    for (id, scope, expected) in [
        ("unit", "paths", "incompatible"),
        ("unknown", "tests", "unknown check"),
        ("unit", "changed_cases", "removed"),
        ("unit", "new_cases", "removed"),
        ("unit", "changed_files", "removed"),
    ] {
        let mut invalid = source.clone();
        invalid["task_overrides"]["scopes"] = json!({id:scope});
        let error = serde_json::from_value::<CheckRunContext>(invalid).unwrap_err();
        assert!(error.to_string().contains(expected), "{error}");
    }
    let mut legacy = source;
    legacy["planned_cases"] = json!([]);
    assert!(
        serde_json::from_value::<CheckRunContext>(legacy)
            .unwrap_err()
            .to_string()
            .contains("planned_cases")
    );
}

/// Restore diagnostic results to exercise the same typed boundary as plan recovery.
fn command(state: CheckState) -> CommandCheck {
    serde_json::from_value(json!({
        "selected":true,"id":"compiler","command":"cargo check","state":state,
        "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":"compiler failed",
        "stdout":"stdout","stderr":"stderr","output":"compiler.log","output_bytes":0,"preview":"",
        "result":{"category":"diagnostics","selection":{"paths":[]},"widened":null,"targets":[],
            "diagnostics":[
                {"severity":"error","message":"wrong type","path":"src/π.rs","range":{"start":{"line":3,"column":5}},"code":"E0308"},
                {"severity":"error","message":"linker unavailable"},
                {"severity":"error","message":"cannot parse file","path":"src/bad.rs"},
                {"severity":"warning","message":"unused value","path":"src/π.rs","range":{"start":{"line":2,"column":1}}},
                {"severity":"info","message":"additional context"}],
            "truncated":{"error":2,"warning":1},"truncated_bytes":9,"artifacts":[],
            "error":"compiler failed","protocol_error":null,"exit":1,"cancelled":false,"unsupported":false}
    })).unwrap()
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
    let check: CommandCheck = serde_json::from_value(json!({
        "selected":true,"id":"formatter","command":"prettier","state":"failed",
        "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":null,
        "stdout":"stdout","stderr":"stderr","output":"formatter.log","output_bytes":0,"preview":"",
        "result":{"category":"format","operation":"check","selection":{"paths":[]},"widened":null,
            "files":[
                {"path":"tests/money.test.ts","status":"unformatted","message":null,"diff":null},
                {"path":"src/broken.ts","status":"failed","message":"unexpected token","diff":null},
                {"path":"src/money.ts","status":"formatted","message":null,"diff":null}],
            "truncated_bytes":0,"error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false}
    }))
    .unwrap();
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
    let mut run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"test",
        "started_at_ms":1,"completed_at_ms":2,"state":"failed",
        "progress":forge_plan::verification::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[command(CheckState::Failed),command(CheckState::Passed)]
    })).unwrap();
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
    let compiler = json!({"id":"diagnostics","command":"compiler","selected":true,"state":"failed",
             "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":null,
             "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
             "reused_from":["earlier","diagnostics"],
             "result":{"category":"diagnostics","selection":{"paths":[]},"widened":null,"targets":[],
               "diagnostics":[{"severity":"warning","message":"warning text","path":"src/lib.rs",
                 "range":{"start":{"line":3,"column":4},"end":{"line":3,"column":5}},"code":"W1","source":null,"target":null,"rendered":null,"fixes":[]}],
               "truncated":{"error":2},"truncated_bytes":0,"artifacts":[],"error":null,
               "protocol_error":"missing completion","exit":1,"cancelled":false,"unsupported":false}});
    let tests = json!({"id":"tests","command":"tests","selected":true,"state":"failed",
             "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":null,
             "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
             "result":{"category":"tests","selection":{"ids":[],"affected":[]},"items":[],"widened":null,
               "cases":[
                 {"id":"passed","status":"passed","duration_ms":1,"failures":[],"item":null,"output":null,"output_truncated_bytes":0},
                 {"id":"failed","status":"failed","duration_ms":1,"failures":[{"message":"assertion failed","path":"src/test.rs","line":9}],"item":null,"output":null,"output_truncated_bytes":0},
                 {"id":"missing","status":null,"duration_ms":null,"failures":[],"item":null,"output":null,"output_truncated_bytes":0}],
               "not_found":[],"error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false,"output_truncated_bytes":0}});
    let run: CheckRun = serde_json::from_value(json!({
        "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
        "shell":"system","executable":null,"workspace":"fixture","environment_digest":"fixture",
        "started_at_ms":1,"completed_at_ms":2,"state":"failed",
        "progress":forge_plan::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[
            compiler, tests
        ]
    })).expect("valid check fixture");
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
