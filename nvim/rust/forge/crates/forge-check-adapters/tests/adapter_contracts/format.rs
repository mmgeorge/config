use forge_check_adapters::{
    AdapterContext, AdapterError, AdapterProcesses, FormatAdapter, PathSelection, RunExit,
    RustFormatAdapter, RustFormatOptions,
    events::{FormatOperation, FormatResult, FormatSink, FormatStatus},
};
use forge_checks::CheckState;
use std::fs;
use tokio::{sync::watch, time::Instant};

/// Reconcile a formatter fixture while preserving the first invalid record.
fn result(operation: FormatOperation, lines: &[&str], exit: i32, cancelled: bool) -> FormatResult {
    let mut sink = FormatSink::new(operation, PathSelection::default()).unwrap();
    for line in lines {
        let _ = sink.accept_line(line);
    }
    sink.finish(
        Some(RunExit {
            code: Some(exit),
            success: exit == 0,
        }),
        cancelled,
    )
}

/// Enforce check/apply status semantics, completion, exit status, and declared coverage.
#[test]
fn operation_and_coverage_determine_format_outcomes() {
    let complete = r#"{"event":"complete"}"#;
    let clean = r#"{"event":"file","path":"src/a.rs","status":"formatted"}"#;
    let dirty = r#"{"event":"file","path":"src/a.rs","status":"unformatted"}"#;
    let changed = r#"{"event":"file","path":"src/a.rs","status":"changed"}"#;
    let plan = r#"{"event":"plan","files":["src/a.rs","src/b.rs"]}"#;
    for (operation, lines, exit, expected) in [
        (
            FormatOperation::Check,
            vec![clean, complete],
            0,
            CheckState::Passed,
        ),
        (
            FormatOperation::Apply,
            vec![changed, complete],
            0,
            CheckState::Passed,
        ),
        (
            FormatOperation::Check,
            vec![dirty, complete],
            0,
            CheckState::Failed,
        ),
        (
            FormatOperation::Check,
            vec![clean, complete],
            1,
            CheckState::Failed,
        ),
        (
            FormatOperation::Check,
            vec![plan, clean, complete],
            0,
            CheckState::Failed,
        ),
        (
            FormatOperation::Check,
            vec![changed, complete],
            0,
            CheckState::ConfigurationError,
        ),
        (
            FormatOperation::Apply,
            vec![dirty, complete],
            0,
            CheckState::ConfigurationError,
        ),
        (
            FormatOperation::Check,
            vec![clean],
            0,
            CheckState::ConfigurationError,
        ),
        (
            FormatOperation::Check,
            vec![],
            0,
            CheckState::ConfigurationError,
        ),
    ] {
        assert_eq!(
            result(operation, &lines, exit, false).state(),
            expected,
            "{operation:?} {lines:?}"
        );
    }
    let interrupted = result(FormatOperation::Check, &[plan, clean], 1, true);
    assert_eq!(interrupted.state(), CheckState::Interrupted);
    assert_eq!(interrupted.files[0].status, Some(FormatStatus::Formatted));
    assert_eq!(interrupted.files[1].status, None);
}

/// Reject duplicate, out-of-scope, late, and operation-incompatible records.
#[test]
fn invalid_format_records_cannot_be_hidden_by_later_completion() {
    let clean = r#"{"event":"file","path":"src/a.rs","status":"formatted"}"#;
    let plan = r#"{"event":"plan","files":["src/a.rs"]}"#;
    for lines in [
        vec![plan, plan],
        vec![clean, plan],
        vec![clean, clean],
        vec![r#"{"event":"plan","files":["src/a.rs","src/a.rs"]}"#],
        vec![r#"{"event":"plan","files":[]}"#, clean],
        vec![r#"{"event":"file","path":"../escape.rs","status":"formatted"}"#],
        vec![r#"{"event":"complete"}"#, clean],
        vec![plan, r#"{"event":"unsupported"}"#],
    ] {
        assert_eq!(
            result(FormatOperation::Check, &lines, 0, false).state(),
            CheckState::ConfigurationError
        );
    }
    let lines = [
        r#"{"event":"file","path":"src/a.rs","status":"changed","diff":"edit"}"#,
        r#"{"event":"complete"}"#,
    ];
    assert_eq!(
        result(FormatOperation::Apply, &lines, 0, false).state(),
        CheckState::ConfigurationError
    );
}

/// Reject returned unsupported errors after an adapter has already emitted events.
#[test]
fn returned_unsupported_cannot_hide_prior_format_events() {
    let mut sink = FormatSink::new(FormatOperation::Apply, PathSelection::default()).unwrap();
    sink.accept_line(r#"{"event":"output","text":"already working"}"#)
        .unwrap();
    sink.failure(&AdapterError::Unsupported("apply".into()));
    assert!(sink.finish(None, false).protocol_error.is_some());
}

/// Exercise the pinned rustfmt against a module root and an unselected child.
#[tokio::test]
async fn scoped_check_and_apply_do_not_walk_child_modules() -> anyhow::Result<()> {
    let fixture = tempfile::tempdir()?;
    let workspace = dunce::canonicalize(fixture.path())?;
    fs::write(
        workspace.join("rust-toolchain.toml"),
        include_str!("../../../../rust-toolchain.toml"),
    )?;
    let root = fixture.path().join("lib.rs");
    let child = fixture.path().join("child.rs");
    let original = "mod child;\nfn root( ){ }\n";
    let child_source = "fn child( ){ }\n";
    fs::write(&root, original)?;
    fs::write(&child, child_source)?;
    let selection = PathSelection {
        paths: vec!["lib.rs".into()],
    };
    let (_cancel, receiver) = watch::channel(false);
    let processes = AdapterProcesses::new(
        forge_checks::CheckCategory::Format,
        receiver,
        Instant::now() + std::time::Duration::from_secs(10),
        fixture.path().join("format.log"),
    );
    let context = AdapterContext {
        workspace: &workspace,
        directory: &workspace,
        processes: &processes,
        scratch: fixture.path(),
    };
    let adapter = RustFormatAdapter::new(RustFormatOptions::default());

    let mut events = FormatSink::new(FormatOperation::Check, selection.clone())?;
    let exit = adapter.check(&context, &selection, &mut events).await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Failed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].status, Some(FormatStatus::Unformatted));
    assert_eq!(fs::read_to_string(&root)?, original);
    assert_eq!(fs::read_to_string(&child)?, child_source);

    let mut events = FormatSink::new(FormatOperation::Apply, selection.clone())?;
    let exit = adapter.apply(&context, &selection, &mut events).await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Passed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].path, selection.paths[0]);
    assert_eq!(result.files[0].status, Some(FormatStatus::Changed));
    assert_eq!(fs::read_to_string(&root)?, "mod child;\nfn root() {}\n");
    assert_eq!(fs::read_to_string(&child)?, child_source);
    Ok(())
}
