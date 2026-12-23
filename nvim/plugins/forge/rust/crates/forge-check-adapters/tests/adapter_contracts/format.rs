use forge_check_adapters::{
    AdapterContext, AdapterError, AdapterProcesses, PathSelection, RunExit,
    RustFormatAdapter, RustFormatOptions,
    events::{FormatOperation, FormatResult, FormatSink, FormatStatus},
};
use forge_checks::{
    CheckState,
    adapter::AdapterConfig,
    explicit::{Definition, Selector},
};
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
    use CheckState::{ConfigurationError, Failed, Passed};
    use FormatOperation::{Apply, Check};
    for (operation, lines, exit, expected) in [
        (Check, vec![clean, complete], 0, Passed),
        (Apply, vec![changed, complete], 0, Passed),
        (Check, vec![dirty, complete], 0, Failed),
        (Check, vec![clean, complete], 1, Failed),
        (Check, vec![plan, clean, complete], 0, Failed),
        (Check, vec![changed, complete], 0, ConfigurationError),
        (Apply, vec![dirty, complete], 0, ConfigurationError),
        (Check, vec![clean], 0, ConfigurationError),
        (Check, vec![], 0, ConfigurationError),
    ] {
        assert_eq!(
            result(operation, &lines, exit, false).state(),
            expected,
            "{operation:?} {lines:?}"
        );
    }
}

#[test]
fn interrupted_format_keeps_reported_status_and_leaves_missing_files_unknown() {
    let plan = r#"{"event":"plan","files":["src/a.rs","src/b.rs"]}"#;
    let clean = r#"{"event":"file","path":"src/a.rs","status":"formatted"}"#;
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

const ORIGINAL: &str = "pub fn entry( ){ }\n";

struct FormatWorkspace {
    fixture: tempfile::TempDir,
    workspace: std::path::PathBuf,
    adapter: RustFormatAdapter,
    processes: AdapterProcesses,
    _cancel: watch::Sender<bool>,
}

impl FormatWorkspace {
    fn context(&self) -> AdapterContext<'_> {
        AdapterContext {
            workspace: &self.workspace,
            directory: &self.workspace,
            processes: &self.processes,
            scratch: self.fixture.path(),
        }
    }
}

/// Create a Cargo workspace with a nested member outside the formatter's scope.
fn format_workspace() -> Result<FormatWorkspace, Box<dyn std::error::Error>> {
    let fixture = tempfile::tempdir()?;
    let workspace = dunce::canonicalize(fixture.path())?;
    fs::write(
        workspace.join("rust-toolchain.toml"),
        include_str!("../../../../rust-toolchain.toml"),
    )?;
    fs::write(
        workspace.join("Cargo.toml"),
        "[workspace]\nmembers = ['core', 'core/vendor', 'cli']\nresolver = '3'\n",
    )?;
    for (directory, name) in [
        ("core", "notes-core"),
        ("cli", "notes-cli"),
        ("core/vendor", "vendor-parser"),
    ] {
        let root = workspace.join(directory);
        fs::create_dir_all(root.join("src"))?;
        fs::write(
            root.join("Cargo.toml"),
            format!("[package]\nname = '{name}'\nversion = '0.1.0'\nedition = '2021'\n"),
        )?;
        fs::write(root.join("src/lib.rs"), ORIGINAL)?;
    }
    let definition: Definition = serde_json::from_str(include_str!("fixtures/format.json"))?;
    let AdapterConfig::RustFormat(options) = definition.cargo_config(&Selector::All)? else {
        panic!("expected formatter")
    };
    let (_cancel, receiver) = watch::channel(false);
    let processes =
        AdapterProcesses::new(receiver, Instant::now() + std::time::Duration::from_secs(10));
    Ok(FormatWorkspace {
        fixture,
        workspace,
        adapter: RustFormatAdapter::new(options),
        processes,
        _cancel,
    })
}

/// Reject an unselected nested member before applying a file fix.
#[tokio::test]
async fn scoped_formatter_rejects_nested_member() -> Result<(), Box<dyn std::error::Error>> {
    let fixture = format_workspace()?;
    let context = fixture.context();
    let adapter = &fixture.adapter;
    let vendor = "core/vendor/src/lib.rs";
    let excluded = PathSelection { paths: vec![vendor.into()] };
    let mut events = FormatSink::new(FormatOperation::Apply, excluded.clone())?;
    assert!(matches!(adapter.run(&context, &excluded, &mut events, FormatOperation::Apply).await, Err(AdapterError::Selection(_))));
    assert_eq!(fs::read_to_string(fixture.workspace.join(vendor))?, ORIGINAL);
    Ok(())
}

/// Verify that Cargo reports differences for selected members without editing them.
#[tokio::test]
async fn scoped_formatter_checks_members_read_only() -> Result<(), Box<dyn std::error::Error>> {
    let fixture = format_workspace()?;
    let context = fixture.context();
    let adapter = &fixture.adapter;
    let all = PathSelection::default();
    let mut events = FormatSink::new(FormatOperation::Check, all.clone())?;
    let exit = adapter.run(&context, &all, &mut events, FormatOperation::Check).await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Failed);
    assert_eq!(result.files.len(), 2);
    for file in ["core/src/lib.rs", "cli/src/lib.rs"] {
        assert_eq!(fs::read_to_string(fixture.workspace.join(file))?, ORIGINAL);
    }
    Ok(())
}

/// Apply the selected members' differences without touching the excluded member.
#[tokio::test]
async fn scoped_formatter_fixes_selected_members_only() -> Result<(), Box<dyn std::error::Error>> {
    let fixture = format_workspace()?;
    let context = fixture.context();
    let adapter = &fixture.adapter;
    let vendor = "core/vendor/src/lib.rs";
    let all = PathSelection::default();
    let mut events = FormatSink::new(FormatOperation::Apply, all.clone())?;
    let exit = adapter.run(&context, &all, &mut events, FormatOperation::Apply).await?;
    assert_eq!(events.finish(Some(exit), false).state(), CheckState::Passed);
    for file in ["core/src/lib.rs", "cli/src/lib.rs"] {
        assert_eq!(fs::read_to_string(fixture.workspace.join(file))?, "pub fn entry() {}\n");
    }
    assert_eq!(fs::read_to_string(fixture.workspace.join(vendor))?, ORIGINAL);
    Ok(())
}

/// Exercise the pinned rustfmt against a module root and an unselected child.
#[tokio::test]
async fn scoped_check_and_apply_do_not_walk_child_modules() -> Result<(), Box<dyn std::error::Error>>
{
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
        receiver,
        Instant::now() + std::time::Duration::from_secs(10),
    );
    let context = AdapterContext {
        workspace: &workspace,
        directory: &workspace,
        processes: &processes,
        scratch: fixture.path(),
    };
    let adapter = RustFormatAdapter::new(RustFormatOptions::default());

    let mut events = FormatSink::new(FormatOperation::Check, selection.clone())?;
    let exit = adapter.run(&context, &selection, &mut events, FormatOperation::Check).await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Failed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].status, Some(FormatStatus::Unformatted));
    assert_eq!(fs::read_to_string(&root)?, original);
    assert_eq!(fs::read_to_string(&child)?, child_source);

    let mut events = FormatSink::new(FormatOperation::Apply, selection.clone())?;
    let exit = adapter.run(&context, &selection, &mut events, FormatOperation::Apply).await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Passed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].path, selection.paths[0]);
    assert_eq!(result.files[0].status, Some(FormatStatus::Changed));
    assert_eq!(fs::read_to_string(&root)?, "mod child;\nfn root() {}\n");
    assert_eq!(fs::read_to_string(&child)?, child_source);
    Ok(())
}
