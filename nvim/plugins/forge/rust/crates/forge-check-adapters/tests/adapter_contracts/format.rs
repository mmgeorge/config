use forge_check_adapters::{
    AdapterContext, AdapterError, AdapterProcesses, PathSelection, RunExit, RustFormatAdapter,
    RustFormatOptions,
    events::{FormatOperation, FormatResult, FormatSink, FormatStatus},
};
use forge_checks::{
    CheckState,
    adapter::AdapterConfig,
    explicit::{Definition, Selector},
};
use std::fs;
use tokio::{sync::watch, time::Instant};

/// Finish a run that planned files and then reported some of them.
fn result(
    operation: FormatOperation,
    planned: &[&str],
    reported: &[(&str, FormatStatus)],
    complete: bool,
    code: i32,
    cancelled: bool,
) -> FormatResult {
    let mut sink = FormatSink::new(operation);
    if !planned.is_empty() {
        let files: Vec<_> = planned.iter().map(|path| (*path).to_owned()).collect();
        sink.plan(&files).unwrap();
    }
    for (path, status) in reported {
        sink.report((*path).into(), *status).unwrap();
    }
    if complete {
        sink.complete();
    }
    sink.finish(
        Some(RunExit {
            code: Some(code),
            success: code == 0,
        }),
        cancelled,
    )
}

/// File status, exit status, completion and unreported files determine the outcome.
#[test]
fn operation_and_coverage_determine_format_outcomes() {
    use CheckState::{ConfigurationError, Failed, Passed};
    use FormatOperation::{Apply, Check};
    let clean = [("src/a.rs", FormatStatus::Formatted)];
    let dirty = [("src/a.rs", FormatStatus::Unformatted)];
    let changed = [("src/a.rs", FormatStatus::Changed)];
    let both = ["src/a.rs", "src/b.rs"];
    for (operation, planned, reported, complete, code, expected) in [
        (Check, &[][..], &clean[..], true, 0, Passed),
        (Apply, &[], &changed, true, 0, Passed),
        (Check, &[], &dirty, true, 0, Failed),
        (Check, &[], &clean, true, 1, Failed),
        (Check, &both, &clean, true, 0, Failed),
        (Check, &[], &clean, false, 0, ConfigurationError),
        (Check, &[], &[], false, 0, ConfigurationError),
    ] {
        assert_eq!(
            result(operation, planned, reported, complete, code, false).state(),
            expected,
            "{operation:?} {planned:?} {reported:?} complete={complete} code={code}"
        );
    }
    assert!(
        FormatSink::new(Check)
            .report("../escape.rs".into(), FormatStatus::Formatted)
            .is_err()
    );
}

#[test]
fn interrupted_format_keeps_reported_status_and_leaves_missing_files_unknown() {
    let interrupted = result(
        FormatOperation::Check,
        &["src/a.rs", "src/b.rs"],
        &[("src/a.rs", FormatStatus::Formatted)],
        false,
        1,
        true,
    );
    assert_eq!(interrupted.state(), CheckState::Interrupted);
    assert_eq!(interrupted.files[0].status, Some(FormatStatus::Formatted));
    assert_eq!(interrupted.files[1].status, None);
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
    let processes = AdapterProcesses::new(
        receiver,
        Instant::now() + std::time::Duration::from_secs(10),
    );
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
    let excluded = PathSelection {
        paths: vec![vendor.into()],
    };
    let mut events = FormatSink::new(FormatOperation::Apply);
    assert!(matches!(
        adapter
            .run(&context, &excluded, &mut events, FormatOperation::Apply)
            .await,
        Err(AdapterError::Selection(_))
    ));
    assert_eq!(
        fs::read_to_string(fixture.workspace.join(vendor))?,
        ORIGINAL
    );
    Ok(())
}

/// Verify that Cargo reports differences for selected members without editing them.
#[tokio::test]
async fn scoped_formatter_checks_members_read_only() -> Result<(), Box<dyn std::error::Error>> {
    let fixture = format_workspace()?;
    let context = fixture.context();
    let adapter = &fixture.adapter;
    let all = PathSelection::default();
    let mut events = FormatSink::new(FormatOperation::Check);
    let exit = adapter
        .run(&context, &all, &mut events, FormatOperation::Check)
        .await?;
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
    let mut events = FormatSink::new(FormatOperation::Apply);
    let exit = adapter
        .run(&context, &all, &mut events, FormatOperation::Apply)
        .await?;
    assert_eq!(events.finish(Some(exit), false).state(), CheckState::Passed);
    for file in ["core/src/lib.rs", "cli/src/lib.rs"] {
        assert_eq!(
            fs::read_to_string(fixture.workspace.join(file))?,
            "pub fn entry() {}\n"
        );
    }
    assert_eq!(
        fs::read_to_string(fixture.workspace.join(vendor))?,
        ORIGINAL
    );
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

    let mut events = FormatSink::new(FormatOperation::Check);
    let exit = adapter
        .run(&context, &selection, &mut events, FormatOperation::Check)
        .await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Failed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].status, Some(FormatStatus::Unformatted));
    assert_eq!(fs::read_to_string(&root)?, original);
    assert_eq!(fs::read_to_string(&child)?, child_source);

    let mut events = FormatSink::new(FormatOperation::Apply);
    let exit = adapter
        .run(&context, &selection, &mut events, FormatOperation::Apply)
        .await?;
    let result = events.finish(Some(exit), false);
    assert_eq!(result.state(), CheckState::Passed);
    assert_eq!(result.files.len(), 1);
    assert_eq!(result.files[0].path, selection.paths[0]);
    assert_eq!(result.files[0].status, Some(FormatStatus::Changed));
    assert_eq!(fs::read_to_string(&root)?, "mod child;\nfn root() {}\n");
    assert_eq!(fs::read_to_string(&child)?, child_source);
    Ok(())
}
