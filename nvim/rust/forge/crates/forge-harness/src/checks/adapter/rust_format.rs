use super::{
    AdapterContext, AdapterError, CheckAdapter, FormatAdapter, PathSelection, ProcessSpec, RunExit,
    contract::validate_path,
    events::{FormatEvent, FormatOperation, FormatSink, FormatStatus},
};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeSet,
    fs,
    io::Write,
    path::{Path, PathBuf},
};

/// Rust edition used for file-scoped rustfmt calls. Cargo selects editions for workspace runs.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
enum Edition {
    #[serde(rename = "2015")]
    Rust2015,
    #[serde(rename = "2018")]
    Rust2018,
    #[serde(rename = "2021")]
    Rust2021,
    #[default]
    #[serde(rename = "2024")]
    Rust2024,
}

impl Edition {
    fn argument(self) -> &'static str {
        match self {
            Self::Rust2015 => "2015",
            Self::Rust2018 => "2018",
            Self::Rust2021 => "2021",
            Self::Rust2024 => "2024",
        }
    }
}

/// Configure the built-in Rust formatter.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct RustFormatOptions {
    /// Edition for file-scoped rustfmt runs, independent of Cargo workspace runs.
    edition: Edition,
}

/// Format selected Rust files independently, or delegate an explicit full run to Cargo.
pub struct RustFormatAdapter {
    options: RustFormatOptions,
}

impl RustFormatAdapter {
    /// Create a formatter that owns path and argument selection.
    pub fn new(options: RustFormatOptions) -> Self {
        Self { options }
    }

    async fn run(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut FormatSink,
        operation: FormatOperation,
    ) -> Result<RunExit, AdapterError> {
        if selection.paths.is_empty() {
            return workspace_format(context, events, operation).await;
        }
        let paths = selected_paths(context, selection)?;
        events.accept(FormatEvent::Plan {
            files: Some(selection.paths.clone()),
            widened: None,
        })?;
        for (relative, path) in selection.paths.iter().zip(paths) {
            let status = self.file_format(context, &path, operation).await?;
            report(events, relative.clone(), status)?;
        }
        events.accept(FormatEvent::Complete)?;
        Ok(RunExit {
            code: Some(0),
            success: true,
        })
    }

    async fn file_format(
        &self,
        context: &AdapterContext<'_>,
        path: &Path,
        operation: FormatOperation,
    ) -> Result<FormatStatus, AdapterError> {
        let original = tokio::fs::read(path).await.map_err(AdapterError::Storage)?;
        let file = path.to_str().ok_or_else(|| {
            AdapterError::Selection("rustfmt requires a UTF-8 absolute file path".into())
        })?;
        let args = [
            "--edition",
            self.options.edition.argument(),
            "--unstable-features",
            "--skip-children",
            "--quiet",
            "--emit",
            "stdout",
            "--",
            file,
        ]
        .map(str::to_owned);
        let mut process = context
            .processes
            .spawn(ProcessSpec {
                program: "rustfmt",
                args: &args,
                directory: context.directory,
                env: &[],
                stdin: None,
                log_stdout: false,
            })
            .await
            .map_err(formatter_launch)?;
        let formatted = process.stdout_bytes().await;
        let result = process.collect().await?;
        if !result.exit.success {
            return Err(AdapterError::Command {
                command: format!("rustfmt {file}"),
                code: result.exit.code,
                stderr: result.stderr(),
            });
        }
        // rustfmt emits nothing for ignored files. Do not interpret that as a deletion.
        if formatted.is_empty() || original == formatted {
            return Ok(FormatStatus::Formatted);
        }
        if operation == FormatOperation::Check {
            return Ok(FormatStatus::Unformatted);
        }

        context.processes.active()?;
        replace_file(path, &original, &formatted)?;
        Ok(FormatStatus::Changed)
    }
}

impl CheckAdapter for RustFormatAdapter {
    fn kind(&self) -> &'static str {
        "rust_format"
    }

    fn evidence_identity(&self) -> serde_json::Value {
        serde_json::json!(self.options)
    }
}

#[async_trait::async_trait]
impl FormatAdapter for RustFormatAdapter {
    async fn check(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut FormatSink,
    ) -> Result<RunExit, AdapterError> {
        self.run(context, selection, events, FormatOperation::Check)
            .await
    }

    async fn apply(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut FormatSink,
    ) -> Result<RunExit, AdapterError> {
        self.run(context, selection, events, FormatOperation::Apply)
            .await
    }
}

/// Resolve the entire selection before any file can be changed.
fn selected_paths(
    context: &AdapterContext<'_>,
    selection: &PathSelection,
) -> Result<Vec<PathBuf>, AdapterError> {
    let workspace = dunce::simplified(context.workspace);
    let directory = dunce::simplified(context.directory);
    selection
        .paths
        .iter()
        .map(|relative| {
            validate_path(relative)?;
            let path = workspace.join(relative);
            if path.extension().is_none_or(|extension| extension != "rs")
                || !path.starts_with(directory)
                || !path.is_file()
                || dunce::canonicalize(&path).ok().as_deref() != Some(path.as_path())
            {
                return Err(AdapterError::Selection(format!(
                    "{relative:?} is not a regular Rust source file inside the check directory"
                )));
            }
            Ok(path)
        })
        .collect()
}

/// Replace the named file rather than modifying any hard links to its original inode.
fn replace_file(path: &Path, original: &[u8], formatted: &[u8]) -> Result<(), AdapterError> {
    let metadata = fs::symlink_metadata(path).map_err(AdapterError::Storage)?;
    if !metadata.file_type().is_file()
        || dunce::canonicalize(path).map_err(AdapterError::Storage)? != path
        || fs::read(path).map_err(AdapterError::Storage)? != original
    {
        return Err(AdapterError::Selection(format!(
            "{} changed while rustfmt was running",
            path.display()
        )));
    }
    let parent = path.parent().expect("selected source has a parent");
    let mut temporary = tempfile::NamedTempFile::new_in(parent).map_err(AdapterError::Storage)?;
    temporary
        .write_all(formatted)
        .map_err(AdapterError::Storage)?;
    temporary
        .as_file()
        .set_permissions(metadata.permissions())
        .map_err(AdapterError::Storage)?;
    temporary
        .persist(path)
        .map_err(|error| AdapterError::Storage(error.error))?;
    Ok(())
}

/// Format the Cargo workspace only for a full selection, using Cargo's target discovery.
async fn workspace_format(
    context: &AdapterContext<'_>,
    events: &mut FormatSink,
    operation: FormatOperation,
) -> Result<RunExit, AdapterError> {
    let mut args = vec!["fmt".into(), "--all".into(), "--".into(), "-l".into()];
    if operation == FormatOperation::Check {
        args.push("--check".into());
    }
    let mut process = context
        .processes
        .spawn(ProcessSpec {
            program: "cargo",
            args: &args,
            directory: context.directory,
            env: &[],
            stdin: None,
            log_stdout: true,
        })
        .await?;
    let mut reported = BTreeSet::new();
    while let Some(line) = process.next_line().await? {
        if !line.is_empty() {
            reported.insert(workspace_relative(context, &line)?);
        }
    }
    let result = process.collect().await?;
    if !result.exit.success
        && (operation == FormatOperation::Apply
            || reported.is_empty()
            || !result.stderr().is_empty())
    {
        // Cargo can report changed paths before a later target fails.
        events.accept(FormatEvent::Error {
            message: format!(
                "cargo fmt failed (exit {:?}): {}",
                result.exit.code,
                result.stderr()
            ),
        })?;
    }
    for path in reported {
        let status = match operation {
            FormatOperation::Check => FormatStatus::Unformatted,
            FormatOperation::Apply => FormatStatus::Changed,
        };
        report(events, path, status)?;
    }
    events.accept(FormatEvent::Complete)?;
    Ok(result.exit)
}

/// Translate rustfmt's listed filename to the format contract's repository-relative path.
fn workspace_relative(context: &AdapterContext<'_>, output: &str) -> Result<String, AdapterError> {
    let path =
        dunce::canonicalize(context.directory.join(output)).map_err(AdapterError::Storage)?;
    let relative = path
        .strip_prefix(dunce::simplified(context.workspace))
        .ok()
        .and_then(Path::to_str)
        .ok_or_else(|| AdapterError::Protocol(format!("unrecognized rustfmt path: {output:?}")))?
        .replace(std::path::MAIN_SEPARATOR, "/");
    validate_path(&relative)?;
    Ok(relative)
}

fn formatter_launch(error: AdapterError) -> AdapterError {
    match error {
        AdapterError::Launch(source) if source.kind() == std::io::ErrorKind::NotFound => {
            AdapterError::ToolLaunch {
                tool: "rustfmt",
                install: "rustup component add rustfmt",
                source,
            }
        }
        other => other,
    }
}

fn report(events: &mut FormatSink, path: String, status: FormatStatus) -> Result<(), AdapterError> {
    events.accept(FormatEvent::File {
        path,
        status,
        message: None,
        diff: None,
    })
}

#[cfg(test)]
mod tests {
    use super::super::AdapterProcesses;
    use super::*;
    use crate::checks::CheckState;
    use tokio::{sync::watch, time::Instant};

    /// Exercise the pinned rustfmt against a module root and an unselected child.
    #[tokio::test]
    async fn scoped_check_and_apply_do_not_walk_child_modules() -> anyhow::Result<()> {
        let workspace = dunce::canonicalize(Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."))?;
        let fixture = tempfile::tempdir_in(&workspace)?;
        let root = fixture.path().join("lib.rs");
        let child = fixture.path().join("child.rs");
        let original = "mod child;\nfn root( ){ }\n";
        let child_source = "fn child( ){ }\n";
        fs::write(&root, original)?;
        fs::write(&child, child_source)?;
        let fixture_name = fixture.path().file_name().unwrap().to_str().unwrap();
        let selection = PathSelection {
            paths: vec![format!("{fixture_name}/lib.rs")],
        };
        let (_cancel, receiver) = watch::channel(false);
        let processes = AdapterProcesses::new(
            crate::checks::CheckCategory::Format,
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

    /// Reject stale bytes instead of replacing a more recent edit.
    #[test]
    fn apply_preserves_a_file_changed_since_formatting() -> anyhow::Result<()> {
        let fixture = tempfile::tempdir()?;
        let path = dunce::canonicalize(fixture.path())?.join("lib.rs");
        fs::write(&path, "new source")?;
        assert!(replace_file(&path, b"old source", b"formatted source").is_err());
        assert_eq!(fs::read(&path)?, b"new source");
        Ok(())
    }
}
