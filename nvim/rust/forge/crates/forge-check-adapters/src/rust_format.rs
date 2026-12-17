use super::{
    AdapterContext, AdapterError, CheckAdapter, FormatAdapter, PathSelection, ProcessSpec, RunExit,
    contract::validate_path,
    events::{FormatEvent, FormatOperation, FormatSink, FormatStatus},
};
use forge_checks::adapter::RustFormatOptions;
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    io::Write,
    path::{Path, PathBuf},
};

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
        let packages = match self.options.packages() {
            Some(names) => Some(PackageScope::load(context, names).await?),
            None => None,
        };
        let discover = selection.paths.is_empty();
        let discovered;
        let selection = if discover {
            let (exit, reported) = workspace_format(context, &self.options, operation, events).await?;
            if packages.is_none() {
                for path in reported {
                    let status = match operation {
                        FormatOperation::Check => FormatStatus::Unformatted,
                        FormatOperation::Apply => FormatStatus::Changed,
                    };
                    report(events, path, status)?;
                }
                events.accept(FormatEvent::Complete)?;
                return Ok(exit);
            }
            discovered = PathSelection { paths: reported.into_iter().collect() };
            &discovered
        } else {
            selection
        };
        let paths = selected_paths(context, selection)?;
        let editions = paths.iter().map(|path| match &packages {
            Some(scope) => scope.edition(path),
            None => Ok(self.options.edition_argument()),
        }).collect::<Result<Vec<_>, _>>()?;
        events.accept(FormatEvent::Plan {
            files: Some(selection.paths.clone()),
            widened: None,
        })?;
        for ((relative, path), edition) in selection.paths.iter().zip(paths).zip(editions) {
            let status = if discover && operation == FormatOperation::Check {
                FormatStatus::Unformatted
            } else {
                Self::file_format(context, &path, edition, operation).await?
            };
            report(events, relative.clone(), status)?;
        }
        events.accept(FormatEvent::Complete)?;
        Ok(RunExit {
            code: Some(0),
            success: true,
        })
    }

    async fn file_format(
        context: &AdapterContext<'_>,
        path: &Path,
        edition: &str,
        operation: FormatOperation,
    ) -> Result<FormatStatus, AdapterError> {
        let original = tokio::fs::read(path).await.map_err(AdapterError::Storage)?;
        let file = path.to_str().ok_or_else(|| {
            AdapterError::Selection("rustfmt requires a UTF-8 absolute file path".into())
        })?;
        let args = [
            "--edition",
            edition,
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

/// Match exact Cargo member manifests so a nested crate cannot inherit its parent's scope.
struct PackageScope(BTreeMap<PathBuf, String>);

impl PackageScope {
    /// Resolve selected workspace members with the same Cargo project as the formatter.
    async fn load(context: &AdapterContext<'_>, names: &[String]) -> Result<Self, AdapterError> {
        let args = ["metadata", "--format-version", "1", "--no-deps", "--offline"].map(str::to_owned);
        let mut process = context.processes.spawn(ProcessSpec {
            program: "cargo",
            args: &args,
            directory: context.directory,
            env: &[],
            stdin: None,
            log_stdout: false,
        }).await?;
        let output = process.stdout_bytes().await;
        let result = process.collect().await?;
        if !result.exit.success {
            return Err(AdapterError::Command {
                command: "cargo metadata".into(),
                code: result.exit.code,
                stderr: result.stderr(),
            });
        }
        let metadata: Metadata = serde_json::from_slice(&output)
            .map_err(|error| AdapterError::protocol_source("invalid Cargo metadata", error))?;
        let mut manifests = BTreeMap::new();
        for name in names {
            let package = metadata.packages.iter().find(|package| &package.name == name)
                .ok_or_else(|| AdapterError::Selection(format!("unknown workspace package {name:?}")))?;
            let path = dunce::canonicalize(&package.manifest_path).map_err(AdapterError::Storage)?;
            if !path.starts_with(dunce::simplified(context.directory)) {
                return Err(AdapterError::Selection(format!("package {name:?} is outside the check directory")));
            }
            manifests.insert(path, package.edition.clone());
        }
        Ok(Self(manifests))
    }

    /// Require the nearest manifest to belong to the selected workspace members.
    fn edition(&self, path: &Path) -> Result<&str, AdapterError> {
        for directory in path.ancestors().skip(1) {
            let manifest = directory.join("Cargo.toml");
            if manifest.try_exists().map_err(AdapterError::Storage)? {
                if let Some(edition) = self.0.get(&manifest) {
                    return Ok(edition);
                }
                break;
            }
        }
        Err(AdapterError::Selection(format!(
            "{} is outside the selected Cargo packages", path.display()
        )))
    }
}

#[derive(Deserialize)]
struct Metadata {
    packages: Vec<Package>,
}

#[derive(Deserialize)]
struct Package {
    name: String,
    manifest_path: PathBuf,
    edition: String,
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

/// Discover package differences read-only because module paths can cross package boundaries.
async fn workspace_format(
    context: &AdapterContext<'_>,
    options: &RustFormatOptions,
    operation: FormatOperation,
    events: &mut FormatSink,
) -> Result<(RunExit, BTreeSet<String>), AdapterError> {
    let mut args = options.arguments();
    args.extend(["--".into(), "-l".into()]);
    let check = operation == FormatOperation::Check || options.packages().is_some();
    if check {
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
        && (!check || result.exit.code != Some(1) || reported.is_empty() || !result.stderr().is_empty())
    {
        let error = AdapterError::Command {
            command: "cargo fmt".into(),
            code: result.exit.code,
            stderr: result.stderr(),
        };
        if options.packages().is_some() {
            return Err(error);
        }
        events.failure(&error);
    }
    Ok((result.exit, reported))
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
    use super::*;

    /// Reject stale bytes instead of replacing a more recent edit.
    #[test]
    fn apply_preserves_a_file_changed_since_formatting() -> Result<(), Box<dyn std::error::Error>> {
        let fixture = tempfile::tempdir()?;
        let path = dunce::canonicalize(fixture.path())?.join("lib.rs");
        fs::write(&path, "new source")?;
        assert!(replace_file(&path, b"old source", b"formatted source").is_err());
        assert_eq!(fs::read(&path)?, b"new source");
        Ok(())
    }
}
