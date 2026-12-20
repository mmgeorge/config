//! Drive Cargo's JSON stream under the check supervisor.

pub(crate) mod message;

use crate::{
    AdapterContext, AdapterError, BuildAdapter, CargoOptions, CheckAdapter, LintAdapter,
    OutputFormat, PathSelection, ProcessSpec, RunExit, TypeCheckAdapter,
    events::{DiagnosticEvent, DiagnosticSink, TestPhase},
};
use forge_checks::explicit::Operation;
use message::CargoMessage;
use std::path::Path;

/// Bind each Cargo command to its validated scope and policy.
pub(super) enum CargoAdapter {
    Build(CargoOptions),
    Check(CargoOptions),
    Clippy(CargoOptions),
}

impl CheckAdapter for CargoAdapter {
    /// Get the key used in the adapter catalog.
    fn kind(&self) -> &'static str {
        match self {
            Self::Build(_) => "rust_build",
            Self::Check(_) => "rust_check",
            Self::Clippy(_) => "rust_clippy",
        }
    }
}

#[async_trait::async_trait]
impl BuildAdapter for CargoAdapter {
    /// Build the selected Cargo targets and retain their outputs.
    async fn build(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        self.run(context, selection, events, Operation::Run).await
    }
}

#[async_trait::async_trait]
impl TypeCheckAdapter for CargoAdapter {
    /// Check the selected crates without linking.
    async fn typecheck(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        self.run(context, selection, events, Operation::Check).await
    }
}

#[async_trait::async_trait]
impl LintAdapter for CargoAdapter {
    /// Run Clippy without applying fixes.
    async fn lint(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        self.run(context, selection, events, Operation::Check).await
    }

    async fn fix(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        if !matches!(self, Self::Clippy(_)) {
            return Err(AdapterError::Unsupported("fix requires Clippy".into()));
        }
        self.run(context, selection, events, Operation::Fix).await
    }
}

impl CargoAdapter {
    /// Stream compilation progress and collect the process even on protocol failures.
    async fn run(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
        operation: Operation,
    ) -> Result<RunExit, AdapterError> {
        if !selection.paths.is_empty() {
            return Err(AdapterError::Unsupported("Cargo file selection".into()));
        }
        let (command, options, phase) = match self {
            Self::Build(options) => ("build", options, TestPhase::Build),
            Self::Check(options) => ("check", options, TestPhase::Check),
            Self::Clippy(options) => ("clippy", options, TestPhase::Check),
        };
        let mut args = vec![command.into(), "--message-format=json".into()];
        args.extend(options.arguments(operation));
        events.accept(DiagnosticEvent::Phase {
            name: phase,
            message: None,
        })?;
        let mut process = context
            .processes
            .spawn_with_stdout_format(
                ProcessSpec {
                    program: "cargo",
                    args: &args,
                    directory: context.directory,
                    env: &[],
                    stdin: None,
                    log_stdout: true,
                },
                OutputFormat::Jsonl,
            )
            .await?;

        let mut stream = CargoStream {
            workspace: context.workspace,
            directory: context.directory,
            binary: options.bin.as_deref(),
            phase,
            finished: None,
        };
        let result = async {
            while let Some(line) = process.next_line().await? {
                stream.consume(&line, events)?;
            }
            Ok::<_, AdapterError>(())
        }
        .await;
        if let Err(error) = result {
            process.cancel();
            let cleanup = process.wait().await.err();
            return Err(match cleanup {
                Some(cleanup) => error.with_secondary(cleanup),
                None => error,
            });
        }
        let output = process.collect().await?;
        stream.finish(events, &output.exit, || output.stderr())?;
        Ok(output.exit)
    }
}

struct CargoStream<'a> {
    binary: Option<&'a str>,
    workspace: &'a Path,
    directory: &'a Path,
    phase: TestPhase,
    finished: Option<bool>,
}

impl CargoStream<'_> {
    /// Forward each recognized record once, keeping cached outputs separate from activity.
    fn consume(&mut self, line: &str, events: &mut DiagnosticSink) -> Result<(), AdapterError> {
        let Some(record) = message::decode(line, self.workspace, self.directory)? else {
            return Ok(());
        };
        if self.finished.is_some() && !matches!(record, CargoMessage::Other) {
            return Err(AdapterError::Protocol(
                "Cargo record after build-finished".into(),
            ));
        }
        match record {
            CargoMessage::Diagnostic(diagnostic) => {
                events.accept(DiagnosticEvent::Diagnostic(diagnostic))?;
            }
            CargoMessage::Finished { success } => self.finished = Some(success),
            CargoMessage::Artifact {
                package_id,
                target,
                fresh,
                executable,
                filenames,
            } => {
                let package = package_name(&package_id, &target);
                if !fresh && events.progress().message.as_deref() != Some(package) {
                    events.accept(DiagnosticEvent::Phase {
                        name: self.phase,
                        message: Some(package.into()),
                    })?;
                }
                if self.phase == TestPhase::Build {
                    // Dependencies contribute progress, but only the requested binary is a deliverable.
                    if self
                        .binary
                        .is_some_and(|name| name != target || executable.is_none())
                    {
                        return Ok(());
                    }
                    if let Some(path) = executable {
                        self.artifact(events, &path, "executable")?;
                    } else {
                        for file in filenames {
                            if matches!(
                                Path::new(&file).extension().and_then(|ext| ext.to_str()),
                                Some("rlib" | "dll" | "so" | "dylib" | "a" | "lib" | "wasm")
                            ) {
                                self.artifact(events, &file, "library")?;
                            }
                        }
                    }
                }
            }
            CargoMessage::Other => {}
        }
        Ok(())
    }

    /// Keep repository-owned outputs while excluding intermediate dependency artifacts.
    fn artifact(
        &self,
        events: &mut DiagnosticSink,
        file: &str,
        kind: &str,
    ) -> Result<(), AdapterError> {
        let file = self.directory.join(file);
        let Ok(path) = dunce::simplified(&file).strip_prefix(dunce::simplified(self.workspace))
        else {
            return Ok(());
        };
        if path
            .parent()
            .and_then(Path::file_name)
            .is_some_and(|name| name == "deps")
        {
            return Ok(());
        }
        events.accept(DiagnosticEvent::Artifact {
            path: path.to_string_lossy().replace('\\', "/"),
            kind: Some(kind.into()),
        })
    }

    /// Preserve early Cargo errors that occur before a compiler or build-finished record.
    fn finish(
        self,
        events: &mut DiagnosticSink,
        exit: &RunExit,
        stderr: impl FnOnce() -> String,
    ) -> Result<(), AdapterError> {
        if exit.success && self.finished.is_none() {
            return Err(AdapterError::Protocol(
                "Cargo omitted build-finished".into(),
            ));
        }
        if (!exit.success || self.finished == Some(false)) && events.progress().errors == 0 {
            let message = stderr();
            events.accept(DiagnosticEvent::Error {
                message: if message.trim().is_empty() {
                    "Cargo compilation failed without a compiler diagnostic".into()
                } else {
                    message
                },
            })?;
        }
        events.accept(DiagnosticEvent::Complete)
    }
}

/// Get the package name from a qualified Cargo ID when metadata is unavailable.
pub(crate) fn package_name<'a>(package_id: &'a str, target: &'a str) -> &'a str {
    package_id
        .rsplit_once('#')
        .and_then(|(_, fragment)| fragment.split_once('@'))
        .map_or(target, |(name, _)| name)
}

#[cfg(test)]
mod tests;
