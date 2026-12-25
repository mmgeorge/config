//! Run bundled Antigravity CLI queries with the binding's native configuration.

use super::{AcpConnectionError, AcpLaunch, ProcessExit, profile_arguments};
use async_trait::async_trait;
use std::collections::BTreeMap;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::io::AsyncReadExt;
use tokio::sync::Mutex;

/// Retain the process context needed to query the same account as the ACP session.
pub(crate) struct AcpCliLaunch {
    program: String,
    environment: BTreeMap<String, String>,
    workspace: String,
    profile: Option<std::path::PathBuf>,
    process_owner: Option<Arc<dyn forge_process::process::ProcessOwner>>,
}

/// Fence CLI launch against removal of the profile it needs.
struct AcpCliProcess {
    closing: tokio_util::sync::CancellationToken,
    operation: forge_provider_api::ProviderOperation,
    process: Mutex<Option<Box<dyn process_wrap::tokio::ChildWrapper>>>,
    collected: std::sync::atomic::AtomicBool,
}

/// Retain a CLI command's exit status without exposing its stderr contents.
#[derive(Debug, thiserror::Error)]
#[error("Antigravity CLI command exited with status {status}")]
struct CliCommandExitError {
    status: std::process::ExitStatus,
}

#[async_trait]
impl forge_provider_runtime::resource_cleanup::NativeResource for AcpCliProcess {
    async fn shutdown(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.collect(ProcessExit::Wait).await
    }

    async fn terminate(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.collect(ProcessExit::Kill).await
    }

    fn is_collected(&self) -> bool {
        self.collected.load(Ordering::Acquire)
    }
}

impl AcpCliProcess {
    async fn collect(&self, exit: ProcessExit) -> Result<(), forge_provider_api::ProviderError> {
        self.closing.cancel();
        let mut process = self.process.lock().await;
        if let Some(child) = process.as_mut() {
            exit.collect(child.as_mut()).await.map_err(|source| {
                crate::error::acp(
                    AcpConnectionError::Process {
                        operation: "collect Antigravity CLI query",
                        source,
                    },
                    self.operation,
                )
            })?;
            *process = None;
        }
        self.collected.store(true, Ordering::Release);
        Ok(())
    }
}

impl AcpCliLaunch {
    /// Prepare a CLI launch only for the bundled CLI with recognized ACP arguments.
    pub(crate) fn from_acp(launch: &AcpLaunch<'_>) -> Option<Self> {
        if launch.connector.is_some() {
            return None;
        }
        let [program, acp, options @ ..] = launch.command else {
            return None;
        };
        let executable = Path::new(program).file_name()?.to_str()?;
        if !(executable.eq_ignore_ascii_case("agy") || executable.eq_ignore_ascii_case("agy.exe"))
            || acp != "acp"
            || !(options.is_empty() || options == ["--process-per-session"])
        {
            return None;
        }
        Some(Self {
            program: program.clone(),
            environment: launch.environment.clone(),
            workspace: launch.workspace.to_owned(),
            profile: launch.profile.map(Path::to_owned),
            process_owner: launch.process_owner.clone(),
        })
    }

    /// Retain process collection on interruption or failure.
    pub(crate) async fn query(
        &self,
        operation: forge_provider_api::ProviderOperation,
        context: &forge_provider_api::OperationContext,
        binding_closed: impl Future<Output = ()>,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Option<Vec<u8>>, forge_provider_api::ProviderError> {
        use forge_provider_api::{
            FailureDisposition, ProviderOperationError, ProviderErrorKind, ProviderOperation,
            ProviderPhase,
        };
        use forge_provider_runtime::resource_cleanup::NativeResource;
        let runtime_failure = || ProviderOperationError::new(operation, ProviderErrorKind::Runtime);
        let binding_closed_failure =
            || ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed);
        let arguments = match operation {
            ProviderOperation::McpList => vec!["mcp".into(), "list".into()],
            ProviderOperation::UsageRead => vec!["usage".into(), "--json".into()],
            _ => return Err(runtime_failure().into()),
        };
        let mut command = forge_process::process::command(&self.program, &arguments);
        if let Some(profile) = &self.profile {
            if operation == ProviderOperation::UsageRead {
                profile_arguments(&mut command, profile);
            } else {
                // Catalog subcommands reject --gemini-dir. Use the same profile
                // through the CLI's configuration directory setting.
                command.env("ANTIGRAVITY_GEMINI_DIR", profile);
            }
        }
        command
            .envs(&self.environment)
            .current_dir(&self.workspace)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped());
        let resources = Arc::new(AcpCliProcess {
            closing: tokio_util::sync::CancellationToken::new(),
            operation,
            process: Mutex::new(None),
            collected: std::sync::atomic::AtomicBool::new(false),
        });
        let mut process = resources.process.lock().await;
        // Register while holding the slot so cleanup sees either the admitted child or no launch.
        cleanup.retain_native(resources.clone());

        let output = async {
            context.check_admission(operation)?;
            if !cleanup.is_admitting() {
                return Err(binding_closed_failure().into());
            }
            let child = match &self.process_owner {
                Some(owner) => owner.spawn(command),
                None => forge_process::process::spawn_owned(command),
            }
            .map_err(|source| {
                forge_provider_api::ProviderError::from(runtime_failure()).with_source(source)
            })?;
            let child = process.insert(child);
            let mut stdout = child.stdout().take().ok_or_else(runtime_failure)?;
            let mut stderr = child.stderr().take().ok_or_else(runtime_failure)?;
            let mut response = Vec::new();
            let mut diagnostics = Vec::new();
            let (status, _, _) = tokio::try_join!(
                child.wait(),
                stdout.read_to_end(&mut response),
                stderr.read_to_end(&mut diagnostics),
            )
            .map_err(|source| {
                forge_provider_api::ProviderError::from(runtime_failure()).with_source(source)
            })?;
            process.take();
            if status.success() {
                return Ok(Some(response));
            }
            let diagnostics = String::from_utf8_lossy(&diagnostics);
            if diagnostics.lines().any(|line| {
                [
                    "flags provided but not defined: -gemini-dir",
                    "flags provided but not defined: -cli_dir_name",
                    "flags provided but not defined: -agent",
                ]
                .iter()
                .any(|message| line.ends_with(message))
            }) {
                return Ok(None);
            }
            Err(forge_provider_api::ProviderError::from(runtime_failure())
                .with_source(CliCommandExitError { status }))
        };
        let result = tokio::select! {
            biased;
            interruption = context.interrupted() => Err(interruption.failure(
                operation, ProviderPhase::ReadingResult, FailureDisposition::Unchanged,
            )),
            _ = binding_closed => Err(binding_closed_failure().into()),
            _ = resources.closing.cancelled() => Err(binding_closed_failure().into()),
            result = output => result,
        };
        drop(process);
        if resources.closing.is_cancelled() {
            return result;
        }
        match (result, resources.shutdown().await) {
            (Ok(value), Ok(())) => Ok(value),
            (Err(error), Ok(())) => Err(error),
            (Ok(_), Err(cleanup)) => Err(cleanup),
            (Err(primary), Err(cleanup)) => Err(forge_provider_api::ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cleanup],
            }),
        }
    }
}

