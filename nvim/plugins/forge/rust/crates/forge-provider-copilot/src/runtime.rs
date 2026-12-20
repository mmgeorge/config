use forge_process::process::ProcessOwner;
use forge_provider_api::ProviderError;
use copilot_sdk::{CliProgram, Client, ClientOptions};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::{path::PathBuf, process::Stdio};
use tokio::sync::Mutex;

use super::file_change::SpillDirectory;
use super::handle::CopilotClient;

enum Shutdown {
    Idle,
    Running(tokio::task::JoinHandle<Result<(), std::sync::Arc<ProviderError>>>),
    Complete(Result<(), std::sync::Arc<ProviderError>>),
}

#[derive(Clone)]
enum RuntimeClient {
    Unvalidated(CopilotClient),
    Ready {
        client: super::handle::CopilotClient,
        _validation: forge_provider_api::version::ValidatedRuntime,
    },
}

impl RuntimeClient {
    /// Get the transport for resource collection regardless of validation state.
    fn client(&self) -> &CopilotClient {
        match self {
            Self::Unvalidated(client) => client,
            Self::Ready { client, .. } => client,
        }
    }
}

/// Owns the native client process and retains its collection task across waiter cancellation.
pub struct CopilotRuntime {
    command: Vec<String>,
    client: Mutex<Option<RuntimeClient>>,
    initializing: Mutex<()>,
    starts: AtomicU64,
    closed: AtomicBool,
    cancelled: tokio_util::sync::CancellationToken,
    process: Mutex<Option<Box<dyn process_wrap::tokio::ChildWrapper>>>,
    shutdown: Mutex<Shutdown>,
    pub(super) recovery: Mutex<()>,
}

impl CopilotRuntime {
    pub fn new(command: Vec<String>) -> Self {
        Self {
            command,
            client: Mutex::new(None),
            initializing: Mutex::new(()),
            starts: AtomicU64::new(0),
            closed: AtomicBool::new(false),
            cancelled: tokio_util::sync::CancellationToken::new(),
            process: Mutex::new(None),
            shutdown: Mutex::new(Shutdown::Idle),
            recovery: Mutex::new(()),
        }
    }

    pub fn close_admission(&self) {
        self.closed.store(true, Ordering::Release);
        self.cancelled.cancel();
    }

    /// Report whether this runtime refuses every later open.
    pub(super) fn admission_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    /// Bind an externally supplied transport before this runtime starts a client.
    pub(super) async fn attach_streams<R, W>(
        &self,
        reader: R,
        writer: W,
        workspace: PathBuf,
        spill_directory: Option<SpillDirectory>,
    ) -> Result<(), ProviderError>
    where
        R: tokio::io::AsyncRead + Unpin + Send + 'static,
        W: tokio::io::AsyncWrite + Unpin + Send + 'static,
    {
        let _initializing = self.initializing.lock().await;
        let mut client = self.client.lock().await;
        if self.closed.load(Ordering::Acquire) || client.is_some() {
            return Err(provider_failure(
                forge_provider_api::error::ProviderOperation::ThreadOpen,
                forge_provider_api::error::ProviderFailureKind::Rejected,
            ));
        }
        *client = Some(RuntimeClient::Unvalidated(CopilotClient::new(
            Client::from_streams(copilot_sdk::ClientMode::CodingAgent, reader, writer, workspace).map_err(|error| {
                super::error::sdk_failure(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    forge_provider_api::error::ProviderFailureKind::Transport,
                    error,
                )
            })?,
            spill_directory,
        )));
        Ok(())
    }

    /// Start and validate one runtime while keeping transport ownership visible to shutdown.
    pub async fn client(
        &self,
        workspace: &str,
    ) -> Result<super::handle::CopilotClient, ProviderError> {
        self.client_with_process_owner(workspace, None).await
    }

    /// Start a configured CLI under the binding's process owner when one was supplied.
    pub(super) async fn client_with_process_owner(
        &self,
        workspace: &str,
        owner: Option<&dyn ProcessOwner>,
    ) -> Result<CopilotClient, ProviderError> {
        let _initializing = self.initializing.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(provider_failure(
                forge_provider_api::error::ProviderOperation::ThreadOpen,
                forge_provider_api::error::ProviderFailureKind::Rejected,
            ));
        }
        let current = self.client.lock().await.clone();
        let transport = match current {
            Some(RuntimeClient::Ready { client, .. }) => {
                client.ensure_healthy()?;
                return Ok(client);
            }
            Some(RuntimeClient::Unvalidated(client)) => client,
            None => {
                let native = tokio::select! {
                    biased;
                    () = self.cancelled.cancelled() => Err(ProviderError::Cancelled),
                    started = self.start(workspace, owner) => started,
                };
                let started = match native {
                    Ok(client) => client,
                    Err(error) => {
                        self.stop_process().await?;
                        return Err(error);
                    }
                };
                self.starts.fetch_add(1, Ordering::Relaxed);
                if self.closed.load(Ordering::Acquire) {
                    started.force_stop();
                    self.stop_process().await?;
                    return Err(provider_failure(
                        forge_provider_api::error::ProviderOperation::ThreadOpen,
                        forge_provider_api::error::ProviderFailureKind::Rejected,
                    ));
                }
                *self.client.lock().await = Some(RuntimeClient::Unvalidated(started.clone()));
                started
            }
        };
        let validation = tokio::select! {
            biased;
            () = self.cancelled.cancelled() => Err(ProviderError::Cancelled),
            validation = validate_version(&transport.inner, &self.command) => validation,
        };
        let validation = match validation {
            Ok(validation) => validation,
            Err(error) => {
                transport.force_stop();
                self.client.lock().await.take();
                self.stop_process().await?;
                return Err(error);
            }
        };
        let mut state = self.client.lock().await;
        if self.closed.load(Ordering::Acquire) {
            transport.force_stop();
            state.take();
            self.stop_process().await?;
            return Err(provider_failure(
                forge_provider_api::error::ProviderOperation::ThreadOpen,
                forge_provider_api::error::ProviderFailureKind::Rejected,
            ));
        }
        let client = transport;
        *state = Some(RuntimeClient::Ready {
            client: client.clone(),
            _validation: validation,
        });
        Ok(client)
    }

    async fn start(
        &self,
        workspace: &str,
        owner: Option<&dyn ProcessOwner>,
    ) -> Result<CopilotClient, ProviderError> {
        let spill_directory = SpillDirectory::new().ok();
        let explicit = self.command.first().map(PathBuf::from);
        let configured = explicit.clone().or_else(|| {
            std::env::var_os("COPILOT_CLI_PATH")
                .map(PathBuf::from)
                .filter(|path| path.is_file())
        });
        if let (Some(owner), Some(program)) = (owner, configured) {
            let mut command = tokio::process::Command::new(program);
            command
                .args(self.command.iter().skip(1))
                .args(["--server", "--stdio", "--no-auto-update"])
                .current_dir(workspace)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::null());
            if let Some(directory) = &spill_directory {
                command.envs(directory.environment());
            }
            let mut process = owner.spawn(command).map_err(|_| process_error())?;
            let writer = process
                .stdin()
                .take()
                .expect("configured Copilot stdin is piped");
            let reader = process
                .stdout()
                .take()
                .expect("configured Copilot stdout is piped");
            let client =
                Client::from_streams(copilot_sdk::ClientMode::CodingAgent, reader, writer, workspace.into()).map_err(start_error)?;
            *self.process.lock().await = Some(process);
            client
                .verify_protocol_version()
                .await
                .map_err(start_error)?;
            return Ok(CopilotClient::new(client, spill_directory));
        }
        if let Some(owner) = owner {
            owner.register_external().map_err(|_| process_error())?;
        }
        let mut options = copilot_sdk::SpawnedProcessOptions::new().with_working_directory(workspace);
        if let Some(directory) = &spill_directory {
            // The SDK replaces the entire process environment when given overrides.
            // Match Command::envs on the supervised path, including login discovery.
            let spill = directory.environment().map(|(name, path)| {
                (std::ffi::OsString::from(name), path.as_os_str().to_owned())
            });
            options = options.with_env(std::env::vars_os().chain(spill));
        }
        if let Some(program) = explicit {
            options = options.with_program(CliProgram::Path(program));
            if self.command.len() > 1 {
                options = options.with_args(self.command.iter().skip(1));
            }
        }
        let options = ClientOptions::new(copilot_sdk::ClientMode::CodingAgent)
            .with_runtime(copilot_sdk::RuntimeConnection::SpawnedStdio(options));
        let client = Client::start(options).await.map_err(start_error)?;
        if let (Some(owner), Some(process_id)) = (owner, client.pid()) {
            owner
                .adopt_external(process_id)
                .map_err(|_| process_error())?;
        }
        Ok(CopilotClient::new(client, spill_directory))
    }

    async fn stop_process(&self) -> Result<(), ProviderError> {
        let mut retained = self.process.lock().await;
        if let Some(process) = retained.as_mut() {
            Box::into_pin(process.kill()).await.map_err(|_| {
                process_error()
                    .for_operation(forge_provider_api::error::ProviderOperation::ThreadClose)
            })?;
        }
        retained.take();
        Ok(())
    }

    /// Revoke an open still waiting for the SDK, including before it returns a native binding.
    pub(super) async fn terminate_opening(&self) -> Result<(), ProviderError> {
        self.close_admission();
        match self.client.lock().await.as_ref() {
            Some(RuntimeClient::Ready { client, .. }) => {
                client
                    .generation
                    .fail(forge_provider_api::ObservationFailure::LifecycleUnavailable);
            }
            Some(RuntimeClient::Unvalidated(client)) => client.force_stop(),
            None => {}
        }
        self.stop_process().await
    }

    /// Identify the failed cached client without starting or replacing any native work.
    pub async fn failed_generation(&self) -> Option<super::client_generation::FailedGeneration> {
        let client = self.client.lock().await.clone();
        match client {
            Some(RuntimeClient::Ready { client, .. }) => {
                client.generation.failed_after_fencing().await
            }
            Some(RuntimeClient::Unvalidated(_)) | None => None,
        }
    }

    /// Collect only the failed cached client after its affected callback owners are fenced.
    pub async fn collect_failed_client(
        &self,
        failed: &super::client_generation::FailedGeneration,
    ) -> Result<super::client_generation::CollectedClient, ProviderError> {
        let current = {
            let _initializing = self.initializing.lock().await;
            self.client.lock().await.clone()
        };
        match current {
            Some(RuntimeClient::Ready { client, .. }) if failed.matches(&client.generation) => {
                self.stop_process().await?;
                client.generation.collect(failed).await
            }
            Some(RuntimeClient::Ready { .. }) | Some(RuntimeClient::Unvalidated(_)) | None => {
                Err(provider_failure(
                    forge_provider_api::error::ProviderOperation::ThreadOpen,
                    forge_provider_api::error::ProviderFailureKind::Rejected,
                ))
            }
        }
    }

    /// Retire the stopped cache entry only after all of its registered session work is joined.
    pub async fn finish_recovery(
        &self,
        sessions: super::client_generation::CollectedSessions,
    ) -> Result<(), ProviderError> {
        let _initializing = self.initializing.lock().await;
        let mut current = self.client.lock().await;
        match current.as_ref() {
            Some(RuntimeClient::Ready { client, .. })
                if sessions.failed_generation().matches(&client.generation) =>
            {
                current.take();
                Ok(())
            }
            Some(RuntimeClient::Ready { .. }) | Some(RuntimeClient::Unvalidated(_)) | None => {
                Err(provider_failure(
                    forge_provider_api::error::ProviderOperation::Shutdown,
                    forge_provider_api::error::ProviderFailureKind::Rejected,
                ))
            }
        }
    }

    pub async fn shutdown(&self) -> Result<(), ProviderError> {
        self.close_admission();
        let _initializing = self.initializing.lock().await;
        let mut shutdown = self.shutdown.lock().await;
        if matches!(*shutdown, Shutdown::Idle | Shutdown::Complete(Err(_))) {
            let client = self.client.lock().await.clone();
            *shutdown = Shutdown::Running(tokio::spawn(async move {
                match client {
                    Some(client) => client.client().stop().await.map_err(|error| {
                        std::sync::Arc::new(super::error::shutdown_failure(error))
                    }),
                    None => Ok(()),
                }
            }));
        }
        if let Shutdown::Running(task) = &mut *shutdown {
            let result = task.await.unwrap_or_else(|_| {
                Err(std::sync::Arc::new(provider_failure(
                    forge_provider_api::error::ProviderOperation::Shutdown,
                    forge_provider_api::error::ProviderFailureKind::Runtime,
                )))
            });
            *shutdown = Shutdown::Complete(result);
        }
        if let Shutdown::Complete(Err(error)) = &*shutdown {
            return Err(error.as_ref().clone());
        }
        self.stop_process().await?;
        self.client.lock().await.take();
        Ok(())
    }

    /// Create an independent cleanup owner using the same native command.
    ///
    /// The caller must collect this owner's client even when history deletion fails.
    pub(super) fn cleanup_runtime(&self) -> Self {
        Self::new(self.command.clone())
    }
}

fn process_error() -> ProviderError {
    provider_failure(
        forge_provider_api::error::ProviderOperation::ThreadOpen,
        forge_provider_api::error::ProviderFailureKind::Runtime,
    )
}

fn start_error(error: copilot_sdk::Error) -> ProviderError {
    let kind = if matches!(
        error.kind(),
        copilot_sdk::ErrorKind::BinaryNotFound { .. }
    ) {
        forge_provider_api::error::ProviderFailureKind::Runtime
    } else {
        forge_provider_api::error::ProviderFailureKind::Transport
    };
    super::error::sdk_failure(
        forge_provider_api::error::ProviderOperation::ThreadOpen,
        kind,
        error,
    )
}

fn provider_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderFailureKind,
) -> ProviderError {
    ProviderError::from(forge_provider_api::error::ProviderFailure::new(
        operation, kind,
    ))
}

/// Validate the actual native client before retained or isolated session creation.
pub(crate) async fn validate_version(
    client: &Client,
    command: &[String],
) -> Result<forge_provider_api::version::ValidatedRuntime, ProviderError> {
    let requirement = forge_provider_api::version::RuntimeRequirement::new(
        super::REGISTRATION.identity(),
        command
            .first()
            .map(PathBuf::from)
            .unwrap_or_else(|| "SDK-managed Copilot".into()),
        semver::Version::new(1, 0, 129),
    );
    let status = super::operation::wait(crate::transport::request::call::<Status>(
        client,
        "status.get",
        None::<()>,
    ))
    .await?
    .map_err(|_| {
        requirement.probe_failed(forge_provider_api::version::RuntimeProbeFailure::Unavailable)
    })?;
    #[derive(serde::Deserialize)]
    struct Status {
        version: Option<String>,
    }
    let version = status.ok().and_then(|status| status.version);
    Ok(requirement.validate(version.as_deref())?)
}
