use copilot_sdk::{CliProgram, Client, ClientOptions};
use forge_process::process::ProcessOwner;
use forge_provider_api::ProviderError;
use forge_provider_api::registry::InstanceLossReporter;
use forge_provider_runtime::running_operation;
use std::sync::atomic::{AtomicBool, Ordering};
use std::{path::PathBuf, process::Stdio, sync::Arc};
use tokio::sync::Mutex;

use super::client::CopilotClient;
use super::file_change::SpillDirectory;

enum Shutdown {
    Idle,
    Running(tokio::task::JoinHandle<Result<(), std::sync::Arc<ProviderError>>>),
    Complete(Result<(), std::sync::Arc<ProviderError>>),
}

#[derive(Clone)]
enum RuntimeClient {
    Unvalidated(CopilotClient),
    Ready {
        client: super::client::CopilotClient,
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
pub(crate) struct CopilotRuntime {
    command: Vec<String>,
    workspace: Option<PathBuf>,
    client: Mutex<Option<RuntimeClient>>,
    initializing: Mutex<()>,
    owner: Option<Arc<dyn ProcessOwner>>,
    loss: InstanceLossReporter,
    closed: AtomicBool,
    cancelled: tokio_util::sync::CancellationToken,
    process: Arc<Mutex<Option<Box<dyn process_wrap::tokio::ChildWrapper>>>>,
    shutdown: Mutex<Shutdown>,
}

impl CopilotRuntime {
    pub(crate) fn new(command: Vec<String>) -> Self {
        Self {
            command,
            workspace: None,
            client: Mutex::new(None),
            initializing: Mutex::new(()),
            owner: None,
            loss: InstanceLossReporter::default(),
            closed: AtomicBool::new(false),
            cancelled: tokio_util::sync::CancellationToken::new(),
            process: Arc::new(Mutex::new(None)),
            shutdown: Mutex::new(Shutdown::Idle),
        }
    }

    pub(crate) fn close_admission(&self) {
        self.closed.store(true, Ordering::Release);
        self.cancelled.cancel();
    }

    /// Set the instance containment and loss destination before starting any work.
    pub(super) fn supervise(
        &mut self,
        resources: &forge_provider_api::registration::ProviderResources,
    ) {
        self.workspace = resources.workspace().map(PathBuf::from);
        self.owner = resources.process_owner();
        self.loss = resources.loss_reporter();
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
                forge_provider_api::error::ProviderErrorKind::Rejected,
            ));
        }
        let transport = CopilotClient::new(
            Client::from_streams(
                copilot_sdk::ClientMode::CodingAgent,
                reader,
                writer,
                workspace,
            )
            .map_err(|error| {
                super::error::sdk_failure(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    forge_provider_api::error::ProviderErrorKind::Transport,
                    error,
                )
            })?,
            spill_directory,
        );
        self.watch_transport(&transport);
        *client = Some(RuntimeClient::Unvalidated(transport));
        Ok(())
    }

    /// Start and validate one runtime while keeping transport ownership visible to shutdown.
    pub(crate) async fn client(
        &self,
        workspace: &str,
    ) -> Result<super::client::CopilotClient, ProviderError> {
        let _initializing = self.initializing.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(provider_failure(
                forge_provider_api::error::ProviderOperation::ThreadOpen,
                forge_provider_api::error::ProviderErrorKind::Rejected,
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
                    started = self.start(workspace, self.owner.as_deref()) => started,
                };
                let started = match native {
                    Ok(started) => started,
                    Err(error) => {
                        if !self.cancelled.is_cancelled() {
                            self.close_admission();
                            self.loss.report();
                        }
                        return Err(error);
                    }
                };
                self.watch_transport(&started);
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
                // Keep the provisional client owned by this generation for registry disposal.
                self.close_admission();
                self.loss.report();
                return Err(error);
            }
        };
        let mut state = self.client.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(provider_failure(
                forge_provider_api::ProviderOperation::ThreadOpen,
                forge_provider_api::ProviderErrorKind::Rejected,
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
        let workspace = self
            .workspace
            .as_deref()
            .unwrap_or_else(|| std::path::Path::new(workspace));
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
            *self.process.lock().await = Some(process);
            self.watch_process();
            let client = Client::from_streams(
                copilot_sdk::ClientMode::CodingAgent,
                reader,
                writer,
                workspace.into(),
            )
            .map_err(start_error)?;
            let transport = CopilotClient::new(client, spill_directory);
            *self.client.lock().await = Some(RuntimeClient::Unvalidated(transport.clone()));
            transport
                .inner
                .verify_protocol_version()
                .await
                .map_err(start_error)?;
            return Ok(transport);
        }
        if let Some(owner) = owner {
            owner.register_external().map_err(|_| process_error())?;
        }
        let mut options =
            copilot_sdk::SpawnedProcessOptions::new().with_working_directory(workspace);
        if let Some(directory) = &spill_directory {
            // The SDK replaces the entire process environment when given overrides.
            // Match Command::envs on the supervised path, including login discovery.
            let spill = directory
                .environment()
                .map(|(name, path)| (std::ffi::OsString::from(name), path.as_os_str().to_owned()));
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
        let transport = CopilotClient::new(client, spill_directory);
        if let (Some(owner), Some(process_id)) = (owner, transport.inner.pid()) {
            // Retain the launched client even when process containment cannot adopt it.
            *self.client.lock().await = Some(RuntimeClient::Unvalidated(transport.clone()));
            owner
                .adopt_external(process_id)
                .map_err(|_| process_error())?;
        }
        Ok(transport)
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

    /// End the SDK transport and any Forge-owned child after fencing startup.
    pub(super) async fn terminate(&self) -> Result<(), ProviderError> {
        self.close_admission();
        self.stop_retained_transport().await?;
        // Startup may have been publishing its handles when admission closed.
        let _initializing = self.initializing.lock().await;
        self.stop_retained_transport().await
    }

    async fn stop_retained_transport(&self) -> Result<(), ProviderError> {
        if let Some(client) = self.client.lock().await.as_ref() {
            client.client().force_stop();
        }
        self.stop_process().await
    }

    /// Monitor a managed root even when a descendant retains its stdio pipe.
    fn watch_process(&self) {
        let process = Arc::downgrade(&self.process);
        let cancelled = self.cancelled.clone();
        let loss = self.loss.clone();
        tokio::spawn(async move {
            loop {
                tokio::select! {
                    biased;
                    () = cancelled.cancelled() => return,
                    () = tokio::time::sleep(std::time::Duration::from_millis(100)) => {}
                }
                let Some(process) = process.upgrade() else {
                    return;
                };
                let result = {
                    let mut retained = process.lock().await;
                    let Some(child) = retained.as_mut() else {
                        return;
                    };
                    forge_process::process::root_exited(child.as_mut())
                };
                match result {
                    Ok(false) => {}
                    Ok(true) => {
                        loss.report();
                        return;
                    }
                    Err(error) => {
                        tracing::warn!(%error, "Copilot process exit check failed");
                        return;
                    }
                }
            }
        });
    }

    /// Report an SDK connection closing even when no thread is active.
    fn watch_transport(&self, client: &CopilotClient) {
        let disconnected = client.inner.connection_closed();
        let closing = self.cancelled.clone();
        let loss = self.loss.clone();
        tokio::spawn(async move {
            tokio::select! {
                biased;
                () = closing.cancelled() => {}
                () = disconnected.cancelled() => {
                    loss.report();
                }
            }
        });
    }

    /// Check transport failure without starting any SDK operations.
    pub(super) async fn transport_lost(&self) -> bool {
        self.client
            .lock()
            .await
            .as_ref()
            .is_some_and(|state| state.client().inner.connection_closed().is_cancelled())
    }

    pub(crate) async fn shutdown(&self) -> Result<(), ProviderError> {
        self.close_admission();
        let client = {
            let _initializing = self.initializing.lock().await;
            self.client.lock().await.clone()
        };
        let transport_lost = self.transport_lost().await;
        let mut shutdown = self.shutdown.lock().await;
        if matches!(*shutdown, Shutdown::Idle | Shutdown::Complete(Err(_))) {
            *shutdown = Shutdown::Running(tokio::spawn(async move {
                match client {
                    Some(client) => {
                        let result = client.client().stop().await;
                        if transport_lost && result.as_ref().is_err_and(only_cancelled_requests) {
                            // Detach cannot succeed after EOF. Process and containment
                            // collection are verified before disposal can complete.
                            client.client().generation.mark_stopped();
                            return Ok(());
                        }
                        result.map_err(|error| Arc::new(super::error::shutdown_failure(error)))
                    }
                    None => Ok(()),
                }
            }));
        }
        if let Shutdown::Running(task) = &mut *shutdown {
            let result = task.await.unwrap_or_else(|_| {
                Err(std::sync::Arc::new(provider_failure(
                    forge_provider_api::error::ProviderOperation::Shutdown,
                    forge_provider_api::error::ProviderErrorKind::Runtime,
                )))
            });
            *shutdown = Shutdown::Complete(result);
        }
        if let Shutdown::Complete(Err(error)) = &*shutdown {
            return Err(error.as_ref().clone());
        }
        self.wait_process().await?;
        self.client.lock().await.take();
        Ok(())
    }

    /// Reap a Forge-owned child after the SDK finishes shutting down its transport.
    async fn wait_process(&self) -> Result<(), ProviderError> {
        let wait = async {
            loop {
                {
                    let mut retained = self.process.lock().await;
                    let Some(process) = retained.as_mut() else {
                        return Ok(());
                    };
                    if process
                        .try_wait()
                        .map_err(|error| process_error().with_source(error))?
                        .is_some()
                    {
                        retained.take();
                        return Ok(());
                    }
                }
                tokio::time::sleep(std::time::Duration::from_millis(20)).await;
            }
        };
        running_operation::wait(wait).await.map_err(|_| {
            provider_failure(
                forge_provider_api::ProviderOperation::Shutdown,
                forge_provider_api::ProviderErrorKind::Timeout,
            )
        })?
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
        forge_provider_api::error::ProviderErrorKind::Runtime,
    )
}

fn start_error(error: copilot_sdk::Error) -> ProviderError {
    let kind = if matches!(error.kind(), copilot_sdk::ErrorKind::BinaryNotFound { .. }) {
        forge_provider_api::error::ProviderErrorKind::Runtime
    } else {
        forge_provider_api::error::ProviderErrorKind::Transport
    };
    super::error::sdk_failure(
        forge_provider_api::error::ProviderOperation::ThreadOpen,
        kind,
        error,
    )
}

fn only_cancelled_requests(error: &copilot_sdk::StopErrors) -> bool {
    error.errors().iter().all(|error| {
        matches!(
            error.kind(),
            copilot_sdk::ErrorKind::Protocol(copilot_sdk::ProtocolErrorKind::RequestCancelled)
        )
    })
}

fn provider_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderErrorKind,
) -> ProviderError {
    ProviderError::from(forge_provider_api::error::ProviderOperationError::new(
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
    let status = running_operation::wait(crate::transport::request::call::<Status>(
        client,
        "status.get",
        None::<()>,
    ))
    .await?
    .map_err(|_| requirement.probe_failed())?;
    #[derive(serde::Deserialize)]
    struct Status {
        version: Option<String>,
    }
    let version = status.ok().and_then(|status| status.version);
    Ok(requirement.validate(version.as_deref())?)
}
