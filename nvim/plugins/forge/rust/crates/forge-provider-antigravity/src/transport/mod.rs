//! Own the ACP connection, request dispatch and callback routing.

pub(crate) mod response;

use agent_client_protocol::{ByteStreams, ConnectionTo, UntypedMessage, UntypedRole};
use async_trait::async_trait;
use forge_provider_runtime::error::LockUnpoisoned;
use serde_json::Value;
use std::collections::BTreeMap;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use tokio::io::{AsyncRead, AsyncReadExt};
use tokio::sync::{Mutex, oneshot, watch};
use tokio_util::compat::{TokioAsyncReadCompatExt, TokioAsyncWriteCompatExt};

/// Order native prompt publication, replies, and cancellation for one invocation.
#[derive(Clone, Default)]
pub(super) struct PromptCancellation {
    pub(super) token: tokio_util::sync::CancellationToken,
    replies_drained: tokio_util::sync::CancellationToken,
    state: Arc<std::sync::Mutex<PromptPublication>>,
}

/// Set once one published prompt request's reply has arrived.
pub(super) type ReplyFlag = Arc<watch::Sender<bool>>;

#[derive(Default)]
struct PromptPublication {
    pending_count: usize,
    sealed: bool,
    notified: bool,
    /// The newest published request, whose reply is the handoff signal for a steer behind it.
    newest: Option<ReplyFlag>,
}

/// A prompt request handed to the native driver whose reply is still outstanding.
///
/// Antigravity hands a running turn to a steer by replying to the request the steer interrupts.
/// The handoff signal reports that reply, and the published request's own reply still reports the
/// turn's end.
pub(super) struct PublishedPrompt {
    receiver: oneshot::Receiver<Result<response::NativePromptEnd, AcpConnectionError>>,
    method: String,
    replied: ReplyFlag,
    handoff: Option<watch::Receiver<bool>>,
}

impl PublishedPrompt {
    /// Take the signal that the request this one interrupted has replied.
    ///
    /// It is absent when no earlier request of the invocation was still open, which means the
    /// agent saw its turn end before it read this request.
    pub(super) fn take_handoff(&mut self) -> Option<watch::Receiver<bool>> {
        self.handoff.take()
    }
}

impl PromptCancellation {
    /// Fence future sends while leaving admitted requests alive until their replies arrive.
    pub(super) fn seal(&self) {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        if state.pending_count == 0 {
            self.replies_drained.cancel();
        }
    }

    /// Prevent any further native prompt publication for this invocation.
    pub(super) fn stop(&self) {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        self.token.cancel();
        if state.pending_count == 0 {
            self.replies_drained.cancel();
        }
    }

    /// Wait for the last native reply to close prompt publication.
    pub(super) async fn wait_for_replies(&self) {
        self.replies_drained.cancelled().await;
    }

    /// Send the native notification once even when multiple requests are awaiting replies.
    pub(super) fn notify(
        &self,
        connection: &AcpConnection,
        session_id: &str,
    ) -> Result<(), AcpConnectionError> {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        self.token.cancel();
        if state.pending_count == 0 {
            self.replies_drained.cancel();
            return Ok(());
        }
        if state.notified {
            return Ok(());
        }
        connection.cancel(session_id)?;
        state.notified = true;
        Ok(())
    }

    /// Publish while the invocation still owns native work, or when publishing its first prompt.
    ///
    /// Also reports the reply signal of the newest request still awaiting its reply, which is
    /// the one the agent answers when it hands its turn to this request.
    #[allow(clippy::type_complexity)]
    fn publish<Sent>(
        &self,
        replied: &ReplyFlag,
        send: impl FnOnce() -> Result<Sent, agent_client_protocol::Error>,
    ) -> Result<Option<(Sent, Option<watch::Receiver<bool>>)>, agent_client_protocol::Error> {
        let mut state = self.state.lock_unpoisoned();
        if state.sealed {
            return Ok(None);
        }
        let handoff = state
            .newest
            .as_ref()
            .filter(|newest| !*newest.borrow())
            .map(|newest| newest.subscribe());
        // Hold the gate through SDK publication so the ordered callback and cancel
        // cannot observe a request that was enqueued but has yet to be counted.
        let sent = send()?;
        state.pending_count += 1;
        state.newest = Some(replied.clone());
        Ok(Some((sent, handoff)))
    }

    /// Enqueue a native setter only while the invocation remains open to publication.
    fn publish_configuration<Sent>(&self, send: impl FnOnce() -> Sent) -> Option<Sent> {
        let state = self.state.lock_unpoisoned();
        (!state.sealed).then(send)
    }

    /// Retire one published request as its ordered reply arrives or its response channel closes.
    ///
    /// The request's reply flag is set under the publication gate, so a steer either sees the
    /// request as open when it publishes or sees that it already replied.
    fn reply_finished(&self, replied: Option<&ReplyFlag>) {
        let mut state = self.state.lock_unpoisoned();
        if let Some(replied) = replied {
            replied.send_replace(true);
        }
        state.pending_count = state
            .pending_count
            .checked_sub(1)
            .expect("a reply retires its published request once");
        if state.pending_count == 0 {
            state.sealed = true;
            self.replies_drained.cancel();
        }
    }
}

type SourceError = Box<dyn std::error::Error + Send + Sync>;

/// Describes an ACP connection failure without depending on host workflow errors.
#[derive(Debug, thiserror::Error)]
pub enum AcpConnectionError {
    /// The launch descriptor does not identify a program or required stream.
    #[error("{0}")]
    Configuration(&'static str),
    /// An owned provider process could not be launched or collected.
    #[error("{operation}: {source}")]
    Process {
        operation: &'static str,
        #[source]
        source: std::io::Error,
    },
    /// The native driver could not establish a connection.
    #[error("{message}: {source}")]
    Startup {
        message: &'static str,
        #[source]
        source: SourceError,
    },
    /// Startup failed and collecting its retained resources failed independently.
    #[error("ACP startup and resource collection failed")]
    StartupCleanup {
        startup: Box<Self>,
        cleanup: Box<Self>,
    },
    /// Preserve the operation failure and a concurrent cancellation failure.
    #[error("ACP request and cancellation both failed")]
    Combined {
        primary: Box<Self>,
        secondary: Box<Self>,
    },
    /// The provider exited during initialization with a sanitized startup diagnosis.
    #[error("{reason}")]
    StartupExit { reason: AcpStartupFailure },
    /// A native message could not be encoded.
    #[error("ACP {method} protocol error: {source}")]
    Protocol {
        method: String,
        #[source]
        source: SourceError,
    },
    /// The remote provider rejected or failed a request.
    #[error("ACP {method} failed: {source}")]
    Remote {
        method: String,
        failure: Option<AcpRemoteFailure>,
        #[source]
        source: SourceError,
    },
    /// Independent process and reader collection phases failed; retain both typed causes.
    #[error("ACP resource collection failed")]
    Collection {
        process: Option<std::io::Error>,
        reader: Option<tokio::task::JoinError>,
        driver: Option<Box<agent_client_protocol::Error>>,
        stderr: Option<tokio::task::JoinError>,
    },
    /// The host rejected an incoming callback.
    #[error("{0}")]
    Callback(#[source] SourceError),
}

/// Preserve only recognized, provider-neutral ACP remote error classes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AcpRemoteFailure {
    AuthenticationRequired,
    RequestCancelled,
    ResourceNotFound,
    Rejected,
    Protocol,
}

/// Classify launch output with fixed text that excludes provider paths and arguments.
#[derive(Clone, Copy, Debug, thiserror::Error)]
pub enum AcpStartupFailure {
    #[error(
        "Antigravity rejected a launch option. Check the configured command and run agy acp --help."
    )]
    UnsupportedOption,
    #[error("Antigravity exited before completing ACP initialization.")]
    ExitedBeforeInitialize,
}

fn remote_failure(source: &(dyn std::error::Error + 'static)) -> Option<AcpRemoteFailure> {
    let mut cause = Some(source);
    while let Some(current) = cause {
        if let Some(error) = current.downcast_ref::<agent_client_protocol::Error>() {
            use agent_client_protocol::ErrorCode;
            return match error.code {
                ErrorCode::AUTH_REQUIRED => Some(AcpRemoteFailure::AuthenticationRequired),
                ErrorCode::REQUEST_CANCELLED => Some(AcpRemoteFailure::RequestCancelled),
                ErrorCode::RESOURCE_NOT_FOUND => Some(AcpRemoteFailure::ResourceNotFound),
                ErrorCode::INVALID_REQUEST | ErrorCode::INVALID_PARAMS => {
                    Some(AcpRemoteFailure::Rejected)
                }
                ErrorCode::PARSE_ERROR | ErrorCode::METHOD_NOT_FOUND | ErrorCode::INTERNAL_ERROR => {
                    Some(AcpRemoteFailure::Protocol)
                }
                _ => None,
            };
        }
        cause = current.source();
    }
    None
}

/// Handles native callbacks while the connection continues reading responses.
#[async_trait]
pub(super) trait AcpHandler: Send + Sync {
    /// Deliver one provider notification to its host.
    async fn notification(&self, method: &str, parameter: &Value)
    -> Result<(), AcpConnectionError>;
    /// Resolve one provider request through the host's policy and tools.
    async fn request(
        &self,
        request: crate::events::ClientRequest,
    ) -> Result<crate::events::ClientReply, AcpConnectionError>;
}

/// Carry one ACP session over caller-owned I/O. Dropping the streams ends the connection.
pub struct AcpStreams {
    outgoing: Box<dyn tokio::io::AsyncWrite + Send + Unpin>,
    incoming: Box<dyn AsyncRead + Send + Unpin>,
}

impl AcpStreams {
    /// Pair the writer to the agent with the reader for its replies and callbacks.
    pub fn new(
        outgoing: impl tokio::io::AsyncWrite + Send + Unpin + 'static,
        incoming: impl AsyncRead + Send + Unpin + 'static,
    ) -> Self {
        Self {
            outgoing: Box::new(outgoing),
            incoming: Box::new(incoming),
        }
    }
}

/// Open a fresh pair of streams for each session or discovery operation.
pub(super) type AcpConnector = dyn Fn() -> std::io::Result<AcpStreams> + Send + Sync;

/// Supplies resolved launch settings without owning host configuration or permissions.
pub struct AcpLaunch<'a> {
    pub(super) connector: Option<&'a AcpConnector>,
    pub process_owner: Option<Arc<dyn forge_process::process::ProcessOwner>>,
    pub command: &'a [String],
    pub environment: &'a BTreeMap<String, String>,
    pub workspace: &'a str,
    pub profile: Option<&'a Path>,
}

/// Retain the process context needed to query the same account as the ACP session.
pub(super) struct AcpCliLaunch {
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
struct CliCommandExit {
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

#[derive(Clone, Copy)]
enum ProcessExit {
    Wait,
    Kill,
}

impl ProcessExit {
    async fn collect(
        self,
        process: &mut dyn process_wrap::tokio::ChildWrapper,
    ) -> std::io::Result<()> {
        match self {
            Self::Wait => tokio::time::timeout(std::time::Duration::from_secs(5), process.wait())
                .await
                .map_err(std::io::Error::from)?
                .map(drop),
            Self::Kill => Box::into_pin(process.kill()).await,
        }
    }
}

impl AcpLaunch<'_> {
    /// Prepare a CLI launch only for the bundled CLI with recognized ACP arguments.
    pub(super) fn cli_spec(&self) -> Option<AcpCliLaunch> {
        if self.connector.is_some() {
            return None;
        }
        let [program, acp, options @ ..] = self.command else {
            return None;
        };
        let executable = Path::new(program).file_name()?.to_str()?;
        if !(executable.eq_ignore_ascii_case("agy") || executable.eq_ignore_ascii_case("agy.exe"))
            || acp != "acp"
            || !(options.is_empty() || options == ["--process-per-session"])
        {
            return None;
        }
        Some(AcpCliLaunch {
            program: program.clone(),
            environment: self.environment.clone(),
            workspace: self.workspace.to_owned(),
            profile: self.profile.map(Path::to_owned),
            process_owner: self.process_owner.clone(),
        })
    }
}

impl AcpCliLaunch {
    /// Retain process collection on interruption or failure.
    pub(super) async fn query(
        &self,
        operation: forge_provider_api::ProviderOperation,
        context: &forge_provider_api::OperationContext,
        binding_closed: impl Future<Output = ()>,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Option<Vec<u8>>, forge_provider_api::ProviderError> {
        use forge_provider_api::{
            FailureDisposition, ProviderFailure, ProviderFailureKind, ProviderOperation,
            ProviderPhase,
        };
        use forge_provider_runtime::resource_cleanup::NativeResource;
        let runtime_failure = || ProviderFailure::new(operation, ProviderFailureKind::Runtime);
        let binding_closed_failure =
            || ProviderFailure::new(operation, ProviderFailureKind::BindingClosed);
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
                .with_source(CliCommandExit { status }))
        };
        let result = tokio::select! {
            biased;
            interruption = context.interrupted() => Err(interruption.failure(
                operation, ProviderPhase::Observation, FailureDisposition::Unchanged,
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

/// Retain reader collection across cancelled waiters and process-cleanup retries.
enum DriverState {
    Starting,
    Running(DriverTask),
    Collected,
}

/// Own native process and reader handles independently of successful protocol initialization.
struct AcpTransportResources {
    state: Mutex<TransportState>,
    first_failure: Mutex<Option<forge_provider_api::ProviderError>>,
    collected: std::sync::atomic::AtomicBool,
}

struct TransportState {
    process: Option<Box<dyn process_wrap::tokio::ChildWrapper>>,
    driver: DriverState,
    stderr: Option<tokio::task::JoinHandle<()>>,
}

#[async_trait]
impl forge_provider_runtime::resource_cleanup::NativeResource for AcpTransportResources {
    async fn shutdown(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.collect(ProcessExit::Wait).await.map_err(|error| {
            crate::error::acp(error, forge_provider_api::ProviderOperation::Shutdown)
        })
    }

    async fn terminate(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.collect(ProcessExit::Kill).await.map_err(|error| {
            crate::error::acp(error, forge_provider_api::ProviderOperation::Shutdown)
        })
    }

    fn is_collected(&self) -> bool {
        self.collected.load(Ordering::Acquire)
    }
}

impl AcpTransportResources {
    /// Collect independent native phases while retaining handles for cancellation and retry.
    async fn collect(&self, exit: ProcessExit) -> Result<(), AcpConnectionError> {
        let mut state = self.state.lock().await;
        let (reader_failure, driver_failure) = match &mut state.driver {
            DriverState::Running(task) => {
                task.abort();
                let failure = match task.await {
                    Ok(Ok(())) => (None, None),
                    Ok(Err(error)) => (None, Some(error)),
                    Err(error) if error.is_cancelled() => (None, None),
                    Err(error) => (Some(error), None),
                };
                state.driver = DriverState::Collected;
                failure
            }
            DriverState::Starting => {
                state.driver = DriverState::Collected;
                (None, None)
            }
            DriverState::Collected => (None, None),
        };
        let stderr_failure = if let Some(stderr) = state.stderr.as_mut() {
            stderr.abort();
            let failure = match stderr.await {
                Ok(()) => None,
                Err(error) if error.is_cancelled() => None,
                Err(error) => Some(error),
            };
            state.stderr = None;
            failure
        } else {
            None
        };
        let process_failure = if let Some(process) = state.process.as_mut() {
            let failure = exit.collect(process.as_mut()).await.err();
            if failure.is_none() {
                state.process = None;
            }
            failure
        } else {
            None
        };
        if process_failure.is_some()
            || reader_failure.is_some()
            || driver_failure.is_some()
            || stderr_failure.is_some()
        {
            return Err(AcpConnectionError::Collection {
                process: process_failure,
                reader: reader_failure,
                driver: driver_failure.map(Box::new),
                stderr: stderr_failure,
            });
        }
        self.collected.store(true, Ordering::Release);
        Ok(())
    }
}

impl Drop for AcpTransportResources {
    fn drop(&mut self) {
        if let DriverState::Running(driver) = &mut self.state.get_mut().driver {
            driver.abort();
        }
        if let Some(stderr) = &self.state.get_mut().stderr {
            stderr.abort();
        }
    }
}

type DriverTask = tokio::task::JoinHandle<Result<(), agent_client_protocol::Error>>;

/// Launch the provider as an owned process with piped stdio.
fn spawn_provider_process(
    launch: &AcpLaunch<'_>,
    program: &str,
) -> Result<Box<dyn process_wrap::tokio::ChildWrapper>, AcpConnectionError> {
    let arguments = &launch.command[1..];
    let separator = arguments
        .iter()
        .position(|argument| argument == "--")
        .unwrap_or(arguments.len());
    let (options, trailing) = arguments.split_at(separator);
    let mut command = forge_process::process::command(program, options);
    command.envs(launch.environment);
    if let Some(profile) = launch.profile {
        profile_arguments(&mut command, profile);
    }
    command
        .args(trailing)
        .current_dir(launch.workspace)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    match &launch.process_owner {
        Some(owner) => owner.spawn(command),
        None => forge_process::process::spawn_owned(command),
    }
    .map_err(|source| AcpConnectionError::Process {
        operation: "launch ACP provider",
        source,
    })
}

/// Select the same private settings and CLI data for every operation using this profile.
fn profile_arguments(command: &mut tokio::process::Command, profile: &Path) {
    command
        .arg("--gemini-dir")
        .arg(profile)
        .arg("--cli_dir_name")
        .arg(super::profile::cli_data_argument())
        .arg("--agent")
        .arg(super::profile::agent_name(profile));
}

/// Drain stderr without retaining native text past a diagnostic's fixed prefix.
async fn read_startup_diagnostics(
    mut stderr: impl AsyncRead + Unpin,
    diagnostics: watch::Sender<Option<AcpStartupFailure>>,
) {
    const OPTION_ERRORS: [&[u8]; 2] = [
        b"Error: flags provided but not defined:",
        b"Error: unexpected arguments:",
    ];
    let mut buffer = [0; 1024];
    let mut prefix = Vec::new();
    let mut prefix_complete = false;
    while let Ok(length) = stderr.read(&mut buffer).await {
        if length == 0 {
            break;
        }
        for byte in &buffer[..length] {
            if *byte == b'\n' {
                prefix.clear();
                prefix_complete = false;
            } else if !prefix_complete {
                prefix.push(*byte);
                if OPTION_ERRORS.contains(&prefix.as_slice()) {
                    diagnostics.send_replace(Some(AcpStartupFailure::UnsupportedOption));
                }
                prefix_complete = !OPTION_ERRORS.iter().any(|error| error.starts_with(&prefix));
            }
        }
    }
}

/// Run the native driver over one byte transport until it closes or is aborted.
fn start_driver<Outgoing, Incoming>(
    outgoing: Outgoing,
    incoming: Incoming,
    handler: Arc<dyn AcpHandler>,
) -> (DriverTask, oneshot::Receiver<ConnectionTo<UntypedRole>>)
where
    Outgoing: futures_util::io::AsyncWrite + Send + 'static,
    Incoming: futures_util::io::AsyncRead + Send + 'static,
{
    let transport = ByteStreams::new(outgoing, incoming);
    let (connected, ready) = oneshot::channel();
    let notification_handler = Arc::clone(&handler);
    let driver = tokio::spawn(async move {
        UntypedRole
            .builder()
            .name("forge-harness")
            .on_receive_notification(
                async move |notification: UntypedMessage, _context| {
                    let method = notification.method();
                    let started = std::time::Instant::now();
                    let result = notification_handler
                        .notification(method, notification.params())
                        .await;
                    tracing::trace!(
                        target: "forge::record",
                        event_name = "provider.notification",
                        provider = "antigravity",
                        direction = "incoming",
                        method = %method,
                        succeeded = result.is_ok(),
                        duration_ms = started.elapsed().as_millis() as u64,
                    );
                    result.map_err(|error| {
                        agent_client_protocol::Error::internal_error().data(format!("{error:#}"))
                    })
                },
                agent_client_protocol::on_receive_notification!(),
            )
            .on_receive_request(
                async move |request: UntypedMessage, responder, context| {
                    use crate::events::{ClientReply, ClientRequest};

                    let handler = Arc::clone(&handler);
                    context.spawn(async move {
                        let method = request.method();
                        tracing::trace!(
                            target: "forge::record",
                            event_name = "provider.request",
                            provider = "antigravity",
                            direction = "incoming",
                            method = %method,
                        );
                        let started = std::time::Instant::now();
                        let callback = ClientRequest::decode(
                            request.method(),
                            request.params(),
                        );
                        let permission = matches!(
                            callback,
                            ClientRequest::Permission(_) | ClientRequest::MalformedPermission
                        );
                        let work = handler.request(callback);
                        let (response, cancelled) = if permission {
                            let cancellation = responder.cancellation();
                            tokio::select! {
                                biased;
                                _ = cancellation.cancelled() => (
                                    Ok(ClientReply::Permission(crate::tools::permission::permission_reply(None))),
                                    true,
                                ),
                                result = work => (result, false),
                            }
                        } else {
                            (work.await, false)
                        };
                        let response = match response {
                            Ok(ClientReply::Permission(reply)) => Ok(reply),
                            Ok(ClientReply::UnsupportedElicitation) => {
                                Err(agent_client_protocol::Error::method_not_found())
                            }
                            Err(error) => Err(agent_client_protocol::Error::internal_error()
                                .data(format!("{error:#}"))),
                        };
                        tracing::trace!(
                            target: "forge::record",
                            event_name = "provider.response",
                            provider = "antigravity",
                            direction = "outgoing",
                            method = %method,
                            succeeded = response.is_ok(),
                            cancelled,
                            duration_ms = started.elapsed().as_millis() as u64,
                        );
                        match response {
                            Ok(reply) => responder.respond(
                                serde_json::to_value(reply)
                                    .expect("ACP permission outcomes contain only strings"),
                            ),
                            Err(error) => responder.respond_with_error(error),
                        }
                    })
                },
                agent_client_protocol::on_receive_request!(),
            )
            .connect_with(transport, async move |context| {
                let _ = connected.send(context.clone());
                context.incoming_closed().await;
                Ok(())
            })
            .await
    });
    (driver, ready)
}

/// Own the native connection while the provider cleanup registry retains its process and reader.
pub struct AcpConnection {
    connection: ConnectionTo<UntypedRole>,
    resources: Arc<AcpTransportResources>,
    startup_diagnostics: watch::Receiver<Option<AcpStartupFailure>>,
    prompt_end_count: Arc<AtomicU64>,
    prompt_ends: std::sync::Mutex<
        std::collections::HashMap<
            (
                forge_provider_api::SubmissionId,
                forge_provider_api::DeliveryAttemptId,
            ),
            response::NativePromptEnd,
        >,
    >,
}

impl AcpConnection {
    /// Register native ownership before launching the reader or awaiting startup negotiation.
    pub(super) async fn launch_retained(
        launch: AcpLaunch<'_>,
        handler: Arc<dyn AcpHandler>,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Self, AcpConnectionError> {
        if !cleanup.is_admitting() {
            return Err(AcpConnectionError::Configuration(
                "ACP launch operation is closed",
            ));
        }
        let program = launch
            .command
            .first()
            .ok_or(AcpConnectionError::Configuration(
                "ACP provider command is empty",
            ))?;
        let process = match launch.connector {
            Some(_) => None,
            None => Some(spawn_provider_process(&launch, program)?),
        };
        let (diagnostics, startup_diagnostics) = watch::channel(None);
        let resources = Arc::new(AcpTransportResources {
            state: Mutex::new(TransportState {
                process,
                driver: DriverState::Starting,
                stderr: None,
            }),
            first_failure: Mutex::new(None),
            collected: std::sync::atomic::AtomicBool::new(false),
        });
        cleanup.retain_native(resources.clone());
        let mut retained = resources.state.lock().await;
        if matches!(retained.driver, DriverState::Collected) || !cleanup.is_admitting() {
            drop(retained);
            let startup = AcpConnectionError::Configuration("ACP startup was collected");
            return match resources.collect(ProcessExit::Wait).await {
                Ok(()) => Err(startup),
                Err(cleanup) => Err(AcpConnectionError::StartupCleanup {
                    startup: Box::new(startup),
                    cleanup: Box::new(cleanup),
                }),
            };
        }
        let (driver, ready) = if let Some(process) = retained.process.as_mut() {
            let stderr = process.stderr().take();
            let outgoing = process
                .stdin()
                .take()
                .ok_or(AcpConnectionError::Configuration("ACP stdin missing"))?;
            let incoming = process
                .stdout()
                .take()
                .ok_or(AcpConnectionError::Configuration("ACP stdout missing"))?;
            retained.stderr =
                stderr.map(|stderr| tokio::spawn(read_startup_diagnostics(stderr, diagnostics)));
            start_driver(outgoing.compat_write(), incoming.compat(), handler)
        } else {
            let connect = launch
                .connector
                .expect("a connection without a process has a connector");
            let streams = connect().map_err(|source| AcpConnectionError::Startup {
                message: "connect ACP streams",
                source: Box::new(source),
            })?;
            start_driver(
                streams.outgoing.compat_write(),
                streams.incoming.compat(),
                handler,
            )
        };
        retained.driver = DriverState::Running(driver);
        drop(retained);
        // The retained operation owns the single deadline and keeps this driver collectible.
        let connection = match ready.await {
            Ok(connection) => connection,
            Err(source) => {
                let startup = AcpConnectionError::Startup {
                    message: "ACP driver exited before connection startup",
                    source: Box::new(source),
                };
                return match resources.collect(ProcessExit::Wait).await {
                    Ok(()) => Err(startup),
                    Err(cleanup) => Err(AcpConnectionError::StartupCleanup {
                        startup: Box::new(startup),
                        cleanup: Box::new(cleanup),
                    }),
                };
            }
        };
        Ok(Self {
            connection,
            resources,
            startup_diagnostics,
            prompt_end_count: Arc::default(),
            prompt_ends: Default::default(),
        })
    }

    /// Preserve native terminal evidence before receipt persistence can fail or wait.
    pub(super) fn retain_prompt_end(
        &self,
        input: &forge_provider_api::CoveredInput,
        end: response::NativePromptEnd,
    ) -> Result<(), forge_provider_api::ProviderError> {
        let mut ends = self.prompt_ends.lock_unpoisoned();
        match ends.entry((input.submission_id().clone(), input.attempt_id().clone())) {
            std::collections::hash_map::Entry::Occupied(entry)
                if entry.get().outcome() != end.outcome() =>
            {
                Err(forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                )
                .into())
            }
            std::collections::hash_map::Entry::Occupied(_) => Ok(()),
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(end);
                Ok(())
            }
        }
    }

    /// Get the original native terminal fact for one exact tracked delivery attempt.
    pub(super) fn prompt_end(
        &self,
        input: &forge_provider_api::CoveredInput,
    ) -> Option<response::NativePromptEnd> {
        self.prompt_ends
            .lock_unpoisoned()
            .get(&(input.submission_id().clone(), input.attempt_id().clone()))
            .copied()
    }

    /// Retain the first normalized open failure independently of the connection facade.
    pub(super) async fn retain_failure(&self, cause: forge_provider_api::ProviderError) {
        self.resources
            .first_failure
            .lock()
            .await
            .get_or_insert(cause);
    }

    /// Require only acknowledgment when the native reply has no information to retain.
    pub(super) async fn request(
        &self,
        method: &str,
        parameter: impl serde::Serialize,
    ) -> Result<(), AcpConnectionError> {
        let message = request_message(method, parameter)?;
        self.send_request(method, message).await.map(|_| ())
    }

    /// Keep a malformed success body distinct from a rejected or disconnected request.
    pub(super) async fn request_decoded<T: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        parameter: impl serde::Serialize,
    ) -> Result<serde_json::Result<T>, AcpConnectionError> {
        let message = request_message(method, parameter)?;
        self.send_request(method, message)
            .await
            .map(serde_json::from_value)
    }

    /// Preserve the safe launch diagnosis when the native process closes the protocol at startup.
    pub(super) async fn request_initialization(
        &self,
        parameter: impl serde::Serialize,
    ) -> Result<serde_json::Result<crate::events::Handshake>, AcpConnectionError> {
        match self.request_decoded("initialize", parameter).await {
            Err(AcpConnectionError::Remote {
                failure,
                ref source,
                ..
            }) if source
                .downcast_ref::<agent_client_protocol::Error>()
                .is_some_and(agent_client_protocol::is_incoming_transport_closed)
                || (failure.is_none() && self.connection.is_incoming_closed()) =>
            {
                let mut diagnostics = self.startup_diagnostics.clone();
                let reason = diagnostics
                    .wait_for(Option::is_some)
                    .await
                    .ok()
                    .and_then(|reason| *reason)
                    .unwrap_or(AcpStartupFailure::ExitedBeforeInitialize);
                Err(AcpConnectionError::StartupExit { reason })
            }
            result => result,
        }
    }

    /// Model and mode setters only acknowledge the change.
    pub(super) async fn request_configuration(
        &self,
        method: &str,
        parameter: impl serde::Serialize,
        cancellation: Option<&PromptCancellation>,
    ) -> Result<Option<()>, AcpConnectionError> {
        Ok(self
            .send_configuration(method, parameter, cancellation)
            .await?
            .map(|_| ()))
    }

    /// Require both the SDK and the adapter to recognize the complete option snapshot.
    pub(super) async fn request_config_option(
        &self,
        parameter: agent_client_protocol::v1::schema::SetSessionConfigOptionRequest,
        cancellation: Option<&PromptCancellation>,
    ) -> Result<Option<crate::events::Catalog>, ConfigOptionError> {
        use serde::Deserialize;
        let Some(response) = self
            .send_configuration("session/set_config_option", parameter, cancellation)
            .await?
        else {
            return Ok(None);
        };
        let parsed =
            agent_client_protocol::v1::schema::SetSessionConfigOptionResponse::deserialize(
                &response,
            )?;
        let catalog: crate::events::Catalog = serde_json::from_value(response)?;
        let options = &catalog.config_options;
        let mut ids = std::collections::HashSet::new();
        if options.is_empty()
            || options.len() != parsed.config_options.len()
            || !options
                .iter()
                .all(|option| !option.id.is_empty() && ids.insert(&option.id))
        {
            return Err(ConfigOptionError::InvalidOptions);
        }
        Ok(Some(catalog))
    }

    /// Publish a setter only while preparation is admitted and retain every published reply.
    async fn send_configuration(
        &self,
        method: &str,
        parameter: impl serde::Serialize,
        cancellation: Option<&PromptCancellation>,
    ) -> Result<Option<Value>, AcpConnectionError> {
        let message = request_message(method, parameter)?;
        let send = || self.send_request(method, message);
        let request = match cancellation {
            Some(cancellation) => match cancellation.publish_configuration(send) {
                Some(request) => request,
                None => return Ok(None),
            },
            None => send(),
        };
        request.await.map(Some)
    }

    /// Hand a prompt to the native driver and stamp its reply before later replies can pass it.
    ///
    /// A missing result means prompt admission closed before the request published.
    /// `observation` learns of the publication before any reply or later activity is awaited.
    /// Publishing is synchronous, so a caller can act on the request's order among published
    /// requests before awaiting its reply with [`Self::await_prompt_reply`].
    pub(super) fn publish_prompt(
        &self,
        method: &str,
        parameter: agent_client_protocol::v1::schema::PromptRequest,
        dispatch: Option<&forge_provider_api::submission::DispatchReporter>,
        cancellation: Option<&PromptCancellation>,
        observation: Option<&dyn crate::input::PromptObservation>,
    ) -> Result<Option<PublishedPrompt>, AcpConnectionError> {
        let message = request_message(method, parameter)?;
        let prepared = self.connection.prepare_request(message);
        let response_method = method.to_owned();
        let order = self.prompt_end_count.clone();
        let publication = cancellation.cloned();
        let replied: ReplyFlag = Arc::new(watch::Sender::new(false));
        let reply_flag = replied.clone();
        let (sender, receiver) = oneshot::channel();
        // The SDK acknowledges an ordered callback before dispatching the next message.
        // Keep journal work outside the callback so it cannot delay other inbound traffic.
        let send = || {
            let sent = prepared.on_receiving_result(move |response| async move {
                let result = response_value(&response_method, response).and_then(|response| {
                    response::NativePromptEnd::parse(
                        &response,
                        forge_provider_runtime::error::now_ms(),
                        order.fetch_add(1, Ordering::Relaxed),
                    )
                    .map_err(|source| AcpConnectionError::Protocol {
                        method: response_method,
                        source: Box::new(source),
                    })
                });
                if let Some(publication) = publication {
                    publication.reply_finished(Some(&reply_flag));
                }
                let _ = sender.send(result);
                Ok(())
            });
            match sent {
                Ok(()) => Ok(()),
                Err(error) => Err(error),
            }
        };
        let published = if let Some(cancellation) = cancellation {
            cancellation.publish(&replied, send)
        } else {
            send().map(|()| Some(((), None)))
        }
        .map_err(|source| AcpConnectionError::Remote {
            method: method.into(),
            failure: remote_failure(&source),
            source: Box::new(source),
        })?;
        let Some(((), handoff)) = published else {
            return Ok(None);
        };
        tracing::trace!(
            target: "forge::record",
            event_name = "provider.request",
            provider = "antigravity",
            direction = "outgoing",
            method,
        );
        if let Some(observation) = observation {
            observation.published();
        }
        if let Some(dispatch) = dispatch {
            dispatch.confirm();
        }
        Ok(Some(PublishedPrompt {
            receiver,
            method: method.to_owned(),
            replied,
            handoff,
        }))
    }

    /// Await the reply of a published prompt, interrupting the session if the invocation stops.
    ///
    /// The result is the stamped native terminal fact for exactly that request.
    #[tracing::instrument(
        target = "forge::result",
        level = "trace",
        skip_all,
        fields(
            event_name = "provider.response",
            provider = "antigravity",
            direction = "incoming",
            method = %published.method,
        ),
        ret,
        err(level = "trace"),
    )]
    pub(super) async fn await_prompt_reply(
        &self,
        published: PublishedPrompt,
        session_id: &str,
        cancellation: Option<&PromptCancellation>,
    ) -> Result<response::NativePromptEnd, AcpConnectionError> {
        let PublishedPrompt {
            mut receiver,
            method,
            replied,
            handoff: _,
        } = published;
        let mut cancel_error = None;
        let result = if let Some(cancellation) = cancellation {
            tokio::select! {
                biased;
                result = &mut receiver => result,
                _ = cancellation.token.cancelled() => {
                    cancel_error = cancellation.notify(self, session_id).err();
                    receiver.await
                }
            }
        } else {
            receiver.await
        };
        let result = match result {
            Ok(result) => result,
            Err(source) => {
                // The ordered callback retires every delivered reply, including a
                // rejection. Only a closed channel leaves that work to the waiter.
                if let Some(cancellation) = cancellation {
                    cancellation.reply_finished(Some(&replied));
                }
                Err(AcpConnectionError::Remote {
                    method,
                    failure: None,
                    source: Box::new(source),
                })
            }
        };
        match (result, cancel_error) {
            (Err(primary), Some(secondary)) => Err(AcpConnectionError::Combined {
                primary: Box::new(primary),
                secondary: Box::new(secondary),
            }),
            (Err(error), None) => Err(error),
            (Ok(result), _) => Ok(result),
        }
    }

    /// Enqueue before releasing the publication gate; await the reply outside it.
    fn send_request<'a>(
        &'a self,
        method: &'a str,
        message: UntypedMessage,
    ) -> impl Future<Output = Result<Value, AcpConnectionError>> + 'a {
        let started = std::time::Instant::now();
        let request = self.connection.send_request(message);
        tracing::trace!(
            target: "forge::record",
            event_name = "provider.request",
            provider = "antigravity",
            direction = "outgoing",
            method,
        );
        async move {
            let result = response_value(method, request.block_task().await);
            tracing::trace!(
                target: "forge::record",
                event_name = "provider.response",
                provider = "antigravity",
                direction = "incoming",
                method,
                succeeded = result.is_ok(),
                duration_ms = started.elapsed().as_millis() as u64,
            );
            result
        }
    }

    /// Send the session's native interruption without closing its response reader.
    #[tracing::instrument(
        target = "forge::result",
        level = "trace",
        skip_all,
        fields(
            event_name = "provider.notification",
            provider = "antigravity",
            direction = "outgoing",
            method = "session/cancel",
        ),
        ret,
        err(level = "trace")
    )]
    fn cancel(&self, session_id: &str) -> Result<(), AcpConnectionError> {
        let method = "session/cancel";
        let notification = request_message(
            method,
            agent_client_protocol::v1::schema::CancelNotification::new(
                agent_client_protocol::v1::schema::SessionId::new(session_id),
            ),
        )?;
        self.connection
            .send_notification(notification)
            .map_err(|source| AcpConnectionError::Remote {
                method: method.into(),
                failure: None,
                source: Box::new(source),
            })
    }

    /// Collect the process tree and stop the native driver.
    pub async fn shutdown(&self) -> Result<(), AcpConnectionError> {
        self.resources.collect(ProcessExit::Wait).await
    }
}

/// Reject an ACP configuration option snapshot the SDK or Forge cannot validate.
#[derive(Debug, thiserror::Error)]
pub(super) enum ConfigOptionError {
    #[error(transparent)]
    Connection(#[from] AcpConnectionError),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("ACP setter returned invalid configuration options")]
    InvalidOptions,
}

/// Move prebuilt parameters into the SDK envelope before taking the publication gate.
fn request_message(
    method: &str,
    parameter: impl serde::Serialize,
) -> Result<UntypedMessage, AcpConnectionError> {
    let params =
        serde_json::to_value(parameter).map_err(|source| AcpConnectionError::Protocol {
            method: method.into(),
            source: Box::new(source),
        })?;
    Ok(UntypedMessage {
        method: method.into(),
        params,
    })
}

/// Preserve the SDK's typed remote failure at the ACP boundary.
fn response_value(
    method: &str,
    response: Result<Value, agent_client_protocol::Error>,
) -> Result<Value, AcpConnectionError> {
    response.map_err(|source| {
        let failure = remote_failure(&source);
        AcpConnectionError::Remote {
            method: method.into(),
            failure,
            source: Box::new(source),
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Classify only the fixed native diagnostic prefix, even when stderr contains private text.
    #[tokio::test]
    async fn startup_diagnostics_keep_only_a_fixed_explanation() {
        let (sender, diagnostics) = watch::channel(None);
        let stderr =
            b"private local path\r\nError: flags provided but not defined: private-option\r\n";
        read_startup_diagnostics(&stderr[..], sender).await;
        assert!(matches!(
            *diagnostics.borrow(),
            Some(AcpStartupFailure::UnsupportedOption),
        ));
    }
}
