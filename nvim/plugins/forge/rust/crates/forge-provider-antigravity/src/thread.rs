//! Bind Forge's thread operations to one native ACP session.

use super::callbacks::{AcpCallbacks, PromptCallbacks};
use crate::provider::{AcpBinding, prompt::run_prompt, steer::SteeredPrompt};
use super::{AcpConnection, AcpConnectionError, AcpLaunch};
use crate::events::{self as wire, Catalog, ConfigOption, Handshake};
use crate::models::{
    current_model_id, decode_model_catalog, effort_option, find_option, option_selection,
    supports_effort,
};
use crate::transport::PromptCancellation;
use agent_client_protocol::v1::schema as acp;
use async_trait::async_trait;
use forge_provider_api::{InvocationScope, NativeTurnStart, ReasoningSelection, TurnResult};
use forge_provider_api::error::RuntimeLaunchError;
use forge_provider_api::session::{PromptRequest, ResourceOverrides};
use forge_provider_api::version::RuntimeRequirement;
use forge_provider_api::{
    ExecutionMode, ModelSelection, ProviderCapability, ProviderError, ProviderErrorKind,
    ProviderModel, ProviderOperation, ProviderOperationError, ProviderSessionId,
};
use forge_provider_runtime::dedicated::{CallbackGate, DedicatedThread};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::prompt::PromptAcceptance;
use std::path::PathBuf;
use std::sync::Arc;
use tokio::sync::Mutex;

/// Leave time within the host drain for process, reader, and profile collection.
const NATIVE_CLOSE_GRACE: std::time::Duration = std::time::Duration::from_millis(500);

type Result<T, E = ProviderError> = std::result::Result<T, E>;

#[derive(Debug, thiserror::Error)]
enum OpenError {
    #[error(transparent)]
    Provider(#[from] ProviderError),
    #[error(transparent)]
    Connection(#[from] AcpConnectionError),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("ACP session response has no conversation identity")]
    MissingIdentity,
    #[error("ACP loaded a different conversation identity")]
    WrongIdentity,
}

/// Keep native configuration failures classifiable until the provider boundary reports them.
#[derive(Debug, thiserror::Error)]
pub(super) enum ConfigureError {
    #[error(transparent)]
    Connection(#[from] AcpConnectionError),
    #[error(transparent)]
    Provider(#[from] ProviderError),
    #[error(transparent)]
    Unsupported(#[from] forge_provider_api::capability::UnsupportedCapabilityError),
    #[error("ACP configuration response is invalid: {0}")]
    Json(#[source] serde_json::Error),
    #[error("{0}")]
    Protocol(&'static str),
}

/// Native session configuration prepared by the host's resource owner.
pub(super) struct ThreadOptions {
    pub(crate) resume_session: Option<ProviderSessionId>,
    pub(crate) tool_endpoint: Option<forge_provider_api::session::HostToolEndpoint>,
    /// Native servers used for permission routing without supplying duplicate ACP launches.
    pub(crate) native_servers: Vec<String>,
    /// Preserve host base instructions independently from per-invocation guidance.
    pub(crate) system_instructions: String,
    /// Native resources that stay fixed until the thread is opened again.
    pub(crate) selection: ResourceOverrides,
}

enum SessionInstructions {
    NativeAppend { resumed_prelude: Option<String> },
    PromptPrelude(String),
}

/// Describe exactly which selection writes completed before the prompt stopped.
pub(super) enum ConfigurationOutcome {
    /// Model and effort are confirmed. Stopping may have prevented a later mode write.
    Configured,
    /// The stop prevented all model and effort writes.
    Cancelled,
    /// The model setter completed before the stop prevented the effort setter.
    ModelOnly,
}

/// Bind a Forge thread to its native ACP session, connection, and callbacks.
pub(super) struct AcpThread {
    cli_launch: Option<crate::transport::AcpCliLaunch>,
    usage_plan: Option<String>,
    session_id: ProviderSessionId,
    transport: AcpConnection,
    state: Arc<AcpCallbacks>,
    initialized: Handshake,
    initial_model: ModelSelection,
    instructions: SessionInstructions,
    transcript: Option<PathBuf>,
    /// Native resources selected when the thread was opened.
    pub(super) selection: ResourceOverrides,
    /// Model selection that the agent last confirmed.
    pub(super) model: Mutex<ModelSelection>,
}

impl AcpThread {
    /// Negotiate and open native history without owning host tools or policy.
    pub(super) async fn open(
        launch: AcpLaunch<'_>,
        state: Arc<AcpCallbacks>,
        mut options: ThreadOptions,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Self, ProviderError> {
        let selection = std::mem::take(&mut options.selection);
        let requirement = runtime_requirement(launch.command);
        let profile = launch.profile;
        let workspace = launch.workspace;
        let cli_launch = crate::transport::AcpCliLaunch::from_acp(&launch);
        let transport = AcpConnection::launch_retained(launch, state.clone(), cleanup)
            .await
            .map_err(|source| {
                launch_failure(&requirement, ProviderOperation::ThreadOpen, source)
            })?;
        let (initialized, session_id, response, instructions) =
            match open_native_session(&transport, &state, &requirement, workspace, options).await {
                Ok(opened) => opened,
                Err(error) => return Err(collect_failed_open(&transport, &state, error).await),
            };
        let initial_model = opening_model(&response.catalog);
        let usage_plan = response
            .meta
            .and_then(|meta| meta.antigravity)
            .and_then(|subscription| subscription.tier)
            .and_then(|tier| tier.name)
            .filter(|name| !name.trim().is_empty());
        state.update_catalog(response.catalog).await;
        Ok(Self {
            cli_launch,
            usage_plan,
            transcript: profile
                .and_then(|profile| crate::events::transcript::path(profile, session_id.as_str())),
            session_id,
            transport,
            state,
            initialized,
            initial_model,
            instructions,
            selection,
            model: Mutex::default(),
        })
    }

    /// Access the callbacks retained by this ACP connection.
    pub(super) fn callbacks(&self) -> &AcpCallbacks {
        &self.state
    }

    /// Get the CLI context associated with this native session.
    pub(super) fn cli_launch(&self) -> Option<&crate::transport::AcpCliLaunch> {
        self.cli_launch.as_ref()
    }

    /// Get the subscription label reported by the agent.
    pub(super) fn usage_plan(&self) -> Option<&str> {
        self.usage_plan.as_deref()
    }

    /// Get the opaque ACP session identity for this thread.
    pub(super) fn session_id(&self) -> &ProviderSessionId {
        &self.session_id
    }

    /// Observe the CLI's transcript from the point before this invocation starts.
    pub(super) async fn transcript_cursor(
        &self,
    ) -> Option<crate::events::transcript::TranscriptCursor> {
        crate::events::transcript::TranscriptCursor::capture(self.transcript.as_deref()?).await
    }

    /// Report the native adapter version from the initialization handshake.
    pub(crate) fn version(&self) -> Option<String> {
        self.initialized.agent_info.version.clone()
    }

    /// Report native image support before the host prepares attachments.
    pub(crate) fn supports_images(&self) -> bool {
        self.initialized
            .agent_capabilities
            .prompt_capabilities
            .image
    }

    /// Get the base instructions for each ordinary primary prompt that relies on a prelude.
    ///
    /// Bundled Antigravity can compact without reporting it, so a prior prompt cannot establish
    /// that instructions delivered as user content remain visible in the next turn.
    pub(super) fn prompt_instructions(&self) -> Option<&str> {
        match &self.instructions {
            SessionInstructions::NativeAppend { resumed_prelude } => resumed_prelude.as_deref(),
            SessionInstructions::PromptPrelude(text) => Some(text.as_str()),
        }
        .filter(|text| !text.trim().is_empty())
    }

    /// Commit native prompt or steering evidence through the host's receipt.
    ///
    /// A root prompt is accepted at the session's first activity for its turn. A steer joins a
    /// turn that is already reporting activity, so that activity cannot be attributed to it.
    /// It is accepted when the agent replies to the request it interrupted, which is how
    /// Antigravity hands the running turn to the steer, or else by its own reply.
    /// `acceptance` fires at that point.
    pub(super) async fn submit(
        &self,
        method: crate::input::AcpSubmission,
        parameter: acp::PromptRequest,
        receipt: Arc<dyn forge_provider_api::submission::InputReceipt>,
        send: Option<&forge_provider_api::submission::SendReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        acceptance: Option<crate::input::AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let prompt_activity = match method {
            crate::input::AcpSubmission::Prompt => Some(&self.state.prompt_activity),
            crate::input::AcpSubmission::Steer => None,
        };
        crate::input::submit(
            &self.transport,
            method,
            parameter,
            receipt,
            send,
            cancellation,
            prompt_activity,
            acceptance,
        )
        .await
    }

    /// Ask the worker to flush and close the ACP session before process collection.
    pub(super) async fn close_native(&self) -> Result<(), ProviderError> {
        self.transport
            .request(
                "session/close",
                acp::CloseSessionRequest::new(acp::SessionId::new(self.session_id.as_str())),
            )
            .await
            .map_err(|error| {
                crate::error::acp(error, forge_provider_api::ProviderOperation::ThreadClose)
            })
    }

    /// Copy the negotiated live history and release the child for independent resume.
    pub(super) async fn fork(
        &self,
        workspace: &str,
    ) -> Result<forge_provider_api::ProviderSessionId> {
        use forge_provider_api::ProviderSessionId;
        use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};

        let operation = ProviderOperation::ThreadFork;
        if self
            .initialized
            .agent_capabilities
            .session_capabilities
            .fork
            .is_none()
        {
            return Err(UnsupportedCapabilityError(ProviderFeature::LiveFork).into());
        }
        let response: acp::ForkSessionResponse = self
            .transport
            .request_decoded(
                "session/fork",
                wire::OpenSession {
                    cwd: workspace,
                    mcp_servers: Vec::new(),
                    session_id: Some(self.session_id.as_str()),
                    meta: None,
                },
            )
            .await
            .map_err(|error| crate::error::acp(error, operation))?
            .map_err(|error| {
                forge_provider_runtime::error::failure(operation, ProviderErrorKind::Protocol)
                    .with_source(error)
            })?;
        let id = ProviderSessionId::try_from(response.session_id.0.as_ref()).map_err(|error| {
            forge_provider_runtime::error::failure(operation, ProviderErrorKind::Protocol)
                .with_source(error)
        })?;
        if id == self.session_id {
            return Err(forge_provider_runtime::error::failure(
                operation,
                ProviderErrorKind::Protocol,
            ));
        }
        self.transport
            .request(
                "session/close",
                acp::CloseSessionRequest::new(response.session_id),
            )
            .await
            .map_err(|error| crate::error::acp(error, operation))?;
        Ok(id)
    }

    /// Get native response evidence retained independently of receipt persistence.
    pub(super) fn prompt_end(
        &self,
        input: &forge_provider_api::CoveredInput,
    ) -> Option<crate::transport::response::NativePromptEnd> {
        self.transport.prompt_end(input)
    }

    /// Interrupt the native turn while retaining the outstanding prompt's terminal response.
    pub(super) fn cancel(
        &self,
        cancellation: &crate::transport::PromptCancellation,
    ) -> Result<(), ProviderError> {
        cancellation
            .notify(&self.transport, self.session_id.as_str())
            .map_err(|error| {
                crate::error::acp(error, forge_provider_api::ProviderOperation::TurnInterrupt)
            })
    }

    /// Apply native model, reasoning, and plan mode settings.
    pub(super) async fn configure(
        &self,
        model: Option<&str>,
        effort: Option<&str>,
        mode: ExecutionMode,
        cancellation: Option<&PromptCancellation>,
    ) -> std::result::Result<ConfigurationOutcome, ConfigureError> {
        // Confirm the model before using the replacement effort control it advertises.
        let catalog = self.state.catalog().await;
        if let Some(model) = model {
            if let Some(option) = find_option(&catalog, "model") {
                let Some(response) = self.set_config_option(option, model, cancellation).await?
                else {
                    return Ok(ConfigurationOutcome::Cancelled);
                };
                if option_selection(&response, &option.id) != Some(model) {
                    return Err(ConfigureError::Protocol(
                        "ACP model setter did not confirm the requested selection",
                    ));
                }
                self.state.update_options(response.config_options).await;
            } else if self
                .transport
                .request_configuration(
                    "session/set_model",
                    wire::SetModel {
                        session_id: self.session_id.as_str(),
                        model_id: model,
                    },
                    cancellation,
                )
                .await?
                .is_none()
            {
                return Ok(ConfigurationOutcome::Cancelled);
            }
        }

        // Confirm effort against the selected model before changing plan mode.
        if let Some(effort) = effort {
            let catalog = self.state.catalog().await;
            let option = effort_option(&catalog).ok_or(
                forge_provider_api::capability::UnsupportedCapabilityError(
                    forge_provider_api::capability::ProviderFeature::EffortSelection,
                ),
            )?;
            if option.current_value.as_deref() != Some(effort) {
                let Some(response) = self.set_config_option(option, effort, cancellation).await?
                else {
                    return Ok(if model.is_some() {
                        ConfigurationOutcome::ModelOnly
                    } else {
                        ConfigurationOutcome::Cancelled
                    });
                };
                if !(option_selection(&response, &option.id) == Some(effort)
                    && find_option(&catalog, "model").is_none_or(|model| {
                        option_selection(&response, &model.id) == model.current_value.as_deref()
                    }))
                {
                    return Err(ConfigureError::Protocol(
                        "ACP effort setter did not confirm the requested selection for the current model",
                    ));
                }
                self.state.update_options(response.config_options).await;
            }
        }

        // A stopped invocation keeps its confirmed selection and skips an unstarted mode write.
        let modes = &catalog.modes.available_modes;
        let planning = mode == ExecutionMode::Planning;
        let plan_mode = if planning {
            ["plan", "architect"]
                .into_iter()
                .find(|id| modes.iter().any(|mode| mode.id == *id))
        } else {
            None
        };
        let desired = plan_mode.unwrap_or("default");
        if modes.iter().any(|mode| mode.id == desired) {
            let _ = self
                .transport
                .request_configuration(
                    "session/set_mode",
                    acp::SetSessionModeRequest::new(
                        acp::SessionId::new(self.session_id.as_str()),
                        desired,
                    ),
                    cancellation,
                )
                .await?;
        }
        Ok(ConfigurationOutcome::Configured)
    }

    /// Parse a complete option snapshot after the admitted setter request settles.
    async fn set_config_option(
        &self,
        option: &ConfigOption,
        selection: &str,
        cancellation: Option<&PromptCancellation>,
    ) -> std::result::Result<Option<Catalog>, ConfigureError> {
        self.transport
            .request_config_option(
                acp::SetSessionConfigOptionRequest::new(
                    acp::SessionId::new(self.session_id.as_str()),
                    option.id.clone(),
                    acp::SessionConfigOptionValue::value_id(selection.to_owned()),
                ),
                cancellation,
            )
            .await
            .map_err(|error| match error {
                crate::transport::ConfigOptionError::Connection(source) => {
                    ConfigureError::Connection(source)
                }
                crate::transport::ConfigOptionError::Json(source) => ConfigureError::Json(source),
                crate::transport::ConfigOptionError::InvalidOptions => {
                    ConfigureError::Protocol("ACP setter returned invalid configuration options")
                }
            })
    }

    /// Send a title only to an agent that negotiated the ACP title setter.
    pub(super) async fn rename(&self, title: String) {
        if self.state.gate.is_admitting()
            && self
                .initialized
                .agent_capabilities
                .session_capabilities
                .title
                .is_some()
        {
            let _ = self
                .transport
                .request(
                    "session/set_title",
                    wire::SetTitle {
                        session_id: self.session_id.as_str(),
                        title: &title,
                    },
                )
                .await;
        }
    }

    /// Check for negotiated session updates independently of MCP tool registration.
    pub(super) fn reports_children(&self) -> bool {
        self.initialized
            .agent_capabilities
            .session_capabilities
            .subagents
            .is_some()
    }

    /// Refine the host descriptor using negotiated native capabilities.
    pub(crate) async fn capabilities(
        &self,
        mut capability: ProviderCapability,
    ) -> ProviderCapability {
        capability.live_fork &=
            matches!(self.instructions, SessionInstructions::NativeAppend { .. })
                && self
                    .initialized
                    .agent_capabilities
                    .session_capabilities
                    .fork
                    .is_some();
        capability.agent.observe = self.reports_children();
        let catalog = self.state.catalog().await;
        capability.effort_selection = supports_effort(&catalog);
        capability
    }

    /// Get the native selection captured before Forge applies session or task settings.
    pub(super) fn initial_model(&self) -> &ModelSelection {
        &self.initial_model
    }

    /// Decode native model and reasoning choices for the host catalog.
    pub(crate) async fn models(&self) -> Vec<ProviderModel> {
        let mut models = self.workspace_models().await;
        for model in &mut models {
            model.is_default = self.initial_model.model.as_deref() == Some(model.id.as_str());
        }
        models
    }

    /// Read the unmodified opening catalog before applying a new thread's model.
    pub(super) async fn workspace_models(&self) -> Vec<ProviderModel> {
        let catalog = self.state.catalog().await;
        let vision = self
            .initialized
            .agent_capabilities
            .prompt_capabilities
            .image;
        decode_model_catalog(&catalog, vision)
    }
}

#[async_trait]
impl DedicatedThread for AcpThread {
    type Callbacks = PromptCallbacks;
    type Prompt = SteeredPrompt;

    fn gate(&self) -> &CallbackGate<PromptCallbacks> {
        &self.callbacks().gate
    }

    fn stop(prompt: &SteeredPrompt) {
        prompt.cancellation.stop();
    }

    async fn run_prompt(
        binding: Arc<AcpBinding>,
        prompt: SteeredPrompt,
        request: PromptRequest,
        acceptance: &mut PromptAcceptance,
        start: NativeTurnStart,
    ) -> Result<TurnResult, ProviderError> {
        run_prompt(&binding, &prompt, request, acceptance, start).await
    }

    /// Answer pending permission requests, which hold the prompt's reply until they return.
    async fn interrupt(&self, scope: &InvocationScope) {
        self.gate().revoke_invocation(scope).await;
    }

    /// Wait for steers whose replies outlast a turn that ended early.
    async fn join_late_input(prompt: &SteeredPrompt) {
        prompt.join_steers().await;
    }

    async fn request_close(
        binding: &AcpBinding,
        prompt: Option<&SteeredPrompt>,
    ) -> Result<(), ProviderError> {
        if let Some(prompt) = prompt {
            return binding.native.cancel(&prompt.cancellation);
        }
        if !has_live_session(binding).await {
            return Ok(());
        }
        // Configuration can hold the operation lock until transport cleanup unblocks its RPC.
        // Bound the entire graceful attempt so this close always reaches that cleanup.
        let graceful = tokio::time::timeout(NATIVE_CLOSE_GRACE, async {
            let _operation = binding.operation.lock().await;
            if has_live_session(binding).await {
                binding.native.close_native().await?;
            }
            Ok(())
        });
        graceful.await.unwrap_or_else(|source| {
            Err(
                failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout)
                    .with_source(source),
            )
        })
    }
}

/// Report whether the agent can still answer `session/close`.
///
/// A forced termination collects the transport while a profile it could not remove stays retained,
/// so the whole graph reads uncollected for a binding whose process is gone. A request sent there
/// would report the dead transport as the close's failure.
async fn has_live_session(binding: &AcpBinding) -> bool {
    !binding.cleanup.natives_collected() && binding.gate().binding_failure().await.is_none()
}

/// Create the version requirement for the selected executable.
pub(super) fn runtime_requirement(command: &[String]) -> RuntimeRequirement {
    let minimum = semver::Version::new(1, 5, 13);
    let runtime = PathBuf::from(command.first().map(String::as_str).unwrap_or("ACP"));
    RuntimeRequirement::new(crate::REGISTRATION.identity(), runtime, minimum)
}

/// Negotiate ACP before either model discovery or session attachment.
pub(super) async fn initialize(
    transport: &AcpConnection,
    requirement: &RuntimeRequirement,
    operation: ProviderOperation,
) -> Result<Handshake, ProviderError> {
    let initialized = transport
        .request_initialization(wire::Initialize::default())
        .await
        .map_err(|source| crate::error::acp(source, operation))?
        .map_err(|source| {
            ProviderError::failure(operation, ProviderErrorKind::Protocol).with_source(source)
        })?;
    validate_initialization(requirement, operation, &initialized)?;
    Ok(initialized)
}

/// Preserve an OS launch failure without exposing arguments or third-party error text.
pub(super) fn launch_failure(
    requirement: &RuntimeRequirement,
    operation: ProviderOperation,
    error: AcpConnectionError,
) -> ProviderError {
    let AcpConnectionError::Process { source, .. } = &error else {
        return crate::error::acp(error, operation);
    };
    let failure = match source.kind() {
        std::io::ErrorKind::NotFound => RuntimeLaunchError::NotFound,
        std::io::ErrorKind::PermissionDenied => RuntimeLaunchError::PermissionDenied,
        _ => RuntimeLaunchError::Unavailable,
    };
    ProviderError::RuntimeLaunch {
        provider: requirement.provider().clone(),
        runtime: requirement.runtime().to_owned(),
        failure,
    }
    .with_source(error)
}

/// Negotiate ACP and validate the session identity before exposing the live thread.
async fn open_native_session(
    transport: &AcpConnection,
    callbacks: &AcpCallbacks,
    requirement: &RuntimeRequirement,
    workspace: &str,
    options: ThreadOptions,
) -> Result<
    (
        Handshake,
        ProviderSessionId,
        wire::Opened,
        SessionInstructions,
    ),
    OpenError,
> {
    let initialized = initialize(transport, requirement, ProviderOperation::ThreadOpen).await?;
    let append = initialized
        .agent_capabilities
        .meta
        .as_ref()
        .and_then(|meta| meta.antigravity.as_ref())
        .and_then(|support| support.system_prompt.as_ref())
        .is_some_and(|system| system.append);
    let mut names = options.native_servers;
    let servers = options
        .tool_endpoint
        .iter()
        .map(host_tool_server)
        .collect::<Vec<_>>();
    if !servers.is_empty() {
        names.push(crate::tools::permission::HOST_TOOL_SERVER.to_owned());
    }
    callbacks.set_mcp_server_names(names)?;
    let parameter = wire::OpenSession {
        cwd: workspace,
        mcp_servers: servers,
        session_id: options
            .resume_session
            .as_ref()
            .map(ProviderSessionId::as_str),
        meta: append.then_some(wire::Metadata {
            antigravity: Some(wire::SystemPrompt {
                system_prompt: wire::Append {
                    append: &options.system_instructions,
                },
            }),
        }),
    };
    let mut response: wire::Opened = if let Some(id) = &options.resume_session {
        transport
            .request_decoded("session/resume", parameter)
            .await
            .map_err(|error| resume_failure(error, id.as_str()))?
    } else {
        transport.request_decoded("session/new", parameter).await?
    }?;
    let id = response
        .session_id
        .take()
        .and_then(|id| ProviderSessionId::try_from(id).ok())
        .or_else(|| options.resume_session.clone())
        .ok_or(OpenError::MissingIdentity)?;
    if let Some(expected) = &options.resume_session
        && &id != expected
    {
        return Err(OpenError::WrongIdentity);
    }
    let instructions = if append {
        // Resumed sessions can retain stale system instructions until compaction.
        SessionInstructions::NativeAppend {
            resumed_prelude: options.resume_session.map(|_| options.system_instructions),
        }
    } else {
        SessionInstructions::PromptPrelude(options.system_instructions)
    };
    Ok((initialized, id, response, instructions))
}

/// Offer Forge's own tools as an HTTP server the CLI connects to.
fn host_tool_server(endpoint: &forge_provider_api::session::HostToolEndpoint) -> acp::McpServer {
    acp::McpServer::Http(
        acp::McpServerHttp::new(crate::tools::permission::HOST_TOOL_SERVER, &endpoint.url).headers(
            endpoint
                .headers
                .iter()
                .map(|(name, value)| acp::HttpHeader::new(name, value))
                .collect(),
        ),
    )
}

fn opening_model(catalog: &Catalog) -> ModelSelection {
    ModelSelection {
        model: current_model_id(catalog).map(str::to_owned),
        reasoning: effort_option(catalog)
            .and_then(|option| option.current_value.as_deref())
            .map(|effort| ReasoningSelection::Level(effort.to_owned()))
            .unwrap_or_default(),
        ..Default::default()
    }
}

async fn collect_failed_open(
    transport: &AcpConnection,
    callbacks: &AcpCallbacks,
    error: OpenError,
) -> ProviderError {
    let operation = ProviderOperation::ThreadOpen;
    let cause = match error {
        OpenError::Provider(cause) => cause,
        OpenError::Connection(source) => crate::error::acp(source, operation),
        OpenError::Json(source) => {
            ProviderError::failure(operation, ProviderErrorKind::Initialization).with_source(source)
        }
        OpenError::MissingIdentity | OpenError::WrongIdentity => ProviderError::from_failure(
            ProviderOperationError::new(operation, ProviderErrorKind::Initialization),
            Some(error.to_string()),
        ),
    };
    callbacks.gate.invalidate(cause.clone()).await;
    match transport.shutdown().await {
        Ok(()) => cause,
        Err(cleanup) => cause.with_secondary(crate::error::acp(cleanup, operation)),
    }
}

/// Preserve the native read failure alongside the explanation for the saved thread.
fn resume_failure(error: AcpConnectionError, id: &str) -> OpenError {
    let AcpConnectionError::Remote { source, .. } = &error else {
        return OpenError::Connection(error);
    };
    let Some(native) = source.downcast_ref::<agent_client_protocol::Error>() else {
        return OpenError::Connection(error);
    };
    if native.code != agent_client_protocol::ErrorCode::INTERNAL_ERROR
        || native.message
            != format!("Failed to read session {id}; retry, or load it with session/load")
    {
        return OpenError::Connection(error);
    }
    ProviderError::from_failure(
        ProviderOperationError::new(
            ProviderOperation::ThreadOpen,
            ProviderErrorKind::Initialization,
        ),
        Some(format!(
            "{}\nAntigravity could not read the saved conversation.",
            native.message
        )),
    )
    .with_source(error)
    .into()
}

/// Validate the reported runtime and selected ACP protocol before session or authentication use.
fn validate_initialization(
    requirement: &RuntimeRequirement,
    operation: ProviderOperation,
    initialized: &Handshake,
) -> Result<(), ProviderError> {
    requirement.validate(initialized.agent_info.version.as_deref())?;
    let capabilities = &initialized.agent_capabilities;
    let explanation = if initialized.protocol_version != 1 {
        "Antigravity did not negotiate ACP version 1. Check the configured runtime."
    } else if capabilities.session_capabilities.resume.is_none()
        || capabilities.session_capabilities.close.is_none()
    {
        "Antigravity did not advertise ACP session resume and close. Check the configured runtime."
    } else if !capabilities.mcp_capabilities.http {
        "Antigravity did not advertise HTTP MCP. Launch it with agy acp --process-per-session."
    } else {
        return Ok(());
    };
    Err(ProviderError::from_failure(
        ProviderOperationError::new(operation, ProviderErrorKind::Protocol),
        Some(explanation.to_owned()),
    ))
}

#[cfg(test)]
mod tests;
