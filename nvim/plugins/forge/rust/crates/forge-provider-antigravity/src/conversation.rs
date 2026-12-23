use super::AcpKind as ProviderKind;
use super::session::AcpSessionState;
use super::{AcpConnection, AcpConnectionError, AcpLaunch};
use crate::events::{self as wire, Catalog, Choice, ConfigOption, Handshake};
use crate::transport::PromptCancellation;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::error::RuntimeLaunchFailure;
use forge_provider_api::generation::ReasoningSelection;
use forge_provider_api::version::RuntimeRequirement;
use forge_provider_api::{
    ExecutionMode, ModelSelection, ProviderCapability, ProviderError, ProviderFailure,
    ProviderFailureKind, ProviderModel, ProviderOperation,
};
use std::path::PathBuf;
use std::sync::Arc;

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
    #[error("Unsupported ACP MCP transport")]
    UnsupportedMcpTransport,
}

/// Keep native configuration failures classifiable until the provider boundary reports them.
#[derive(Debug, thiserror::Error)]
pub(super) enum ConfigureError {
    #[error(transparent)]
    Connection(#[from] AcpConnectionError),
    #[error(transparent)]
    Provider(#[from] ProviderError),
    #[error(transparent)]
    Unsupported(#[from] forge_provider_api::capability::UnsupportedCapability),
    #[error("ACP configuration response is invalid: {0}")]
    Json(#[source] serde_json::Error),
    #[error("{0}")]
    InvalidSelection(&'static str),
    #[error("{0}")]
    Protocol(String),
}

/// Native session configuration prepared by the host's resource owner.
pub struct ConversationOptions {
    pub kind: ProviderKind,
    pub workspace: String,
    pub session_id: Option<String>,
    pub control_endpoint: Option<forge_provider_api::session::HostToolEndpoint>,
    pub mcp_servers: Vec<acp::McpServer>,
    /// Native servers used for permission routing without supplying duplicate ACP launches.
    pub native_servers: Vec<String>,
    /// Preserve host base instructions independently from per-invocation guidance.
    pub system_instructions: String,
}

enum InstructionDelivery {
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

/// Own the connection, negotiated capabilities, and native session configuration.
pub struct AcpConversation {
    cli_launch: Option<crate::transport::AcpCliLaunch>,
    usage_plan: Option<String>,
    id: String,
    transport: AcpConnection,
    state: Arc<AcpSessionState>,
    initialized: Handshake,
    initial_model: ModelSelection,
    instructions: InstructionDelivery,
    transcript: Option<PathBuf>,
}

impl AcpConversation {
    /// Negotiate and open native history without owning host tools or policy.
    pub(super) async fn open(
        launch: AcpLaunch<'_>,
        state: Arc<AcpSessionState>,
        options: ConversationOptions,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Self, ProviderError> {
        let requirement = runtime_requirement(options.kind, launch.command);
        let profile = launch.profile;
        let cli_launch = launch.cli_spec();
        let transport = AcpConnection::launch_retained(launch, state.clone(), cleanup)
            .await
            .map_err(|source| {
                launch_failure(&requirement, ProviderOperation::ThreadOpen, source)
            })?;
        let result: std::result::Result<
            (
                String,
                Handshake,
                ModelSelection,
                InstructionDelivery,
                Option<String>,
            ),
            OpenError,
        > = async {
            let initialized =
                initialize(&transport, &requirement, ProviderOperation::ThreadOpen).await?;
            let mut servers = Vec::new();
            if let Some(endpoint) = &options.control_endpoint {
                servers.push(super::resources::http_server(
                    crate::tools::permission::HOST_TOOL_SERVER,
                    &endpoint.url,
                    &endpoint.headers,
                ));
            }
            servers.extend(options.mcp_servers);
            let mut server_names = servers
                .iter()
                .map(|server| match server {
                    acp::McpServer::Http(server) => Ok(server.name.clone()),
                    acp::McpServer::Stdio(server) => Ok(server.name.clone()),
                    _ => Err(OpenError::UnsupportedMcpTransport),
                })
                .collect::<std::result::Result<Vec<_>, OpenError>>()?;
            server_names.extend(options.native_servers);
            state.set_mcp_server_names(server_names)?;
            let append = initialized
                .agent_capabilities
                .meta
                .as_ref()
                .and_then(|meta| meta.antigravity.as_ref())
                .and_then(|support| support.system_prompt.as_ref())
                .is_some_and(|system| system.append);
            let parameter = wire::OpenSession {
                cwd: &options.workspace,
                mcp_servers: servers,
                session_id: options.session_id.as_deref(),
                meta: append.then_some(wire::Metadata {
                    antigravity: Some(wire::SystemPrompt {
                        system_prompt: wire::Append {
                            append: options.system_instructions.as_str(),
                        },
                    }),
                }),
            };
            let response: wire::Opened = if let Some(id) = &options.session_id {
                transport
                    .request_decoded("session/resume", parameter)
                    .await
                    .map_err(|error| resume_failure(error, id))?
            } else {
                transport.request_decoded("session/new", parameter).await?
            }?;
            let instructions = if append {
                // Native adapters can retain their original system prompt on resume until compaction.
                // Supply current instructions as input too so resume cannot defer the host contract.
                InstructionDelivery::NativeAppend {
                    resumed_prelude: options
                        .session_id
                        .as_ref()
                        .map(|_| options.system_instructions.clone()),
                }
            } else {
                InstructionDelivery::PromptPrelude(options.system_instructions)
            };
            let id = response
                .session_id
                .as_deref()
                .filter(|id| !id.trim().is_empty())
                .map(str::to_owned)
                .or_else(|| options.session_id.clone())
                .ok_or(OpenError::MissingIdentity)?;
            if let Some(expected) = &options.session_id
                && &id != expected
            {
                return Err(OpenError::WrongIdentity);
            }
            let initial_model = ModelSelection {
                model: current_model_id(&response.catalog).map(str::to_owned),
                reasoning: effort_option(&response.catalog)
                    .and_then(|option| option.current_value.as_deref())
                    .map(|effort| ReasoningSelection::Level(effort.to_owned()))
                    .unwrap_or_default(),
                ..Default::default()
            };
            let usage_plan = response
                .meta
                .and_then(|meta| meta.antigravity)
                .and_then(|subscription| subscription.tier)
                .and_then(|tier| tier.name)
                .filter(|name| !name.trim().is_empty());
            state.update_catalog(response.catalog).await;
            Ok((id, initialized, initial_model, instructions, usage_plan))
        }
        .await;
        match result {
            Ok((id, initialized, initial_model, instructions, usage_plan)) => Ok(Self {
                cli_launch,
                usage_plan,
                transcript: profile
                    .and_then(|profile| crate::events::transcript::path(profile, &id)),
                id,
                transport,
                state,
                initialized,
                initial_model,
                instructions,
            }),
            Err(error) => {
                let diagnostic = error.to_string();
                let cause = match error {
                    OpenError::Provider(cause) => cause,
                    OpenError::Connection(source) => {
                        crate::error::acp(source, ProviderOperation::ThreadOpen)
                    }
                    OpenError::Json(source) => ProviderError::failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::Initialization,
                    )
                    .with_source(source),
                    OpenError::MissingIdentity
                    | OpenError::WrongIdentity
                    | OpenError::UnsupportedMcpTransport => ProviderError::from_failure(
                        ProviderFailure::new(
                            ProviderOperation::ThreadOpen,
                            ProviderFailureKind::Initialization,
                        ),
                        Some(diagnostic),
                    ),
                };
                state.invalidate_binding(cause.clone()).await;
                transport.retain_failure(cause.clone()).await;
                match transport.shutdown().await {
                    Ok(()) => Err(cause),
                    Err(cleanup) => Err(ProviderError::OperationAndCleanupFailed {
                        cause: Box::new(cause),
                        cleanup: Box::new(crate::error::acp(
                            cleanup,
                            forge_provider_api::ProviderOperation::ThreadOpen,
                        )),
                    }),
                }
            }
        }
    }

    /// Get the native CLI context associated with this conversation.
    pub(super) fn cli_launch(&self) -> Option<&crate::transport::AcpCliLaunch> {
        self.cli_launch.as_ref()
    }

    /// Get the subscription label reported by this conversation.
    pub(super) fn usage_plan(&self) -> Option<&str> {
        self.usage_plan.as_deref()
    }

    /// Get the negotiated provider conversation identity.
    pub fn id(&self) -> &str {
        &self.id
    }

    /// Observe the CLI's transcript from the point before this invocation starts.
    pub(super) async fn transcript_cursor(
        &self,
    ) -> Option<crate::events::transcript::TranscriptCursor> {
        crate::events::transcript::TranscriptCursor::capture(self.transcript.as_deref()?).await
    }

    /// Report the native adapter version from the initialization handshake.
    pub fn version(&self) -> Option<String> {
        self.initialized.agent_info.version.clone()
    }

    /// Report native image support before the host prepares attachments.
    pub fn supports_images(&self) -> bool {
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
            InstructionDelivery::NativeAppend { resumed_prelude } => resumed_prelude.as_deref(),
            InstructionDelivery::PromptPrelude(text) => Some(text.as_str()),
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
        receipt: Option<Arc<dyn forge_provider_api::submission::InputReceipt>>,
        dispatch: Option<&forge_provider_api::submission::DispatchReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        acceptance: Option<crate::input::AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let observation: Option<&dyn crate::input::PromptObservation> = match method {
            crate::input::AcpSubmission::Prompt => Some(self.state.as_ref()),
            crate::input::AcpSubmission::Steer => None,
        };
        self.transport
            .submit(
                method,
                parameter,
                receipt,
                dispatch,
                cancellation,
                observation,
                acceptance,
            )
            .await
    }

    /// Ask the worker to flush and release its conversation before process collection.
    pub(super) async fn close_native(&self) -> Result<(), ProviderError> {
        self.transport
            .request(
                "session/close",
                acp::CloseSessionRequest::new(acp::SessionId::new(self.id.as_str())),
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
    ) -> Result<forge_provider_api::ProviderForkResult> {
        use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
        use forge_provider_api::{ProviderForkResult, ProviderSessionId};

        let operation = ProviderOperation::ThreadFork;
        if self
            .initialized
            .agent_capabilities
            .session_capabilities
            .fork
            .is_none()
        {
            return Err(UnsupportedCapability(ProviderFeature::LiveFork).into());
        }
        let response: acp::ForkSessionResponse = self
            .transport
            .request_decoded(
                "session/fork",
                wire::OpenSession {
                    cwd: workspace,
                    mcp_servers: Vec::new(),
                    session_id: Some(&self.id),
                    meta: None,
                },
            )
            .await
            .map_err(|error| crate::error::acp(error, operation))?
            .map_err(|error| {
                forge_provider_runtime::error::failure(operation, ProviderFailureKind::Protocol)
                    .with_source(error)
            })?;
        let id = ProviderSessionId::try_from(response.session_id.0.as_ref()).map_err(|error| {
            forge_provider_runtime::error::failure(operation, ProviderFailureKind::Protocol)
                .with_source(error)
        })?;
        if id.as_str() == self.id {
            return Err(forge_provider_runtime::error::failure(
                operation,
                ProviderFailureKind::Protocol,
            ));
        }
        self.transport
            .request(
                "session/close",
                acp::CloseSessionRequest::new(response.session_id),
            )
            .await
            .map_err(|error| crate::error::acp(error, operation))?;
        Ok(ProviderForkResult::unprofiled(id))
    }

    /// Get native response evidence retained independently of receipt persistence.
    pub(super) fn prompt_end(
        &self,
        input: &forge_provider_api::CoveredInput,
    ) -> Option<crate::transport::response::NativePromptEnd> {
        self.transport.prompt_end(input)
    }

    /// Interrupt this conversation while retaining the outstanding prompt's terminal response.
    pub(super) fn cancel(
        &self,
        cancellation: &crate::transport::PromptCancellation,
    ) -> Result<(), ProviderError> {
        cancellation
            .notify(&self.transport, &self.id)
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
                    return Err(ConfigureError::InvalidSelection(
                        "ACP model setter did not confirm the requested selection",
                    ));
                }
                self.state.update_options(response.config_options).await;
            } else if self
                .transport
                .request_configuration(
                    "session/set_model",
                    wire::SetModel {
                        session_id: &self.id,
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
                forge_provider_api::capability::UnsupportedCapability(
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
                    return Err(ConfigureError::InvalidSelection(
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
                    acp::SetSessionModeRequest::new(acp::SessionId::new(self.id.as_str()), desired),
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
                    acp::SessionId::new(self.id.as_str()),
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
                crate::transport::ConfigOptionError::InvalidOptions => ConfigureError::Protocol(
                    "ACP setter returned invalid configuration options".into(),
                ),
            })
    }

    /// Send a title only to an agent that negotiated the ACP title setter.
    pub(super) async fn rename(&self, title: String) {
        if self.state.is_admitting()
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
                        session_id: &self.id,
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
    pub async fn capabilities(&self, mut capability: ProviderCapability) -> ProviderCapability {
        capability.live_fork &=
            matches!(self.instructions, InstructionDelivery::NativeAppend { .. })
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
    pub async fn models(&self) -> Result<Vec<ProviderModel>> {
        let mut models = self.workspace_models().await;
        for model in &mut models {
            model.is_default = self.initial_model.model.as_deref() == Some(model.id.as_str());
        }
        Ok(models)
    }

    /// Read the unmodified opening catalog before applying a new conversation's model.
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

/// Decode selectable model IDs and the reasoning levels offered for each model.
///
/// Use the configurable families as model IDs. The opening snapshot supplies reasoning levels for
/// inactive families, while the live effort control describes the active family.
pub(super) fn decode_model_catalog(catalog: &Catalog, vision: bool) -> Vec<ProviderModel> {
    let variants = &catalog.models.available_models;
    let families = find_option(catalog, "model").and_then(|option| option.options.as_ref());
    let current_model = current_model_id(catalog);
    let effort = effort_option(catalog);
    let selected_effort = effort.and_then(|option| option.current_value.as_deref());
    let current_efforts: Vec<&str> = effort
        .and_then(|option| option.options.as_ref())
        .into_iter()
        .flatten()
        .filter_map(|option| option.value.as_deref())
        .collect();
    let non_empty = |value: &Option<String>| {
        value
            .as_deref()
            .filter(|text| !text.trim().is_empty())
            .map(str::to_owned)
    };
    families
        .unwrap_or(variants)
        .iter()
        .filter_map(|model| {
            let id = model.model_id.as_deref().or(model.value.as_deref())?;
            let mut efforts = match families {
                Some(families) if Some(id) != current_model => variants
                    .iter()
                    .filter_map(|variant| variant.model_id.as_deref())
                    .filter(|variant| model_family(variant, families) == Some(id))
                    .filter_map(|variant| variant_effort(variant, id))
                    .collect(),
                _ => current_efforts.clone(),
            };
            efforts.sort_by_key(|effort| {
                let rank = match *effort {
                    "low" => 0,
                    "medium" => 1,
                    "high" => 2,
                    "xhigh" => 3,
                    _ => 4,
                };
                (rank, *effort)
            });
            efforts.dedup();
            let default_reasoning = selected_effort
                .filter(|effort| current_model == Some(id) && efforts.contains(effort));
            Some(ProviderModel {
                service_tiers: vec![forge_provider_api::ServiceTier::Standard],
                id: id.into(),
                label: non_empty(&model.name),
                reasoning: efforts.into_iter().map(str::to_owned).collect(),
                default_reasoning: default_reasoning.map(str::to_owned),
                selected_reasoning: None,
                context_window: Vec::new(),
                default_context_window: None,
                selected_context_window: None,
                vision,
                description: non_empty(&model.description),
                is_default: current_model == Some(id),
            })
        })
        .collect()
}

/// Check whether any available model accepts a reasoning effort.
pub(super) fn supports_effort(catalog: &Catalog) -> bool {
    decode_model_catalog(catalog, false)
        .iter()
        .any(|model| !model.reasoning.is_empty())
}

/// Get the selected model from the current configuration or the model snapshot.
pub(super) fn current_model_id(catalog: &Catalog) -> Option<&str> {
    find_option(catalog, "model")
        .and_then(|option| option.current_value.as_deref())
        .or(catalog.models.current_model_id.as_deref())
}

/// Get the advertised family that owns a concrete model identifier.
fn model_family<'catalog>(id: &str, families: &'catalog [Choice]) -> Option<&'catalog str> {
    families
        .iter()
        .filter_map(|family| family.value.as_deref())
        .filter(|family| id == *family || variant_effort(id, family).is_some())
        .max_by_key(|family| family.len())
}

/// Get the level encoded by a concrete model identifier.
fn variant_effort<'catalog>(id: &'catalog str, family: &str) -> Option<&'catalog str> {
    id.strip_prefix(family)?.strip_prefix('-')
}

/// Create the version requirement for the selected executable.
pub(super) fn runtime_requirement(kind: ProviderKind, command: &[String]) -> RuntimeRequirement {
    let minimum = match kind {
        ProviderKind::Antigravity => semver::Version::new(1, 5, 13),
    };
    let runtime = PathBuf::from(command.first().map(String::as_str).unwrap_or("ACP"));
    RuntimeRequirement::new(kind.id(), runtime, minimum)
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
            ProviderError::failure(operation, ProviderFailureKind::Protocol).with_source(source)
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
        std::io::ErrorKind::NotFound => RuntimeLaunchFailure::NotFound,
        std::io::ErrorKind::PermissionDenied => RuntimeLaunchFailure::PermissionDenied,
        _ => RuntimeLaunchFailure::Unavailable,
    };
    ProviderError::RuntimeLaunch {
        provider: requirement.provider().clone(),
        runtime: requirement.runtime().to_owned(),
        failure,
    }
    .with_source(error)
}

/// Preserve the native read failure alongside the saved-conversation explanation.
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
        ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::Initialization,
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
        ProviderFailure::new(operation, ProviderFailureKind::Protocol),
        Some(explanation.to_owned()),
    ))
}

/// Get the native config control for a category or identifier.
fn find_option<'catalog>(
    catalog: &'catalog Catalog,
    category: &str,
) -> Option<&'catalog ConfigOption> {
    catalog
        .config_options
        .iter()
        .find(|option| option.category.as_deref() == Some(category) || option.id == category)
}

/// Get the current model's native effort control when the CLI publishes one.
fn effort_option(catalog: &Catalog) -> Option<&ConfigOption> {
    find_option(catalog, "thought_level").or_else(|| find_option(catalog, "effort"))
}

/// Read the select value for the exact configuration control that was written.
fn option_selection<'catalog>(catalog: &'catalog Catalog, id: &str) -> Option<&'catalog str> {
    catalog
        .config_options
        .iter()
        .find(|option| option.id == id && option.kind.as_deref() == Some("select"))?
        .current_value
        .as_deref()
}

/// Advertise a model family control independently of its concrete native variants.
#[cfg(test)]
pub(super) fn family_catalog(variants: &[&str], families: &[&str], levels: &[&str]) -> Catalog {
    let control = |id: &str, values: &[&str]| ConfigOption {
        id: id.into(),
        current_value: Some(values[0].into()),
        options: Some(
            values
                .iter()
                .map(|value| Choice {
                    value: Some((*value).into()),
                    ..Default::default()
                })
                .collect(),
        ),
        ..Default::default()
    };
    Catalog {
        models: wire::Models {
            current_model_id: Some(variants[0].into()),
            available_models: variants
                .iter()
                .map(|variant| Choice {
                    model_id: Some((*variant).into()),
                    ..Default::default()
                })
                .collect(),
        },
        config_options: vec![control("model", families), control("thought_level", levels)],
        ..Default::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::support::peer::{Empty, Message, Request, reply};

    /// Attribute an incompatible handshake to the requested operation and explain the remedy.
    #[test]
    fn initialization_reports_missing_http_mcp_for_model_discovery() {
        let requirement = runtime_requirement(ProviderKind::Antigravity, &["agy".into()]);
        let operation = ProviderOperation::ModelList;
        let mut initialized = Handshake::default();
        initialized.agent_info.version = Some("1.5.13".into());
        initialized.protocol_version = 1;
        initialized.agent_capabilities.session_capabilities.resume = Some(wire::Capability {});
        initialized.agent_capabilities.session_capabilities.close = Some(wire::Capability {});
        let error = validate_initialization(&requirement, operation, &initialized).unwrap_err();
        assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.operation() == operation && failure.kind() == ProviderFailureKind::Protocol));
        assert!(
            error
                .message()
                .unwrap()
                .contains("agy acp --process-per-session")
        );

        initialized.agent_capabilities.mcp_capabilities.http = true;
        validate_initialization(&requirement, operation, &initialized).unwrap();
    }

    /// Reject an empty or stale `set_config_option` result before applying effort or mode.
    #[tokio::test]
    async fn configuration_rejects_unconfirmed_model_response() {
        for response in [None, Some(configuration_options("neon", "high"))] {
            let directory = tempfile::tempdir().unwrap();
            let peer = crate::support::InMemoryPeer::register(
                directory.path(),
                Box::new(move || {
                    let response = response.clone();
                    Box::new(move |request| {
                        if request.method == "session/set_config_option" {
                            vec![match &response {
                                Some(result) => reply(&request.id, result),
                                None => reply(&request.id, Empty {}),
                            }]
                        } else {
                            configuration_fixture_reply(request)
                        }
                    })
                }),
            );
            let conversation = configuration_fixture(&peer, directory.path()).await;
            assert!(
                conversation
                    .configure(Some("flash"), Some("high"), ExecutionMode::Default, None)
                    .await
                    .is_err()
            );
            assert_eq!(
                current_model_id(&conversation.state.catalog().await),
                Some("neon")
            );
            let requests = peer.requests();
            assert_eq!(
                requests
                    .iter()
                    .filter(|request| request.method == "session/set_config_option")
                    .count(),
                1
            );
            assert!(
                requests
                    .iter()
                    .all(|request| request.method != "session/set_mode")
            );
            conversation.transport.shutdown().await.unwrap();
        }
    }

    /// Confirm an effort change against the control the new model advertised in its reply.
    #[tokio::test]
    async fn configuration_checks_replacement_effort_response() {
        for (reported_effort, confirmed) in [("high", true), ("low", false)] {
            let directory = tempfile::tempdir().unwrap();
            let peer = crate::support::InMemoryPeer::register(
                directory.path(),
                Box::new(move || {
                    Box::new(move |request| {
                        if request.method != "session/set_config_option" {
                            return configuration_fixture_reply(request);
                        }
                        let params = &request.params;
                        let effort = match params.config_id.as_str() {
                            "model" => {
                                assert_eq!(params.value, "flash");
                                "low"
                            }
                            "replacement-effort" => {
                                assert_eq!(params.value, "high");
                                reported_effort
                            }
                            _ => panic!("stale effort control used after switching models"),
                        };
                        let mut selection = configuration_options("flash", effort);
                        selection.config_options[1].id = "replacement-effort";
                        vec![reply(&request.id, selection)]
                    })
                }),
            );
            let conversation = configuration_fixture(&peer, directory.path()).await;
            let result = conversation
                .configure(Some("flash"), Some("high"), ExecutionMode::Default, None)
                .await;
            assert_eq!(result.is_ok(), confirmed);
            let catalog = conversation.state.catalog().await;
            assert_eq!(
                effort_option(&catalog).unwrap().current_value.as_deref(),
                Some(reported_effort)
            );
            let requests = peer.requests();
            assert_eq!(
                requests
                    .iter()
                    .any(|request| request.method == "session/set_mode"),
                confirmed
            );
            conversation.transport.shutdown().await.unwrap();
        }
    }

    /// Hold the first setter on the wire and prove stop fences the next setter after collection.
    #[tokio::test]
    async fn configuration_stop_collects_model_without_publishing_followup_setters() {
        let directory = tempfile::tempdir().unwrap();
        let model_published = Arc::new(tokio::sync::Notify::new());
        let published = Arc::clone(&model_published);
        let peer = crate::support::InMemoryPeer::register(
            directory.path(),
            Box::new(move || {
                let published = Arc::clone(&published);
                let mut model_request = None;
                Box::new(move |request| match request.method.as_str() {
                    "session/set_config_option" if request.params.config_id == "model" => {
                        model_request = Some(request.id.clone());
                        published.notify_one();
                        Vec::new()
                    }
                    "fixture/release" => vec![
                        reply(
                            &model_request.take().unwrap(),
                            configuration_options("flash", "low"),
                        ),
                        reply(&request.id, Empty {}),
                    ],
                    "session/set_config_option" => {
                        vec![reply(&request.id, configuration_options("flash", "high"))]
                    }
                    _ => configuration_fixture_reply(request),
                })
            }),
        );
        let conversation = configuration_fixture(&peer, directory.path()).await;
        let cancellation = PromptCancellation::default();
        let configuration = conversation.configure(
            Some("flash"),
            Some("high"),
            ExecutionMode::Default,
            Some(&cancellation),
        );
        tokio::pin!(configuration);
        tokio::select! {
            _ = model_published.notified() => {},
            _ = &mut configuration => panic!("held model setter completed before release"),
        }
        cancellation.stop();
        assert!(futures_util::poll!(&mut configuration).is_pending());
        conversation
            .transport
            .request("fixture/release", Empty {})
            .await
            .unwrap();
        assert!(matches!(
            configuration.await.unwrap(),
            ConfigurationOutcome::ModelOnly
        ));
        assert_eq!(
            current_model_id(&conversation.state.catalog().await),
            Some("flash")
        );
        let requests = peer.requests();
        assert_eq!(
            requests
                .iter()
                .filter(|request| request.method == "session/set_config_option")
                .count(),
            1
        );
        assert!(
            requests
                .iter()
                .all(|request| request.method != "session/set_mode")
        );
        conversation.transport.shutdown().await.unwrap();
    }

    /// Open ordinary ACP conversation state through the deterministic native-wire fixture.
    async fn configuration_fixture(
        peer: &crate::support::InMemoryPeer,
        directory: &std::path::Path,
    ) -> AcpConversation {
        let command = [peer.program()];
        let workspace = directory.to_str().unwrap();
        let kind = ProviderKind::Antigravity;
        AcpConversation::open(
            AcpLaunch {
                connector: Some(&peer.connector()),
                process_owner: None,
                command: &command,
                environment: &Default::default(),
                workspace,
                profile: None,
            },
            Arc::new(AcpSessionState::new_native(kind, workspace.to_owned())),
            ConversationOptions {
                kind,
                workspace: workspace.to_owned(),
                session_id: None,
                control_endpoint: None,
                mcp_servers: Vec::new(),
                native_servers: Vec::new(),
                system_instructions: String::new(),
            },
            &Default::default(),
        )
        .await
        .unwrap()
    }

    #[derive(Clone, serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Configuration<'a> {
        config_options: [Selector<'a>; 2],
    }

    #[derive(Clone, serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Selector<'a> {
        id: &'static str,
        category: &'static str,
        r#type: &'static str,
        name: &'static str,
        current_value: &'a str,
        options: [Selection; 2],
    }

    #[derive(Clone, serde::Serialize)]
    struct Selection {
        value: &'static str,
        name: &'static str,
    }

    /// Supply the model and effort selectors advertised by the fixture peer.
    fn configuration_options<'a>(family: &'a str, effort: &'a str) -> Configuration<'a> {
        Configuration {
            config_options: [
                Selector {
                    id: "model",
                    category: "model",
                    r#type: "select",
                    name: "Model",
                    current_value: family,
                    options: [
                        Selection {
                            value: "neon",
                            name: "Neon",
                        },
                        Selection {
                            value: "flash",
                            name: "Flash",
                        },
                    ],
                },
                Selector {
                    id: "thought_level",
                    category: "thought_level",
                    r#type: "select",
                    name: "Thinking",
                    current_value: effort,
                    options: [
                        Selection {
                            value: "low",
                            name: "Low",
                        },
                        Selection {
                            value: "high",
                            name: "High",
                        },
                    ],
                },
            ],
        }
    }

    /// Reply to setup and legacy mode requests for the configuration fixture.
    fn configuration_fixture_reply(request: &Request) -> Vec<Message> {
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Session {
            session_id: &'static str,
            modes: Modes,
            #[serde(flatten)]
            configuration: Configuration<'static>,
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Modes {
            available_modes: [Mode; 1],
        }
        #[derive(serde::Serialize)]
        struct Mode {
            id: &'static str,
        }
        vec![match request.method.as_str() {
            "initialize" => reply(&request.id, crate::support::handshake("default")),
            "session/new" => reply(
                &request.id,
                Session {
                    session_id: "configuration-fixture",
                    modes: Modes {
                        available_modes: [Mode { id: "default" }],
                    },
                    configuration: configuration_options("neon", "high"),
                },
            ),
            "session/set_mode" => reply(&request.id, Empty {}),
            _ => panic!("unexpected fixture request: {request:?}"),
        }]
    }

    /// Keep generic RPC errors distinct from the reported failure to read the requested history.
    #[test]
    fn resume_explains_only_the_observed_history_read_failure() {
        let remote_error = |message: &str| AcpConnectionError::Remote {
            method: "session/resume".into(),
            failure: Some(crate::transport::AcpRemoteFailure::Protocol),
            source: Box::new(agent_client_protocol::Error::new(-32603, message)),
        };
        let error = resume_failure(
            remote_error("Failed to read session history-id; retry, or load it with session/load"),
            "history-id",
        );
        let OpenError::Provider(error) = error else {
            panic!("resume failure lost its provider classification");
        };
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderFailureKind::Initialization
        );
        assert_eq!(
            error.message(),
            Some(
                "Failed to read session history-id; retry, or load it with session/load\nAntigravity could not read the saved conversation."
            )
        );

        for message in [
            "Internal error",
            "Failed to read session other-id; retry, or load it with session/load",
        ] {
            let error = resume_failure(remote_error(message), "history-id");
            assert!(matches!(error, OpenError::Connection(_)));
        }
    }

    /// Bundled ACP keeps its opening model snapshot after configuration changes.
    /// Publish one row per model family and expose its reasoning choices separately.
    #[test]
    fn bundled_catalog_keeps_reasoning_scoped_to_each_family() {
        let mut catalog = family_catalog(
            &[
                "gemini-4-neon-high",
                "gemini-4-neon-xhigh",
                "gemini-4-neon-low",
                "gemini-3.8-flash-high",
                "gemini-3.8-flash-low",
                "orchestrator",
                "orchestrator-neon",
                "retired-high",
            ],
            &[
                "gemini-4-neon",
                "gemini-3.8-flash",
                "orchestrator",
                "orchestrator-neon",
                "new-family",
            ],
            &["low", "high", "xhigh"],
        );
        catalog.config_options[1].current_value = Some("high".into());

        let models = decode_model_catalog(&catalog, false);
        assert_eq!(
            models
                .iter()
                .map(|model| model.id.as_str())
                .collect::<Vec<_>>(),
            [
                "gemini-4-neon",
                "gemini-3.8-flash",
                "orchestrator",
                "orchestrator-neon",
                "new-family"
            ]
        );
        assert!(models[0].is_default);
        assert_eq!(models[0].reasoning, ["low", "high", "xhigh"]);
        assert_eq!(models[0].default_reasoning.as_deref(), Some("high"));
        assert_eq!(models[1].reasoning, ["low", "high"]);
        assert_eq!(models[1].default_reasoning, None);
        assert!(models[2].reasoning.is_empty());

        catalog.config_options[0].current_value = Some("orchestrator".into());
        catalog.config_options.pop();
        let models = decode_model_catalog(&catalog, false);
        assert_eq!(current_model_id(&catalog), Some("orchestrator"));
        let fixed = models
            .iter()
            .find(|model| model.id == "orchestrator")
            .unwrap();
        assert!(fixed.reasoning.is_empty());
        assert!(supports_effort(&catalog));
        let neon = models
            .iter()
            .find(|model| model.id == "gemini-4-neon")
            .unwrap();
        assert_eq!(neon.reasoning, ["low", "high", "xhigh"]);
    }
}
