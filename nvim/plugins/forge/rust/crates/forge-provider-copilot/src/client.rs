//! Own one SDK client generation and operations available without a live thread.

use crate::catalog::skill_definition;
use crate::error::transport_failure;
use crate::failure::{Context, Result};
use crate::fork_cut::{ForkCut, resolve_fork_cut};
use copilot_sdk::SessionId;
use copilot_sdk::rpc::*;
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpTransportKind, SkillDefinition};
use forge_provider_api::{
    CheckpointId, ProviderError, ProviderErrorKind, ProviderModel, ProviderOperation,
};
use forge_provider_runtime::running_operation;

/// Share transport health across all native resources from one SDK client.
#[derive(Clone)]
pub(crate) struct CopilotClient {
    pub(crate) inner: copilot_sdk::Client,
    pub(crate) generation: super::client_generation::ClientGeneration,
}

impl CopilotClient {
    /// Bind a native transport to its single shared health generation.
    pub(super) fn new(
        inner: copilot_sdk::Client,
        spill_directory: Option<super::file_change::SpillDirectory>,
    ) -> Self {
        Self {
            generation: super::client_generation::ClientGeneration::new(
                inner.clone(),
                spill_directory,
            ),
            inner,
        }
    }

    /// Force the SDK transport and its owned process to stop.
    pub(crate) fn force_stop(&self) {
        self.inner.force_stop();
    }

    /// Collect the SDK runtime before marking its shared generation unavailable.
    pub(crate) async fn stop(&self) -> Result<(), copilot_sdk::StopErrors> {
        self.inner.stop().await?;
        self.generation.mark_stopped();
        Ok(())
    }

    /// Reject session reuse after any reader has lost this shared transport.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        self.generation.ensure_healthy()
    }

    pub(crate) async fn models(&self) -> Result<Vec<ProviderModel>, ProviderError> {
        let result: Result<Vec<ProviderModel>> = async {
            let models = crate::transport::request::typed("models.list", self.inner.list_models())
                .await
                .context("list Copilot models")?;
            let mut models: Vec<_> = models
                .into_iter()
                .map(super::catalog::model_descriptor)
                .collect();
            super::catalog::order_models(&mut models);
            Ok(models)
        }
        .await;
        result.map_err(|error| {
            super::error::contextual_failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Transport,
                error,
            )
        })
    }

    /// Workspace discovery has no session-specific overrides or selected skill roots.
    pub(crate) async fn discover_skills(
        &self,
        workspace: String,
    ) -> Result<Vec<SkillDefinition>, ProviderError> {
        let reply = crate::transport::request::typed(
            "skills.discover",
            self.inner.rpc().skills().discover(SkillsDiscoverRequest {
                project_paths: Some(vec![workspace]),
                ..Default::default()
            }),
        )
        .await
        .map_err(|error| {
            if error.rpc_code() == Some(-32601) {
                forge_provider_api::capability::UnsupportedCapabilityError(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into()
            } else {
                crate::error::sdk_failure(
                    ProviderOperation::SkillList,
                    ProviderErrorKind::Transport,
                    error,
                )
            }
        })?;
        Ok(reply
            .skills
            .into_iter()
            .map(|skill| {
                skill_definition(Skill {
                    name: skill.name,
                    description: skill.description,
                    enabled: skill.enabled,
                    user_invocable: skill.user_invocable,
                    path: skill.path,
                    source: skill.source,
                    argument_hint: skill.argument_hint,
                    ..Default::default()
                })
            })
            .collect())
    }

    pub(crate) async fn discover_mcp(
        &self,
        workspace: &str,
    ) -> Result<Vec<McpDefinition>, ProviderError> {
        let result: Result<Vec<McpDefinition>> = async {
            let discovery = crate::transport::request::typed(
                "mcp.discover",
                self.inner.rpc().mcp().discover(McpDiscoverRequest {
                    include_effective_source: Some(true),
                    working_directory: Some(workspace.to_owned()),
                }),
            )
            .await
            .context("discover configured Copilot MCP servers")?;
            let mut servers = discovery
                .servers
                .into_iter()
                .map(|server| McpDefinition {
                    scope: super::mcp::scope(&server.source),
                    source_path: None,
                    resource_id: None,
                    name: server.name,
                    enabled: server.enabled,
                    transport: match server.r#type {
                        Some(DiscoveredMcpServerType::Stdio) => McpTransportKind::Stdio,
                        Some(DiscoveredMcpServerType::Http) => McpTransportKind::Http,
                        Some(DiscoveredMcpServerType::Sse) => McpTransportKind::Sse,
                        _ => McpTransportKind::Unknown,
                    },
                    status: if server.enabled {
                        McpStatus::Loading
                    } else {
                        McpStatus::Disabled
                    },
                    status_detail: None,
                    token_count: None,
                    token_estimated: false,
                    tools: Vec::new(),
                    tool_error: None,
                })
                .collect::<Vec<_>>();
            servers.sort_by(|left, right| left.name.cmp(&right.name));
            Ok(servers)
        }
        .await;
        result.map_err(|error| {
            crate::error::contextual_failure(
                ProviderOperation::McpList,
                ProviderErrorKind::Transport,
                error,
            )
        })
    }
    pub(crate) async fn fork(
        &self,
        session_id: String,
        checkpoint: Option<String>,
    ) -> Result<String, ProviderError> {
        let result: Result<String> = async {
            running_operation::start_mutation_for(
                forge_provider_api::ProviderOperation::ThreadFork,
            )?;
            Ok(crate::transport::request::typed(
                "sessions.fork",
                self.inner.rpc().sessions().fork(SessionsForkRequest {
                    name: None,
                    session_id: SessionId::new(session_id),
                    to_event_id: checkpoint,
                }),
            )
            .await
            .context("fork Copilot session")?
            .session_id
            .to_string())
        }
        .await;
        result.map_err(|error| {
            error.into_provider().unwrap_or_else(|error| {
                super::error::contextual_failure(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::Transport,
                    error,
                )
            })
        })
    }

    /// Find the fork cut in a persisted snapshot of the exact native thread.
    pub(super) async fn persisted_fork_cut(
        &self,
        session_id: &str,
        checkpoint: &CheckpointId,
    ) -> Result<Option<ForkCut>, ProviderError> {
        resolve_fork_cut(
            checkpoint,
            ProviderOperation::ThreadFork,
            |cursor| async move {
                crate::transport::request::typed(
                    "sessions.readPersistedEvents",
                    self.inner.rpc().sessions().read_persisted_events(
                        SessionsReadPersistedEventsRequest {
                            session_id: SessionId::new(session_id),
                            cursor,
                            direction: Some(EventsReadDirection::Forward),
                            max: Some(100),
                        },
                    ),
                )
                .await
                .map_err(|error| transport_failure(ProviderOperation::ThreadFork, error))
            },
        )
        .await
    }
}
