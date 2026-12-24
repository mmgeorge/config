//! Discover models, agents, skills, instructions and MCP servers.

use super::CopilotProvider;
use crate::error::native_failure;
use forge_provider_api::catalog::{
    AgentDefinition, InstructionSource, McpDefinition, McpQuery, McpStatus, McpTransportKind,
    QueryContext,
};
use forge_provider_api::{OperationContext, ProviderError, ProviderErrorKind, ProviderOperation};
use std::path::PathBuf;

impl CopilotProvider {
    pub(super) async fn models(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        crate::operation::check()?;
        match context {
            QueryContext::Workspace(context) => {
                self.model_catalog
                    .get_or_load(async {
                        let client = self.runtime.client(&context.workspace).await?;
                        client.models().await
                    })
                    .await
            }
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::ModelList).await?;
                let client = state.thread.read().await.client();
                client.ensure_healthy()?;
                self.model_catalog.get_or_load(client.models()).await
            }
        }
    }

    /// Inspect discovered paths on the exact Copilot session.
    pub(super) async fn instruction_catalog(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        let operation = ProviderOperation::Inspect;
        context.check_admission(operation)?;
        let state = self.binding(binding, operation).await?;
        let workspace = PathBuf::from(&state.request.lock().await.workspace);
        let session = state.thread.read().await.clone();
        let rpc = session.sdk_session.rpc();
        let instructions = rpc.instructions();
        let sources = tokio::time::timeout(
            std::time::Duration::from_secs(30),
            crate::transport::request::typed(
                "session.instructions.getSources",
                instructions.get_sources(),
            ),
        )
        .await
        .map_err(|error| {
            native_failure(operation, ProviderErrorKind::Timeout).with_source(error)
        })?
        .map_err(|error| {
            crate::error::sdk_failure(operation, ProviderErrorKind::Transport, error)
        })?
        .sources;
        Ok(crate::workspace_config::catalog(&workspace, sources))
    }

    /// Workspace discovery reports configured agents. Only a session can report which built-ins
    /// are available under its tool and agent policies.
    pub(super) async fn agents(
        &self,
        context: QueryContext,
    ) -> Result<Option<Vec<AgentDefinition>>, ProviderError> {
        use copilot_sdk::rpc::AgentsDiscoverRequest;
        crate::operation::check()?;
        let mut bound = None;
        let result = match context {
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::Inspect).await?;
                let session = state.thread.read().await.clone();
                session.generation.ensure_healthy()?;
                let result = session.agent_list().await;
                bound = Some(session);
                result
            }
            QueryContext::Workspace(workspace) => {
                let client = self.runtime.client(&workspace.workspace).await?;
                crate::transport::request::typed(
                    "agents.discover",
                    client.inner.rpc().agents().discover(AgentsDiscoverRequest {
                        project_paths: Some(vec![workspace.workspace]),
                        ..Default::default()
                    }),
                )
                .await
                .map(|reply| reply.agents)
            }
        };
        let agents = match result {
            Ok(agents) => agents,
            Err(error) if error.rpc_code() == Some(-32601) => return Ok(None),
            Err(error) => {
                return Err(crate::error::sdk_failure(
                    ProviderOperation::Inspect,
                    ProviderErrorKind::Transport,
                    error,
                ));
            }
        };
        let mut roles = crate::agent_settings::definitions(agents);
        if let Some(session) = bound {
            session.agent_settings.lock().await.describe(&mut roles);
        }
        Ok(Some(roles))
    }

    pub(super) async fn skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        crate::operation::check()?;
        match context {
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::SkillList).await?;
                let session = state.thread.read().await.clone();
                session.skills().await
            }
            QueryContext::Workspace(workspace) => {
                self.runtime
                    .client(&workspace.workspace)
                    .await?
                    .discover_skills(workspace.workspace)
                    .await
            }
        }
    }

    pub(super) async fn mcp(
        &self,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        crate::operation::check()?;
        let state = match query.context() {
            QueryContext::Binding(binding) => {
                Some(self.binding(binding, ProviderOperation::McpList).await?)
            }
            QueryContext::Workspace(_) => None,
        };
        let Some(state) = state else {
            let workspace = self
                .query_workspace(query.context().clone(), ProviderOperation::McpList)
                .await?;
            return self
                .runtime
                .client(&workspace)
                .await?
                .discover_mcp(&workspace)
                .await;
        };
        let session = state.thread.read().await.clone();
        session.generation.ensure_healthy()?;
        let configured = crate::transport::request::typed(
            "session.mcp.listConfigured",
            session.sdk_session.rpc().mcp().list_configured(),
        )
        .await
        .map_err(|error| {
            crate::error::sdk_failure(
                ProviderOperation::McpList,
                ProviderErrorKind::Transport,
                error,
            )
        })?;
        let mut definitions = Vec::new();
        {
            let statuses = session.events.mcp.lock().expect("MCP status lock poisoned");
            for server in configured.servers {
                if matches!(&query, McpQuery::Details { name, .. } if name != &server.name) {
                    continue;
                }
                let (status, status_detail) = if !server.enabled {
                    (McpStatus::Disabled, None)
                } else if matches!(query, McpQuery::Configured(_)) {
                    (McpStatus::Unavailable, None)
                } else {
                    statuses.from_provider_status(
                        &server.name,
                        &server.live.status,
                        server.live.error.as_deref(),
                    )
                };
                definitions.push(McpDefinition {
                    resource_id: None,
                    scope: server.source.as_ref().and_then(crate::mcp::scope),
                    source_path: None,
                    transport: McpTransportKind::Unknown,
                    name: server.name,
                    enabled: server.enabled,
                    status,
                    status_detail,
                    token_count: None,
                    token_estimated: false,
                    tools: Vec::new(),
                    tool_error: None,
                });
            }
        }
        definitions.sort_by(|left, right| left.name.cmp(&right.name));
        if matches!(query, McpQuery::Details { .. })
            && let Some(row) = definitions.first_mut()
            && row.status == McpStatus::Connected
        {
            session.mcp_details(row).await;
        }
        Ok(definitions)
    }

    /// Resolve a read-only catalog context without creating a replacement binding.
    pub(super) async fn query_workspace(
        &self,
        context: QueryContext,
        operation: ProviderOperation,
    ) -> Result<String, ProviderError> {
        match context {
            QueryContext::Workspace(context) => Ok(context.workspace),
            QueryContext::Binding(binding) => Ok(self
                .binding(&binding, operation)
                .await?
                .request
                .lock()
                .await
                .workspace
                .clone()),
        }
    }
}
