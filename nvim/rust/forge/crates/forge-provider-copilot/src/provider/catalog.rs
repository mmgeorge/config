//! Discover models, skills, instructions and MCP servers.

use super::CopilotProvider;
use crate::error::native_failure;
use forge_provider_api::catalog::{InstructionSource, McpQuery, QueryContext};
use forge_provider_api::{OperationContext, ProviderError, ProviderFailureKind, ProviderOperation};
use std::path::PathBuf;

impl CopilotProvider {
    pub(super) async fn models(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        crate::operation::check()?;
        match context {
            QueryContext::Workspace(context) => {
                self.runtime
                    .client(&context.workspace)
                    .await?
                    .models()
                    .await
            }
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::ModelList).await?;
                let client = state.session.read().await.client();
                client.ensure_healthy()?;
                client.models().await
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
        let session = state.session.read().await.clone();
        let rpc = session.inner.rpc();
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
            native_failure(operation, ProviderFailureKind::Timeout).with_source(error)
        })?
        .map_err(|error| {
            crate::error::sdk_failure(operation, ProviderFailureKind::Transport, error)
        })?
        .sources;
        Ok(crate::workspace_config::catalog(&workspace, sources))
    }

    pub(super) async fn skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        crate::operation::check()?;
        match context {
            QueryContext::Binding(binding) => {
                let state = self.binding(&binding, ProviderOperation::SkillList).await?;
                let session = state.session.read().await.clone();
                session.skills().await
            }
            QueryContext::Workspace(_) => {
                Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into())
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
        let mut definitions = Vec::new();
        let resources = state.request.lock().await.configuration.resources.clone();
        for launch in resources.mcp {
            let transport = match launch.transport {
                forge_provider_api::McpTransport::Stdio { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Stdio
                }
                forge_provider_api::McpTransport::Http { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Http
                }
                forge_provider_api::McpTransport::Sse { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Sse
                }
            };
            if matches!(&query, McpQuery::Details { name, .. } if name != &launch.name) {
                continue;
            }
            definitions.push(forge_provider_api::catalog::McpDefinition {
                resource_id: None,
                scope: None,
                source_path: None,
                name: launch.name,
                transport,
                enabled: true,
                status: forge_provider_api::catalog::McpStatus::Loading,
                status_detail: None,
                token_count: None,
                token_estimated: false,
                tools: Vec::new(),
                tool_error: None,
            });
        }
        if matches!(query, McpQuery::Configured(_)) {
            return Ok(definitions);
        }
        let session = state.session.read().await.clone();
        session.generation.ensure_healthy()?;
        {
            let statuses = session.events.mcp.lock().expect("MCP status lock poisoned");
            for row in &mut definitions {
                (row.status, row.status_detail) = statuses.get(&row.name);
            }
        }
        if matches!(query, McpQuery::Details { .. })
            && let Some(row) = definitions.first_mut()
            && row.status == forge_provider_api::catalog::McpStatus::Connected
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
