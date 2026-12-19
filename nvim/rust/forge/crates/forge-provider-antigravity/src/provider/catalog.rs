use super::{AcpProvider, runtime_unavailable};
use crate::AcpKind;
use crate::session::AcpSessionState;
use agent_client_protocol::schema::v1 as acp;
use forge_provider_api::retained_operation::{Interruption, without_cleanup};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use std::sync::Arc;

impl AcpProvider {
    async fn list_models(
        &self,
        request: forge_provider_api::catalog::QueryContext,
        cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let binding = match request {
            forge_provider_api::catalog::QueryContext::Binding(binding) => binding,
            forge_provider_api::catalog::QueryContext::Workspace(workspace) => {
                return self.workspace_models(&workspace.workspace, &cleanup).await;
            }
        };
        let session = self.binding(&binding, ProviderOperation::ModelList)?;
        session
            .state
            .ensure_admission(ProviderOperation::ModelList)?;
        session.conversation.models().await
    }

    async fn list_skills(
        &self,
        request: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let binding = match request {
            forge_provider_api::catalog::QueryContext::Binding(binding) => binding,
            forge_provider_api::catalog::QueryContext::Workspace(_) => {
                return Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into());
            }
        };
        let session = self.binding(&binding, ProviderOperation::SkillList)?;
        session
            .state
            .ensure_admission(ProviderOperation::SkillList)?;
        let mut skills = session.selection.skills.clone();
        for skill in &mut skills {
            if let Some(enabled) = session.selection.skill_overrides.get(&skill.name) {
                skill.enabled = *enabled;
            }
        }
        Ok(skills)
    }

    /// Read the launch definitions for the exact binding without claiming live readiness.
    async fn list_mcp(
        &self,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        use forge_provider_api::catalog::{McpQuery, QueryContext};
        let mut definitions = match query.context() {
            QueryContext::Binding(binding) => {
                let session = self.binding(binding, ProviderOperation::McpList)?;
                session.state.ensure_admission(ProviderOperation::McpList)?;
                let mut definitions = session.native_servers.clone();
                definitions.extend(mcp_definitions(&session.selection));
                definitions
            }
            QueryContext::Workspace(workspace) => {
                crate::profile::mcp_catalog(&workspace.workspace)?
            }
        };
        if let McpQuery::Details { name, .. } = query {
            definitions.retain(|server| server.name == name);
        }
        Ok(definitions)
    }

    /// Read the model catalog for a workspace that has no live binding.
    ///
    /// ACP publishes models only in a session response. Discovery opens a disposable session
    /// without configuring MCP servers or supplying instructions, and collects its private profile.
    async fn workspace_models(
        &self,
        workspace: &str,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let runtime = self
            .runtime
            .resolve()
            .map_err(|error| runtime_unavailable(ProviderOperation::ModelList, error))?;
        let profile = cleanup.retain_profile(crate::profile::discovery(&self.runtime_root)?);
        let requirement = crate::conversation::runtime_requirement(self.kind, &runtime.command);
        let connection = crate::AcpConnection::launch_retained(
            crate::AcpLaunch {
                connector: self.connector.as_deref(),
                process_owner: None,
                command: &runtime.command,
                environment: &runtime.environment,
                workspace,
                profile: (self.kind == AcpKind::Antigravity).then_some(profile.path()),
            },
            Arc::new(AcpSessionState::new_binding(
                self.kind,
                self.admission.clone(),
                workspace.to_owned(),
            )),
            cleanup,
        )
        .await
        .map_err(|error| {
            crate::conversation::launch_failure(&requirement, ProviderOperation::ModelList, error)
        })?;
        let result = async {
            let initialized = crate::conversation::initialize(
                &connection,
                &requirement,
                ProviderOperation::ModelList,
            )
            .await?;
            let parameter = acp::NewSessionRequest::new(workspace);
            let session = connection
                .request_decoded("session/new", parameter)
                .await
                .map_err(|error| crate::error::acp(error, ProviderOperation::ModelList))?;
            let vision = initialized.agent_capabilities.prompt_capabilities.image;
            let session = session.map_err(|source| {
                ProviderError::failure(ProviderOperation::ModelList, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?;
            Ok(crate::conversation::decode_model_catalog(&session, vision))
        }
        .await;
        let collected = cleanup.shutdown().await;
        match (result, collected) {
            (Ok(models), Ok(())) => Ok(models),
            (Err(cause), Ok(())) => Err(cause),
            (Ok(_), Err(cleanup)) => Err(cleanup),
            (Err(cause), Err(cleanup)) => Err(ProviderError::PreparationCleanup {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            }),
        }
    }
}

/// Describe the resources sent on open without implying that the native agent connected.
fn mcp_definitions(
    selection: &forge_provider_api::session::ResourceOverrides,
) -> Vec<forge_provider_api::catalog::McpDefinition> {
    selection
        .mcp
        .iter()
        .map(|launch| forge_provider_api::catalog::McpDefinition {
            resource_id: None,
            scope: None,
            source_path: None,
            name: launch.name.clone(),
            transport: match &launch.transport {
                forge_provider_api::session::McpTransport::Stdio { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Stdio
                }
                forge_provider_api::session::McpTransport::Http { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Http
                }
                forge_provider_api::session::McpTransport::Sse { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Sse
                }
            },
            enabled: selection.mcp_overrides.get(&launch.name) != Some(&false),
            status: if selection.mcp_overrides.get(&launch.name) == Some(&false) {
                forge_provider_api::catalog::McpStatus::Disabled
            } else {
                forge_provider_api::catalog::McpStatus::Unavailable
            },
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        })
        .collect()
}

pub(super) async fn model_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: forge_provider_api::catalog::QueryContext,
) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
    let provider = adapter.clone();
    let payload = query.clone();
    // Workspace discovery owns a disposable native process; interruption must collect it.
    let cleanup = adapter.cleanup.scope();
    let interrupt_cleanup = cleanup.clone();
    adapter
        .operations
        .models
        .observe(
            context,
            ProviderOperation::ModelList,
            payload,
            async move { provider.list_models(query, cleanup).await },
            move |interruption| {
                interrupt_cleanup.close_admission();
                Interruption::new(
                    interruption.failure(
                        ProviderOperation::ModelList,
                        ProviderPhase::Observation,
                        FailureDisposition::Unchanged,
                    ),
                    async move { interrupt_cleanup.shutdown().await },
                )
            },
        )
        .await
}

pub(super) async fn skill_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: forge_provider_api::catalog::QueryContext,
) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
    let provider = adapter.clone();
    let payload = query.clone();
    adapter
        .operations
        .skills
        .observe(
            context,
            ProviderOperation::SkillList,
            payload,
            async move { provider.list_skills(query).await },
            without_cleanup(
                ProviderOperation::SkillList,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}

pub(super) async fn mcp_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: forge_provider_api::catalog::McpQuery,
) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
    let provider = adapter.clone();
    let payload = query.clone();
    adapter
        .operations
        .mcp
        .observe(
            context,
            ProviderOperation::McpList,
            payload,
            async move { provider.list_mcp(query).await },
            without_cleanup(
                ProviderOperation::McpList,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}
