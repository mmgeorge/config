use super::{AcpProvider, runtime_unavailable};
use crate::AcpKind;
use crate::session::AcpSessionState;
use agent_client_protocol::schema::v1 as acp;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
use forge_provider_api::catalog::{
    AgentDefinition, McpDefinition, McpQuery, McpStatus, McpTransportKind, QueryContext,
};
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

    /// Run only the bundled CLI's catalog subcommands. A custom ACP peer need not
    /// support them, and a binding must never fall back to the host's workspace.
    async fn catalog_output(
        &self,
        context: &OperationContext,
        query: &QueryContext,
        operation: ProviderOperation,
    ) -> Result<Option<String>, ProviderError> {
        let output = match query {
            QueryContext::Binding(binding) => {
                let session = self.binding(binding, operation)?;
                session.state.ensure_admission(operation)?;
                let Some(launch) = session.conversation.cli_launch() else {
                    return Ok(None);
                };
                let output = launch
                    .query(operation, context, session.state.admission_closed(), &session.cleanup)
                    .await?;
                session.state.ensure_admission(operation)?;
                output
            }
            QueryContext::Workspace(workspace) => {
                if self.connector.is_some() {
                    return Ok(None);
                }
                let runtime = self
                    .runtime
                    .resolve()
                    .map_err(|error| runtime_unavailable(operation, error))?;
                let launch = crate::AcpLaunch {
                    connector: None,
                    process_owner: None,
                    command: &runtime.command,
                    environment: &runtime.environment,
                    workspace: &workspace.workspace,
                    profile: None,
                };
                let Some(launch) = launch.cli_spec() else {
                    return Ok(None);
                };
                launch
                    .query(operation, context, std::future::pending(), &self.cleanup)
                    .await?
            }
        };
        output
            .map(|bytes| {
                String::from_utf8(bytes).map_err(|_| {
                    ProviderError::failure(operation, ProviderFailureKind::Protocol)
                })
            })
            .transpose()
    }

    /// The CLI reports configured servers only. Never infer readiness or tools
    /// from enabled status, or retain the command column, which can contain secrets.
    async fn list_mcp(
        &self,
        context: &OperationContext,
        query: McpQuery,
    ) -> Result<Vec<McpDefinition>, ProviderError> {
        let output = self.catalog_output(context, query.context(), ProviderOperation::McpList)
            .await?
            .ok_or(UnsupportedCapability(ProviderFeature::McpCatalog))?;
        let mut definitions = parse_servers(&output)?;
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

/// Read the columns preceding COMMAND/URL. Refuse unknown table layouts rather
/// than treating an error message as a list of servers.
fn parse_servers(output: &str) -> Result<Vec<McpDefinition>, ProviderError> {
    let malformed = || {
        ProviderError::failure(ProviderOperation::McpList, ProviderFailureKind::Protocol)
    };
    let mut lines = output.lines().map(str::trim).filter(|line| !line.is_empty());
    let Some(header) = lines.next() else {
        return Ok(Vec::new());
    };
    if header == "No MCP servers configured." && lines.next().is_none() {
        return Ok(Vec::new());
    }
    if !header
        .split_whitespace()
        .eq(["NAME", "TYPE", "STATUS", "COMMAND/URL"])
    {
        return Err(malformed());
    }
    let mut servers = Vec::new();
    for line in lines {
        let mut columns = line.split_whitespace();
        let name = columns.next().ok_or_else(malformed)?;
        let transport = match columns.next().ok_or_else(malformed)? {
            "stdio" => McpTransportKind::Stdio,
            "http" => McpTransportKind::Http,
            "sse" => McpTransportKind::Sse,
            _ => McpTransportKind::Unknown,
        };
        let enabled = match columns.next() {
            Some("enabled") => true,
            Some("disabled") => false,
            _ => return Err(malformed()),
        };
        servers.push(McpDefinition {
            resource_id: Some(format!("native:antigravity:{name}")),
            scope: None,
            source_path: None,
            name: name.to_owned(),
            transport,
            enabled,
            status: if enabled {
                McpStatus::Unavailable
            } else {
                McpStatus::Disabled
            },
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        });
    }
    Ok(servers)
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

pub(super) async fn agent_definition_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: QueryContext,
) -> Result<Option<Vec<AgentDefinition>>, ProviderError> {
    let provider = adapter.clone();
    let operation = ProviderOperation::Inspect;
    let worker = context.clone();
    adapter
        .operations
        .agents
        .observe(
            context,
            operation,
            query.clone(),
            async move {
                let output = provider.catalog_output(&worker, &query, operation).await?;
                Ok(output.map(|names| {
                    names
                        .lines()
                        .map(str::trim)
                        .filter(|name| !name.is_empty())
                        .map(|name| AgentDefinition {
                            name: name.to_owned(),
                            ..AgentDefinition::default()
                        })
                        .collect()
                }))
            },
            without_cleanup(
                operation,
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
    let worker = context.clone();
    let provider = adapter.clone();
    let payload = query.clone();
    adapter
        .operations
        .mcp
        .observe(
            context,
            ProviderOperation::McpList,
            payload,
            async move { provider.list_mcp(&worker, query).await },
            without_cleanup(
                ProviderOperation::McpList,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}

#[cfg(test)]
mod tests {
    use super::*;

    /// ACP peers cannot supply the CLI-only table. Keep launch columns and
    /// malformed lines out of both catalog metadata and user-facing errors.
    #[test]
    fn mcp_listing_separates_disabled_state_from_runtime_status() {
        let header = "NAME  TYPE  STATUS  COMMAND/URL";
        let servers = parse_servers(&format!(
            "{header}\r\ncanvas  stdio  enabled   paint --palette blue\r\nink  http  disabled  https://ink.invalid\r\n"
        )).unwrap();
        assert_eq!(servers.len(), 2);
        assert_eq!(servers[0].name, "canvas");
        assert_eq!(servers[0].status, McpStatus::Unavailable);
        assert_eq!(servers[1].transport, McpTransportKind::Http);
        assert_eq!(servers[1].status, McpStatus::Disabled);
        assert!(!servers[1].enabled);
        assert!(parse_servers("No MCP servers configured.").unwrap().is_empty());
        let error = parse_servers(&format!("{header}\nink http unknown private-path")).unwrap_err();
        assert!(!error.to_string().contains("private-path"));
    }
}
