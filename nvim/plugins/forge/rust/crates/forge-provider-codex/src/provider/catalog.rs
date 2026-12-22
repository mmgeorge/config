//! Cache read-only discovery connections and query models, skills, and MCP servers.

use super::CodexProvider;
use super::open::initialize_connection;
use super::session::CodexBinding;
use crate::error::{connection_failure, failure};
use crate::transport::requests;
use crate::transport::rpc::NativeRpc;
use forge_provider_api::catalog::{AgentDefinition, McpQuery, QueryContext, ResourceScope};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderModel};
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Codex exposes no resolved role catalog. Files identify editable definitions
/// but cannot establish which roles the current thread loaded.
pub(crate) fn agent_files(workspace: &str) -> std::io::Result<Vec<(AgentDefinition, ResourceScope)>> {
    let sources = (crate::REGISTRATION.native_sources)(std::path::Path::new(workspace), None);
    discover_roles(&sources)
}

fn discover_roles(
    sources: &forge_provider_api::discovery::NativeSources,
) -> std::io::Result<Vec<(AgentDefinition, ResourceScope)>> {
    #[derive(serde::Deserialize)]
    struct Role {
        name: String,
        description: Option<String>,
        model: Option<String>,
        developer_instructions: String,
        model_reasoning_effort: Option<String>,
    }

    let mut roles = std::collections::BTreeMap::<String, (AgentDefinition, ResourceScope)>::new();
    let mut duplicate = std::collections::BTreeSet::new();
    for (path, scope) in sources.agent_definition_list()? {
        let document = match std::fs::read_to_string(&path) {
            Ok(document) => document,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
            Err(error) => return Err(error),
        };
        let Ok(role) = toml::from_str::<Role>(&document) else {
            continue;
        };
        let name = role.name.trim();
        if name.is_empty() || role.developer_instructions.trim().is_empty() {
            continue;
        }
        if roles.contains_key(name) {
            duplicate.insert(name.to_owned());
        }
        // First definition in a directory wins. Deeper workspace layers take precedence.
        if roles.get(name).is_some_and(|(existing, _)| {
            existing.path.as_deref().and_then(std::path::Path::parent) == path.parent()
        }) {
            continue;
        }
        let editable = path.is_absolute()
            && crate::resources::role_document(&path, name, &document).is_ok();
        let definition = AgentDefinition {
            controls: forge_provider_api::catalog::AgentControls {
                model_ids: None,
                enablement: false,
                model: editable,
                effort: editable,
            },
            name: name.to_owned(),
            description: role.description,
            model: role.model,
            path: Some(path),
            enabled: None,
            effort: role.model_reasoning_effort,
            ..Default::default()
        };
        roles.insert(name.to_owned(), (definition, scope));
    }
    for name in duplicate {
        if let Some((role, _)) = roles.get_mut(&name) {
            role.controls = Default::default();
        }
    }
    Ok(roles.into_values().collect())
}

impl CodexProvider {
    /// Initialize catalog discovery independently of any conversation or prompt.
    pub(super) async fn catalog_connection(&self) -> Result<Arc<NativeRpc>, ProviderError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let mut catalog = self.catalog.lock().await;
        crate::operation::check()?;
        if let Some(CatalogConnection::Ready(rpc)) = catalog.as_ref()
            && !rpc.is_connected().await
        {
            *catalog = None;
        }
        if catalog.is_none() {
            let runtime = self.runtime.clone();
            let discovery = self.discovery.clone();
            let closed = self.closed.clone();
            let command = self.command.clone();
            let native = crate::operation::current();
            *catalog = Some(CatalogConnection::Starting(tokio::spawn(async move {
                let connect = async move {
                    let connection = runtime
                        .connect()
                        .await
                        .map_err(|error| connection_failure(ProviderOperation::Inspect, error))?;
                    let rpc = Arc::new(NativeRpc::control(connection));
                    {
                        let mut discovery = discovery.lock().await;
                        if closed.load(Ordering::Acquire) {
                            return Err(failure(
                                ProviderOperation::Inspect,
                                ProviderFailureKind::BindingClosed,
                            ));
                        }
                        discovery.push(rpc.clone());
                    }
                    let initialized =
                        initialize_connection(&rpc, &command, ProviderOperation::Inspect).await;
                    if let Err(primary) = initialized {
                        return Err(match rpc.close().await {
                            Ok(()) => primary,
                            Err(secondary) => ProviderError::Combined {
                                primary: Box::new(primary),
                                secondary: vec![secondary],
                            },
                        });
                    }
                    Ok(rpc)
                };
                match native {
                    Some(native) => crate::operation::scope(native, connect).await,
                    None => connect.await,
                }
            })));
        }
        let result = match catalog.as_mut().expect("catalog initialization installed") {
            CatalogConnection::Ready(rpc) => return Ok(rpc.clone()),
            CatalogConnection::Starting(task) => task.await.unwrap_or_else(|_| {
                Err(failure(
                    ProviderOperation::Inspect,
                    ProviderFailureKind::Runtime,
                ))
            }),
        };
        match result {
            Ok(rpc) => {
                *catalog = Some(CatalogConnection::Ready(rpc.clone()));
                Ok(rpc)
            }
            Err(error) => {
                *catalog = None;
                Err(error)
            }
        }
    }

    /// Read model catalog state without configuring or opening a binding.
    pub(super) async fn read_models(
        &self,
        context: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let models = match context {
            QueryContext::Workspace(_) => {
                self.runtime
                    .models
                    .get_or_read(|| async {
                        self.catalog_connection()
                            .await?
                            .read_models(ProviderOperation::ModelList)
                            .await
                    })
                    .await?
            }
            context @ QueryContext::Binding(_) => {
                let (rpc, _, _) = self.query_connection(context).await?;
                rpc.models(ProviderOperation::ModelList).await?
            }
        };
        Ok(models
            .into_iter()
            .map(|entry| entry.model)
            .collect())
    }

    /// Read native skill definitions while preserving the existing reader and resource choices.
    pub(super) async fn read_skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let (rpc, workspace, session) = self.query_connection(context).await?;
        if session.as_ref().is_some_and(|session| session.isolated) {
            return Ok(Vec::new());
        }
        let catalog = rpc
            .request_typed(
                "skills/list",
                requests::ListSkills {
                    cwds: [&workspace],
                    force_reload: true,
                },
                ProviderOperation::SkillList,
            )
            .await?;
        // skills/list reports workspace state. A thread preference cannot confirm
        // that the provider accepted or enabled a skill.
        Ok(crate::catalog::parse_skill_catalog(catalog))
    }

    /// Read configured definitions or observe readiness without applying resource configuration.
    pub(super) async fn read_mcp(
        &self,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let (rpc, workspace, session) = self.query_connection(query.context().clone()).await?;
        let Some(session) = session else {
            if matches!(query, McpQuery::Details { .. }) {
                return Err(failure(
                    ProviderOperation::McpList,
                    ProviderFailureKind::SessionMissing,
                ));
            }
            let config = rpc
                .request_typed(
                    "config/read",
                    requests::ReadConfig {
                        cwd: &workspace,
                        include_layers: Some(false),
                    },
                    ProviderOperation::McpList,
                )
                .await?;
            return Ok(crate::catalog::parse_mcp_catalog(Vec::new(), &config));
        };
        if session.isolated {
            return Ok(Vec::new());
        }
        let thread = session.history_id();
        let name = match query {
            McpQuery::Configured(_) => {
                return Ok(session.resources.lock().await.normalize_mcp(Vec::new()));
            }
            McpQuery::Observed(_) => {
                let statuses = rpc.mcp_status(thread.as_str()).await;
                return Ok(session.resources.lock().await.status_rows(&statuses));
            }
            McpQuery::Details { name, .. } => name,
        };
        let native_name = session.resources.lock().await.mcp_name(&name).to_owned();
        let before = rpc.mcp_status(thread.as_str()).await;
        let mut rows = Vec::new();
        let mut cursor = None::<String>;
        let mut seen = std::collections::HashSet::new();
        loop {
            let params = requests::ServerStatus {
                detail: "toolsAndAuthOnly",
                cursor: cursor.as_deref(),
                server_name: &native_name,
                thread_id: thread.as_str(),
            };
            let page: crate::catalog::ServerPage = rpc
                .request_typed("mcpServerStatus/list", params, ProviderOperation::McpList)
                .await?;
            rows.extend(page.data);
            let Some(next) = page.next_cursor else {
                break;
            };
            if !seen.insert(next.to_owned()) {
                return Err(failure(
                    ProviderOperation::McpList,
                    ProviderFailureKind::Protocol,
                ));
            }
            cursor = Some(next);
        }
        let acknowledged = rows.iter().any(|row| row.acknowledges(&native_name));
        let mut definitions = session.resources.lock().await.normalize_mcp(rows);
        definitions.retain(|row| row.name == name);
        if acknowledged && let Some(row) = definitions.first() {
            rpc.reconcile_mcp(thread.as_str(), &before, native_name, row)
                .await;
        }
        Ok(definitions)
    }

    /// Select a read-only native connection without opening a live history binding.
    async fn query_connection(
        &self,
        context: QueryContext,
    ) -> Result<(Arc<NativeRpc>, String, Option<Arc<CodexBinding>>), ProviderError> {
        match context {
            QueryContext::Workspace(context) => {
                Ok((self.catalog_connection().await?, context.workspace, None))
            }
            QueryContext::Binding(id) => {
                let session = self.binding(&id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::SessionMissing,
                    ));
                }
                let rpc = session.rpc.lock().await.shared();
                Ok((rpc, session.workspace.clone(), Some(session)))
            }
        }
    }
}

pub(super) enum CatalogConnection {
    Starting(tokio::task::JoinHandle<Result<Arc<NativeRpc>, ProviderError>>),
    Ready(Arc<NativeRpc>),
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::catalog::ServerConfig;
    use forge_provider_api::discovery::{AgentFormat, NativeSources};

    #[test]
    fn user_role_without_config_file_can_be_selected_until_shadowed() {
        let root = tempfile::tempdir().unwrap();
        let user = root.path().join("user/agents");
        let project = root.path().join("project/agents");
        let sources = NativeSources {
            agent_format: Some(AgentFormat::Toml),
            agents: vec![(user.clone(), ResourceScope::Global), (project.clone(), ResourceScope::Workspace)],
            ..Default::default()
        };
        let role = "name = 'baker'\ndescription = 'Test recipes'\ndeveloper_instructions = 'Use rye.'";
        std::fs::create_dir_all(&user).unwrap();
        std::fs::write(user.join("rye.toml"), role).unwrap();
        let (definition, scope) = discover_roles(&sources).unwrap().pop().unwrap();
        assert!(definition.controls.model && definition.controls.effort);
        assert!(ServerConfig::default().accepts_role(&definition, scope));
        let conflict: ServerConfig = serde_json::from_value(serde_json::json!({
            "config": { "agents": { "baker": { "config_file": root.path().join("elsewhere.toml") } } }
        })).unwrap();
        assert!(!conflict.accepts_role(&definition, scope));

        std::fs::create_dir_all(&project).unwrap();
        let local = project.join("sourdough.toml");
        std::fs::write(&local, role).unwrap();
        let (shadow, scope) = discover_roles(&sources).unwrap().pop().unwrap();
        assert_eq!(shadow.path, Some(local));
        assert!(!shadow.controls.model && !shadow.controls.effort);
        assert!(!ServerConfig::default().accepts_role(&shadow, scope));
    }
}
