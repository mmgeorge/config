//! Cache read-only discovery connections and query models, skills, and MCP servers.

use super::CodexProvider;
use super::open::initialize_connection;
use super::session::CodexBinding;
use crate::error::{connection_failure, failure};
use crate::transport::requests;
use crate::transport::rpc::NativeRpc;
use forge_provider_api::{ProviderError, ProviderModel};
use forge_provider_api::catalog::{McpQuery, QueryContext};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use std::sync::Arc;
use std::sync::atomic::Ordering;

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
        if catalog.is_none() {
            let runtime = self.runtime.clone();
            let discovery = self.discovery.clone();
            let command = self.command.clone();
            let native = crate::operation::current();
            *catalog = Some(CatalogConnection::Starting(tokio::spawn(
                async move {
                    let connect = async move {
                        let connection = runtime.connect().await.map_err(|error| {
                            connection_failure(ProviderOperation::Inspect, error)
                        })?;
                        let rpc = Arc::new(NativeRpc::new(connection));
                        discovery.lock().await.push(rpc.clone());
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
                }
            )));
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
        let connection = self.query_connection(context).await;
        let (rpc, _, _) = connection?;
        let catalog = rpc.models(ProviderOperation::ModelList).await;
        catalog
    }

    /// Read native skill definitions while preserving the existing reader and resource choices.
    pub(super) async fn read_skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let (rpc, workspace, _) = self.query_connection(context).await?;
        let catalog = rpc
            .request_typed(
                "skills/list",
                requests::ListSkills {
                    cwd: &workspace,
                    force_reload: false,
                },
                ProviderOperation::SkillList,
            )
            .await?;
        Ok(crate::catalog::parse_skill_catalog(catalog))
    }

    /// Read configured definitions or observe readiness without applying resource configuration.
    pub(super) async fn read_mcp(
        &self,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let (rpc, workspace, session) = self.query_connection(query.context().clone()).await?;
        if matches!(query, McpQuery::Observed(_))
            && let Some(session) = &session
        {
            let statuses = rpc.mcp_status(session.history_id().as_str()).await;
            return Ok(session.resources.lock().await.status_rows(&statuses));
        }
        let details = if let McpQuery::Details { name, .. } = &query {
            let Some(session) = &session else {
                return Err(failure(
                    ProviderOperation::McpList,
                    ProviderFailureKind::SessionMissing,
                ));
            };
            Some(
                session
                    .resources
                    .lock()
                    .await
                    .mcp_name(name)
                    .ok_or_else(|| {
                        failure(ProviderOperation::McpList, ProviderFailureKind::Rejected)
                    })?,
            )
        } else {
            None
        };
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
        let mut rows = Vec::new();
        let mut reconcile = None;
        if let (Some(native_name), Some(session)) = (details, &session) {
            let thread = session.history_id();
            let before = rpc.mcp_status(thread.as_str()).await;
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
            if rows.iter().any(|row| row.acknowledges(&native_name)) {
                reconcile = Some((thread, before, native_name));
            }
        }
        let parsed = crate::catalog::parse_mcp_catalog(rows, config);
        if let Some((thread, before, name)) = reconcile
            && let Some(row) = parsed.iter().find(|row| row.name == name)
        {
            rpc.reconcile_mcp(thread.as_str(), &before, row).await;
        }
        match session {
            Some(session) => {
                let mut rows = session.resources.lock().await.normalize_mcp(parsed);
                if let McpQuery::Details { name, .. } = query {
                    rows.retain(|row| row.name == name);
                }
                Ok(rows)
            }
            None => Ok(parsed),
        }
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
