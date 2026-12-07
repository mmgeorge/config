use super::SessionController;
use crate::broker::{Clock, SystemClock};
use crate::provider::{Provider, ProviderCatalogRequest, mcp};
use crate::session::{ContextRead, ContextUsage, SessionStore};
use crate::settings::SessionResources;
use crate::storage::HistoryReader;
use anyhow::{Context, Result, ensure};
use forge_protocol::message::{Request, Response};
use forge_protocol::outbound::MessageSender;
use forge_provider_api::BindingId;
use forge_provider_api::catalog::{McpDefinition, McpQuery, McpStatus, QueryContext};
use forge_provider_api::context::ContextBreakdown;
use serde::{Deserialize, Serialize};
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Select the initial panel or a single server expansion in that panel.
#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum ContextRequest {
    /// Collect a usage snapshot and the initial resource rows.
    Snapshot,
    /// Read the catalog details for an applied MCP server in the sampled binding.
    McpServer {
        /// Catalog target returned with the initial context snapshot.
        target: ContextCatalogTarget,
        /// Server name from an expandable row of the snapshot.
        name: String,
    },
}

/// Identify the applied catalog belonging to a context snapshot.
#[derive(Deserialize, Serialize)]
pub(super) struct ContextCatalogTarget {
    /// Provider binding that owns the catalog.
    binding: BindingId,
    /// Session controller's existing MCP resource revision.
    resource_revision: u64,
}

/// Evidence delivered to the editor for one explicit session.
#[derive(Serialize)]
pub(super) struct ContextSnapshot {
    /// Session whose window and visible transcript were sampled.
    session_id: String,
    /// Catalog the editor may inspect for lazy tool discovery.
    catalog: Option<ContextCatalogTarget>,
    /// Provider snapshot when current structured accounting is available.
    breakdown: Option<ContextBreakdown>,
    /// Last committed window measurement used when a breakdown is unavailable.
    last_usage: Option<ContextUsage>,
    /// UTC time at which the host collected the report.
    inspected_at_ms: i64,
    /// User-facing explanation for partial or unavailable provider data.
    notices: Vec<String>,
    /// Newest visible read of each instruction file or skill body.
    reads: Vec<ContextRead>,
    /// Selected resources and any currently reported availability metadata.
    resources: Vec<ContextResource>,
}

/// A resource the current conversation can be offered.
#[derive(Serialize)]
struct ContextResource {
    /// Resource family used to group rows and distinguish inclusion evidence.
    kind: ContextResourceKind,
    /// Name recorded in the current applied provider catalog.
    label: String,
    /// Source file for editor navigation when known.
    path: Option<String>,
    /// Whether Forge selected the resource or the provider confirmed availability.
    presence: ContextResourcePresence,
    /// Known provider readiness when it observes connection state.
    status: Option<forge_provider_api::catalog::McpStatus>,
    /// Whether the provider exposes tool catalog details for this connected server.
    can_list_tools: bool,
}

/// Tags an available resource without inferring that it occupies context.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ContextResourceKind {
    /// Skill selected or reported available on the current binding.
    Skill,
    /// MCP server selected for the current binding.
    McpServer,
}

/// State exactly what is known about a catalog resource.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ContextResourcePresence {
    /// Forge applied the resource selection to the session.
    Selected,
    /// The bound provider advertised the resource.
    Available,
}

/// Availability evidence loaded for one expanded MCP server.
#[derive(Serialize)]
pub(super) struct ContextMcpServer {
    /// Exact server name captured for the expansion.
    name: String,
    /// Tool names reported by the live server catalog.
    tools: Vec<String>,
    /// An approximate schema catalog size when the adapter supplies one.
    estimated_schema_tokens: Option<u64>,
    /// Server detail failure reported by the provider, when present.
    notice: Option<String>,
}

/// Dispatch the read and send its typed response outside prompt admission.
pub(super) async fn respond(
    controller: &SessionController,
    request: Request,
    message_sink: &MessageSender,
) -> anyhow::Result<()> {
    let response = match serde_json::from_value(request.params)? {
        ContextRequest::Snapshot => Response::success(request.id, inspect(controller).await?)?,
        ContextRequest::McpServer { target, name } => Response::success(
            request.id,
            inspect_mcp_server(controller, target, name).await?,
        )?,
    };
    message_sink.send_response(response).await?;
    Ok(())
}

/// Read the current binding's accounting and retained transcript evidence.
pub(super) async fn inspect(controller: &SessionController) -> anyhow::Result<ContextSnapshot> {
    let provider = controller.provider_handle();
    let request = controller.catalog_request.read().await.clone();
    let session_id = request.harness_session_id.clone();
    let root = controller.data_root.clone();
    let (last_usage, reads) = tokio::task::spawn_blocking(move || {
        let store = HistoryReader::current(&root)?;
        store.read_snapshot(|| {
            let session = store
                .load_session(&session_id)?
                .context("Harness session is missing")?;
            Ok((session.context_usage, store.context_reads(&session_id)?))
        })
    })
    .await??;

    let mut snapshot = ContextSnapshot {
        session_id: request.harness_session_id.clone(),
        catalog: None,
        breakdown: None,
        last_usage,
        inspected_at_ms: SystemClock.now_ms(),
        notices: Vec::new(),
        reads,
        resources: Vec::new(),
    };

    // Sample the applied selection before issuing any native reads.
    let revision = controller.mcp_revision.load(Ordering::Acquire);
    let (binding, applied) = match provider.context_target(&request).await {
        Ok(Some(target)) => target,
        Ok(None) => {
            if let Some(error) = controller
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .as_ref()
            {
                snapshot.notices.push(error.clone());
            }
            return Ok(snapshot);
        }
        Err(error) => {
            snapshot.notices.push(error.to_string());
            return Ok(snapshot);
        }
    };
    let catalog = ContextCatalogTarget {
        binding,
        resource_revision: revision,
    };

    // Collect accounting and catalog metadata independently so failures preserve other evidence.
    let ((breakdown, inspected_at_ms), (resources, notices)) = tokio::join!(
        async {
            let breakdown = provider.context_breakdown(&request, &catalog.binding).await;
            (breakdown, SystemClock.now_ms())
        },
        collect_resources(&provider, &catalog.binding, applied.as_deref()),
    );
    if let Err(error) = verify_current_target(controller, &provider, &request, &catalog).await {
        snapshot.notices.push(error.to_string());
        return Ok(snapshot);
    }
    snapshot.inspected_at_ms = inspected_at_ms;
    snapshot.resources = resources;
    snapshot.notices = notices;
    snapshot.catalog = Some(catalog);
    match breakdown {
        Ok(breakdown) => snapshot.breakdown = breakdown,
        Err(error) => snapshot.notices.push(error.to_string()),
    }
    Ok(snapshot)
}

/// Inspect one server's catalog against the binding that supplied the panel.
pub(super) async fn inspect_mcp_server(
    controller: &SessionController,
    catalog: ContextCatalogTarget,
    name: String,
) -> anyhow::Result<ContextMcpServer> {
    let provider = controller.provider_handle();
    let request = controller.catalog_request.read().await.clone();
    verify_current_target(controller, &provider, &request, &catalog).await?;
    let (binding, applied) = provider
        .context_target(&request)
        .await?
        .filter(|(binding, _)| binding == &catalog.binding)
        .context("Provider changed while inspecting context")?;
    let integration = &provider.descriptor().capability.integration;
    ensure!(
        integration.mcp_tool_catalog,
        "Provider does not report MCP tools"
    );

    let query = QueryContext::Binding(binding);
    let configured = configured_mcp(&provider, &query, applied.as_deref()).await?;
    let selected = configured
        .into_iter()
        .find(|server| server.name == name && server.enabled)
        .context("MCP server is not selected for the sampled binding")?;
    verify_current_target(controller, &provider, &request, &catalog).await?;
    let result = mcp::snapshot(&provider, query, Some(vec![selected]), Some(name.clone())).await;
    verify_current_target(controller, &provider, &request, &catalog).await?;
    let server = result?
        .into_iter()
        .next()
        .context("MCP server catalog is unavailable")?;
    Ok(ContextMcpServer {
        name,
        tools: server.tools.into_iter().map(|tool| tool.name).collect(),
        estimated_schema_tokens: server.token_count.filter(|_| server.token_estimated),
        notice: server.tool_error.map(|error| error.to_string()),
    })
}

async fn verify_current_target(
    controller: &SessionController,
    provider: &Arc<Provider>,
    request: &ProviderCatalogRequest,
    catalog: &ContextCatalogTarget,
) -> Result<()> {
    ensure!(
        provider.query_context(request).await? == QueryContext::Binding(catalog.binding.clone())
            && Arc::ptr_eq(provider, &controller.provider_handle())
            && catalog.resource_revision == controller.mcp_revision.load(Ordering::Acquire),
        "Provider or MCP selection changed while inspecting context"
    );
    Ok(())
}

async fn collect_resources(
    provider: &Provider,
    binding: &BindingId,
    applied: Option<&SessionResources>,
) -> (Vec<ContextResource>, Vec<String>) {
    let descriptor = provider.descriptor();
    let query = QueryContext::Binding(binding.clone());
    let (skills, servers) = tokio::join!(
        async {
            if descriptor.capability.catalog.skill && descriptor.kind.as_str() != "antigravity" {
                provider.skill_list(query.clone()).await
            } else {
                Ok(Vec::new())
            }
        },
        async {
            if applied.is_some() || descriptor.capability.catalog.mcp {
                configured_mcp(provider, &query, applied).await
            } else {
                Ok(Vec::new())
            }
        },
    );

    let mut notices = Vec::new();
    let mut resources = Vec::new();
    match skills {
        Ok(skills) => {
            resources.extend(
                skills
                    .into_iter()
                    .filter(|skill| skill.enabled)
                    .map(|skill| ContextResource {
                        kind: ContextResourceKind::Skill,
                        label: skill.name,
                        path: skill.path,
                        presence: ContextResourcePresence::Available,
                        status: None,
                        can_list_tools: false,
                    }),
            );
        }
        Err(error) => notices.push(error.to_string()),
    }
    if let Some(applied) = applied {
        for skill in applied.skill.iter().filter(|skill| skill.enabled) {
            if resources
                .iter()
                .any(|resource| resource.label == skill.name)
            {
                continue;
            }
            resources.push(ContextResource {
                kind: ContextResourceKind::Skill,
                label: skill.name.clone(),
                path: skill.path.clone(),
                presence: ContextResourcePresence::Selected,
                status: None,
                can_list_tools: false,
            });
        }
    }

    // Keep the selected server rows when readiness is unavailable.
    match servers {
        Ok(configured) => {
            let integration = &descriptor.capability.integration;
            let observed = if integration.mcp_runtime_status {
                match mcp::snapshot(provider, query, Some(configured.clone()), None).await {
                    Ok(servers) => servers,
                    Err(error) => {
                        notices.push(error.to_string());
                        configured
                    }
                }
            } else {
                configured
            };
            resources.extend(
                observed
                    .into_iter()
                    .filter(|server| server.enabled)
                    .map(|server| {
                        let connected = server.status == McpStatus::Connected;
                        ContextResource {
                            kind: ContextResourceKind::McpServer,
                            label: server.name,
                            path: server.source_path,
                            presence: if connected {
                                ContextResourcePresence::Available
                            } else {
                                ContextResourcePresence::Selected
                            },
                            status: integration.mcp_runtime_status.then_some(server.status),
                            can_list_tools: connected
                                && integration.mcp_runtime_status
                                && integration.mcp_tool_catalog,
                        }
                    }),
            );
        }
        Err(error) => notices.push(error.to_string()),
    }
    (resources, notices)
}

async fn configured_mcp(
    provider: &Provider,
    query: &QueryContext,
    applied: Option<&SessionResources>,
) -> Result<Vec<McpDefinition>, forge_provider_api::ProviderError> {
    if let Some(applied) = applied {
        return Ok(applied.mcp.clone());
    }
    provider.mcp_list(McpQuery::Configured(query.clone())).await
}
