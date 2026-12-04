use super::request::SdkRequest;
use anyhow::{Context, Result};
use forge_provider_api::{SanitizedMessage, catalog::McpStatus};
use futures_util::{FutureExt, StreamExt, stream};
use github_copilot_sdk::rpc::{McpDisableRequest, McpStartServerRequest};
use github_copilot_sdk::session_events::McpServerStatus;
use serde_json::{Value, json};
use std::collections::HashMap;
use std::sync::Arc;

/// Keep readiness with the native session that received the event, independent of turn intake.
#[derive(Default)]
pub(super) struct StatusMap {
    rows: HashMap<String, (McpStatus, Option<SanitizedMessage>)>,
}

impl StatusMap {
    /// Apply a native update to its server without replacing observations for other servers.
    pub(super) fn observe(&mut self, kind: &str, data: &Value) {
        if kind == "session.mcp_servers_loaded" {
            if let Ok(loaded) = serde_json::from_value::<
                github_copilot_sdk::session_events::SessionMcpServersLoadedData,
            >(data.clone())
            {
                for server in loaded.servers {
                    self.rows.insert(
                        server.name,
                        (
                            readiness(&server.status),
                            server
                                .error
                                .as_deref()
                                .and_then(SanitizedMessage::mcp_detail),
                        ),
                    );
                }
            }
            return;
        }
        let Some(name) = data.get("serverName").and_then(Value::as_str) else {
            return;
        };
        let (status, error) = match kind {
            "session.mcp_server_status_changed" => {
                let Ok(change) = serde_json::from_value::<
                    github_copilot_sdk::session_events::SessionMcpServerStatusChangedData,
                >(data.clone()) else {
                    return;
                };
                (
                    readiness(&change.status),
                    change
                        .error
                        .as_deref()
                        .and_then(SanitizedMessage::mcp_detail),
                )
            }
            "session.mcp_server_removed" => (McpStatus::Unavailable, None),
            "session.mcp_server_needs_reconnect" => (
                McpStatus::Unavailable,
                SanitizedMessage::mcp_detail("Reconnect required"),
            ),
            _ => return,
        };
        self.rows.insert(name.to_owned(), (status, error));
    }

    /// Seed only missing rows so a list reply cannot undo an intervening status event.
    fn seed(&mut self, name: String, status: McpServerStatus, error: Option<String>) {
        self.rows.entry(name).or_insert_with(|| {
            (
                readiness(&status),
                error.as_deref().and_then(SanitizedMessage::mcp_detail),
            )
        });
    }

    /// Get the last observed status, distinguishing absent evidence from a pending handshake.
    pub(super) fn get(&self, name: &str) -> (McpStatus, Option<SanitizedMessage>) {
        self.rows
            .get(name)
            .cloned()
            .unwrap_or((McpStatus::Unavailable, None))
    }

    /// Keep a start request's rejection when the runtime did not emit a more specific state.
    fn start_failed(&mut self, name: &str, detail: &str) {
        let (status, error) = self.get(name);
        if !matches!(
            status,
            McpStatus::Connected | McpStatus::NeedsAuthentication
        ) && (status != McpStatus::Failed || error.is_none())
        {
            self.rows.insert(
                name.to_owned(),
                (McpStatus::Failed, SanitizedMessage::mcp_detail(detail)),
            );
        }
    }
}

fn readiness(status: &McpServerStatus) -> McpStatus {
    match status {
        McpServerStatus::Connected => McpStatus::Connected,
        McpServerStatus::Failed => McpStatus::Failed,
        McpServerStatus::NeedsAuth => McpStatus::NeedsAuthentication,
        McpServerStatus::Pending => McpStatus::Loading,
        McpServerStatus::Disabled | McpServerStatus::NotConfigured => McpStatus::Disabled,
        McpServerStatus::Stopped | McpServerStatus::Unknown => McpStatus::Unavailable,
    }
}

/// Disable every enabled server outside the selected set before the binding is exposed.
///
/// These are bounded native configuration calls, so they run under the open deadline; failure to
/// enforce the selected server set rejects the session.
pub async fn exclude_unselected<'a>(
    session: &Arc<super::handle::CopilotSession>,
    selected: impl Iterator<Item = &'a str> + Clone,
) -> Result<()> {
    let statuses = &session.events.mcp;
    let session = &session.inner;
    super::operation::wait(async {
        let loaded = session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured")
            .await
            .context("inspect Copilot MCP selection")?;
        for server in loaded.servers.iter().filter(|server| {
            server.enabled && !selected.clone().any(|name| name == server.name.as_str())
        }) {
            session
                .rpc()
                .mcp()
                .disable(McpDisableRequest {
                    server_name: server.name.clone(),
                })
                .trace_request("session.mcp.disable")
                .await
                .with_context(|| {
                    format!("exclude unselected Copilot MCP server {}", server.name)
                })?;
        }
        let verified = session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured")
            .await
            .context("verify excluded Copilot MCP servers")?;
        anyhow::ensure!(
            verified.servers.iter().all(|server| !server.enabled
                || selected.clone().any(|name| name == server.name.as_str())),
            "Copilot retained an unselected enabled MCP server"
        );
        let mut statuses = statuses.lock().expect("MCP status lock poisoned");
        for server in verified.servers {
            statuses.seed(server.name, server.live.status, server.live.error);
        }
        Ok::<_, anyhow::Error>(())
    })
    .await
    .context("Copilot MCP selection verification timed out")
    .and_then(|result| result)
}

/// Put every selected server's start request on the wire, then settle them in the returned future.
///
/// Native startup waits for each server's handshake, which a slow or hung server can hold for the
/// runtime's own startup bound. Callers therefore settle the returned future after the binding
/// opens, outside any host operation deadline; until it settles, the catalog reports the servers'
/// live native status.
///
/// The SDK commits a request frame on its first poll, so this synchronous pass sends every start
/// before the binding can accept input: a hung server cannot delay another server's start, and
/// Copilot's foreground load already exists when accepted input releases it through
/// [`super::handle::CopilotSession::release_mcp_loading`].
pub fn start_selected(
    binding: Arc<super::handle::CopilotSession>,
    launch: Vec<(String, serde_json::Map<String, Value>)>,
) -> impl std::future::Future<Output = ()> + Send + 'static {
    let selected = launch
        .iter()
        .map(|(name, _)| name.clone())
        .collect::<Vec<_>>();
    let mut startup = launch
        .into_iter()
        .map(|(name, payload)| {
            let request = launch_request(name, payload);
            let session = binding.inner.clone();
            let statuses = binding.events.mcp.clone();
            async move {
                let name = request.server_name.clone();
                // The first poll runs inside the open operation, whose deadline must not bound a
                // startup the native runtime already bounds; the request is awaited unwrapped.
                let result = session
                    .rpc()
                    .mcp()
                    .start_server(request)
                    .trace_request("session.mcp.startServer")
                    .await;
                result.err().map(|error| {
                    let detail = rpc_error_detail(&error)
                        .map(String::from)
                        .unwrap_or_else(|| error.kind().to_string());
                    statuses
                        .lock()
                        .expect("MCP status lock poisoned")
                        .start_failed(&name, &detail);
                    (name, detail)
                })
            }
        })
        .collect::<stream::FuturesUnordered<_>>();
    let mut failure = HashMap::new();
    while let Some(Some(result)) = startup.next().now_or_never() {
        failure.extend(result);
    }
    async move {
        while let Some(result) = startup.next().await {
            failure.extend(result);
        }
        if let Err(error) = verify_selected(&binding, &selected, &mut failure).await {
            let detail = error
                .downcast_ref::<github_copilot_sdk::Error>()
                .and_then(rpc_error_detail)
                .map(String::from)
                .unwrap_or_else(|| error.to_string());
            for name in selected {
                failure.entry(name).or_insert_with(|| detail.clone());
            }
        }
        let mut statuses = binding.events.mcp.lock().expect("MCP status lock poisoned");
        for (name, detail) in failure {
            statuses.start_failed(&name, &detail);
        }
    }
}

/// Reconcile startup results with the verified native status of every selected server.
async fn verify_selected(
    binding: &Arc<super::handle::CopilotSession>,
    selected: &[String],
    failure: &mut HashMap<String, String>,
) -> Result<()> {
    let session = &binding.inner;
    // Startup can re-enable servers natively; enforce the selected set again before reading status.
    exclude_unselected(binding, selected.iter().map(String::as_str)).await?;
    let verified = super::operation::wait(
        session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured"),
    )
    .await
    .context("Copilot MCP status inspection timed out")?
    .context("inspect Copilot MCP status")?;
    for name in selected {
        match verified.servers.iter().find(|server| &server.name == name) {
            Some(server) if server.enabled && server.live.status == McpServerStatus::Connected => {
                failure.remove(name);
            }
            Some(server) if !server.enabled => {
                failure
                    .entry(name.clone())
                    .or_insert_with(|| "Copilot MCP server is disabled".into());
            }
            Some(server)
                if matches!(
                    server.live.status,
                    McpServerStatus::Failed
                        | McpServerStatus::Disabled
                        | McpServerStatus::NotConfigured
                ) =>
            {
                failure.entry(name.clone()).or_insert_with(|| {
                    server
                        .live
                        .error
                        .as_deref()
                        .and_then(SanitizedMessage::mcp_detail)
                        .map(String::from)
                        .unwrap_or_else(|| "MCP server reported a failed state".to_owned())
                });
            }
            None => {
                failure
                    .entry(name.clone())
                    .or_insert_with(|| "Copilot MCP server was not registered".into());
            }
            _ => {}
        }
    }
    Ok(())
}

/// Extract the SDK's display message without including the RPC code or response data.
pub(super) fn rpc_error_detail(error: &github_copilot_sdk::Error) -> Option<SanitizedMessage> {
    let message = error.message()?;
    let reason = message
        .strip_prefix("Request ")
        .and_then(|request| request.split_once(" failed with message: "))
        .map_or(message, |(_, reason)| reason);
    SanitizedMessage::mcp_detail(reason)
}

/// Create one selected server's startup request with an explicit default tool set.
fn launch_request(
    name: String,
    mut payload: serde_json::Map<String, Value>,
) -> McpStartServerRequest {
    payload.entry("tools").or_insert_with(|| json!(["*"]));
    McpStartServerRequest {
        server_name: name,
        config: Some(Value::Object(payload)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mcp_status_events_publish_independently_and_win_over_the_seed() {
        let mut statuses = StatusMap::default();
        statuses.observe(
            "session.mcp_servers_loaded",
            &json!({"servers":[
                {"name":"a","status":"pending"}, {"name":"b","status":"pending"}
            ]}),
        );
        statuses.observe(
            "session.mcp_server_status_changed",
            &json!({"serverName":"a","status":"connected"}),
        );
        statuses.seed("a".into(), McpServerStatus::Pending, None);
        assert_eq!(statuses.get("a"), (McpStatus::Connected, None));
        assert_eq!(statuses.get("b"), (McpStatus::Loading, None));
        statuses.start_failed("b", "handshake closed");
        assert_eq!(statuses.get("b").0, McpStatus::Failed);
        statuses.observe("session.mcp_server_removed", &json!({"serverName":"a"}));
        assert_eq!(statuses.get("a").0, McpStatus::Unavailable);
    }

    #[test]
    fn mcp_rpc_detail_keeps_the_native_reason() {
        let error = github_copilot_sdk::Error::with_message(
            github_copilot_sdk::ErrorKind::Rpc { code: -32603 },
            "Request session.mcp.startServer failed with message: handshake closed\nprocess exited",
        );
        assert_eq!(
            rpc_error_detail(&error).unwrap().as_str(),
            "handshake closed process exited"
        );
    }

    #[test]
    fn launch_defaults_to_all_tools_and_retains_explicit_tools() {
        let mut config = serde_json::Map::new();
        config.insert("command".into(), "server".into());
        let implicit = launch_request("sample".into(), config.clone());
        assert_eq!(implicit.server_name, "sample");
        assert_eq!(
            implicit.config,
            Some(json!({"command": "server", "tools": ["*"]}))
        );

        config.insert("tools".into(), json!(["search"]));
        let explicit = launch_request("sample".into(), config);
        assert_eq!(
            explicit.config,
            Some(json!({"command": "server", "tools": ["search"]}))
        );
    }
}
