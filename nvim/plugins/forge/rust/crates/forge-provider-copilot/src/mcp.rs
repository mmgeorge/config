use crate::failure::{Context, Result};
use forge_provider_api::session::McpLaunch;
use forge_provider_api::{SanitizedMessage, catalog::McpStatus};
use futures_util::{FutureExt, StreamExt, stream};
use copilot_sdk::rpc::{McpDisableRequest, McpEnableRequest, McpStartServerRequest};
use copilot_sdk::session_events::McpServerStatus;
use serde::Deserialize;
use std::collections::HashMap;
use std::sync::Arc;

/// Keep readiness with the native session that received the event, independent of turn intake.
#[derive(Default)]
pub(super) struct StatusMap {
    rows: HashMap<String, (McpStatus, Option<SanitizedMessage>)>,
}

impl StatusMap {
    /// Apply a native update to its server without replacing observations for other servers.
    pub(super) fn observe(&mut self, event: &copilot_sdk::SessionEvent) {
        let kind = event.event_type.as_str();
        let data = &event.data;
        if kind == "session.mcp_servers_loaded" {
            if let Ok(loaded) =
                copilot_sdk::session_events::SessionMcpServersLoadedData::deserialize(data)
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
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Server<'a> {
            server_name: &'a str,
        }
        let Ok(Server { server_name: name }) = serde::Deserialize::deserialize(data) else {
            return;
        };
        let (status, error) = match kind {
            "session.mcp_server_status_changed" => {
                let Ok(change) = copilot_sdk::session_events::SessionMcpServerStatusChangedData::deserialize(data) else {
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
            "mcp.oauth_required" | "mcp.headers_refresh_required" => (
                McpStatus::NeedsAuthentication,
                SanitizedMessage::mcp_detail("Credentials required"),
            ),
            "session.mcp_server_needs_reconnect" => (
                McpStatus::Unavailable,
                SanitizedMessage::mcp_detail("Reconnect required"),
            ),
            _ => return,
        };
        self.rows.insert(name.to_owned(), (status, error));
    }

    /// Prefer pushed events over racing list replies. Never cache a pending list response.
    pub(super) fn from_provider_status(
        &self,
        name: &str,
        status: &McpServerStatus,
        error: Option<&str>,
    ) -> (McpStatus, Option<SanitizedMessage>) {
        self.rows.get(name).cloned().unwrap_or_else(|| {
            (
                readiness(status),
                error.and_then(SanitizedMessage::mcp_detail),
            )
        })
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

pub(super) fn scope(
    source: &copilot_sdk::session_events::McpServerSource,
) -> Option<forge_provider_api::catalog::ResourceScope> {
    use forge_provider_api::catalog::ResourceScope;
    use copilot_sdk::session_events::McpServerSource;
    match source {
        McpServerSource::Workspace => Some(ResourceScope::Workspace),
        McpServerSource::User => Some(ResourceScope::Global),
        _ => None,
    }
}

/// Apply only session-local choices and reject a binding that failed to enforce them.
pub async fn apply_overrides(
    binding: &super::thread::CopilotThread,
    overrides: &std::collections::BTreeMap<String, bool>,
    isolated: bool,
) -> Result<()> {
    super::operation::wait(async {
        let rpc = binding.sdk_session.rpc();
        let mcp = rpc.mcp();
        let loaded = crate::transport::request::typed(
            "session.mcp.listConfigured",
            mcp.list_configured(),
        )
        .await
        .context("inspect Copilot MCP configuration")?;
        for server in &loaded.servers {
            let enabled = if isolated {
                false
            } else if let Some(&enabled) = overrides.get(&server.name) {
                enabled
            } else {
                continue;
            };
            if server.enabled == enabled {
                continue;
            }
            if enabled {
                crate::transport::request::typed(
                    "session.mcp.enable",
                    mcp.enable(McpEnableRequest {
                        expected_installation_id: None,
                        server_name: server.name.clone(),
                    }),
                )
                .await
                .context("enable Copilot MCP server")?;
            } else {
                crate::transport::request::typed(
                    "session.mcp.disable",
                    mcp.disable(McpDisableRequest {
                        expected_installation_id: None,
                        server_name: server.name.clone(),
                    }),
                )
                .await
                .context("disable Copilot MCP server")?;
            }
        }
        let verified = crate::transport::request::typed(
            "session.mcp.listConfigured",
            mcp.list_configured(),
        )
        .await
        .context("verify Copilot MCP overrides")?;
        if isolated {
            crate::failure::ensure!(
                verified.servers.iter().all(|server| !server.enabled),
                "Copilot retained an enabled MCP server in an isolated session"
            );
        } else {
            for (name, enabled) in overrides {
                if !loaded.servers.iter().any(|server| server.name == *name) {
                    continue;
                }
                let reported_enabled = verified
                    .servers
                    .iter()
                    .any(|server| server.name == *name && server.enabled);
                crate::failure::ensure!(
                    reported_enabled == *enabled,
                    "Copilot did not apply MCP override for {name}"
                );
            }
        }
        Ok::<_, crate::CopilotError>(())
    })
    .await
    .context("Copilot MCP override verification timed out")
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
/// before the binding can accept input. A hung server cannot delay another server's start,
/// and Copilot can queue the first turn behind the in-flight loads.
pub fn start_selected(
    binding: Arc<super::thread::CopilotThread>,
    launch: Vec<McpLaunch>,
) -> impl std::future::Future<Output = ()> + Send + 'static {
    let selected = launch
        .iter()
        .map(|server| server.name.clone())
        .collect::<Vec<_>>();
    let mut startup = launch
        .into_iter()
        .map(|server| {
            let request = launch_request(&server);
            let session = binding.sdk_session.clone();
            let statuses = binding.events.mcp.clone();
            async move {
                let name = request.server_name.clone();
                // The first poll runs inside the open operation, whose deadline must not bound a
                // startup the native runtime already bounds; the request is awaited unwrapped.
                let result = crate::transport::request::typed(
                    "session.mcp.startServer",
                    session.rpc().mcp().start_server(request),
                )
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
            let detail = match error.kind() {
                crate::failure::CopilotError::Sdk(source) => rpc_error_detail(source),
                _ => None,
            }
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
    binding: &Arc<super::thread::CopilotThread>,
    selected: &[String],
    failure: &mut HashMap<String, String>,
) -> Result<()> {
    let session = &binding.sdk_session;
    let verified = super::operation::wait(crate::transport::request::typed(
        "session.mcp.listConfigured",
        session.rpc().mcp().list_configured(),
    ))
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
pub(super) fn rpc_error_detail(error: &copilot_sdk::Error) -> Option<SanitizedMessage> {
    super::error::sdk_message(error).and_then(SanitizedMessage::mcp_detail)
}

/// Create one selected server's startup request with an explicit default tool set.
fn launch_request(launch: &McpLaunch) -> McpStartServerRequest {
    use forge_provider_api::session::{McpToolSelection, McpTransport};
    use std::collections::BTreeMap;

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename_all = "lowercase")]
    enum Transport<'a> {
        Stdio {
            command: &'a str,
            args: &'a [String],
            env: &'a BTreeMap<String, String>,
        },
        Http {
            url: &'a str,
            headers: &'a BTreeMap<String, String>,
        },
        Sse {
            url: &'a str,
            headers: &'a BTreeMap<String, String>,
        },
    }
    #[derive(serde::Serialize)]
    struct Config<'a> {
        #[serde(flatten)]
        transport: Transport<'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        timeout: Option<u128>,
        #[serde(skip_serializing_if = "Option::is_none")]
        cwd: Option<&'a std::path::Path>,
        tools: Vec<&'a str>,
    }
    let transport = match &launch.transport {
        McpTransport::Stdio {
            command,
            arguments,
            environment,
        } => Transport::Stdio {
            command,
            args: arguments,
            env: environment,
        },
        McpTransport::Http { url, headers } => Transport::Http { url, headers },
        McpTransport::Sse { url, headers } => Transport::Sse { url, headers },
    };
    let tools = match &launch.tools {
        None | Some(McpToolSelection::All) => vec!["*"],
        Some(McpToolSelection::Only(names)) => names.iter().map(|name| name.as_str()).collect(),
    };
    let config = Config {
        transport,
        timeout: launch.timeout.map(|timeout| timeout.as_millis()),
        cwd: launch.working_directory.as_deref(),
        tools,
    };
    McpStartServerRequest {
        expected_installation_id: None,
        server_name: launch.name.clone(),
        config: Some(serde_json::to_value(config).expect("validated MCP config encodes as JSON")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mcp_status_events_publish_independently_and_win_over_the_seed() {
        #[derive(serde::Serialize)]
        struct Server {
            name: &'static str,
            status: &'static str,
        }
        #[derive(serde::Serialize)]
        struct Servers {
            servers: [Server; 2],
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Status {
            server_name: &'static str,
            #[serde(skip_serializing_if = "Option::is_none")]
            status: Option<&'static str>,
        }
        let mut statuses = StatusMap::default();
        statuses.observe(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_servers_loaded",
            "2026-11-02T00:00:00Z",
            Servers {
                servers: ["a", "b"].map(|name| Server {
                    name,
                    status: "pending",
                }),
            },
        ));
        statuses.observe(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_server_status_changed",
            "2026-11-02T00:00:00Z",
            Status {
                server_name: "a",
                status: Some("connected"),
            },
        ));
        assert_eq!(
            statuses.from_provider_status("a", &McpServerStatus::Pending, None),
            (McpStatus::Connected, None)
        );
        assert_eq!(statuses.get("b"), (McpStatus::Loading, None));
        statuses.start_failed("b", "handshake closed");
        assert_eq!(statuses.get("b").0, McpStatus::Failed);
        statuses.observe(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_server_removed",
            "2026-11-02T00:00:00Z",
            Status {
                server_name: "a",
                status: None,
            },
        ));
        assert_eq!(statuses.get("a").0, McpStatus::Unavailable);
    }

    #[test]
    fn mcp_rpc_detail_keeps_the_native_reason() {
        let error = copilot_sdk::Error::with_message(
            copilot_sdk::ErrorKind::Rpc { code: -32603 },
            "Request session.mcp.startServer failed with message: handshake closed\nprocess exited",
        );
        assert_eq!(
            rpc_error_detail(&error).unwrap().as_str(),
            "handshake closed process exited"
        );
    }

    #[test]
    fn launch_defaults_to_all_tools_and_retains_explicit_tools() {
        use forge_provider_api::session::{McpToolSelection, McpTransport};
        #[derive(serde::Deserialize)]
        struct Config {
            command: String,
            tools: Vec<String>,
        }
        let mut launch = McpLaunch {
            name: "sample".into(),
            transport: McpTransport::Stdio {
                command: "server".into(),
                arguments: Vec::new(),
                environment: Default::default(),
            },
            timeout: None,
            working_directory: None,
            tools: None,
        };
        let implicit = launch_request(&launch);
        assert_eq!(implicit.server_name, "sample");
        let config: Config = serde_json::from_value(implicit.config.unwrap()).unwrap();
        assert_eq!(config.command, "server");
        assert_eq!(config.tools, ["*"]);

        launch.tools = Some(McpToolSelection::from_names(vec!["search".into()]).unwrap());
        let explicit = launch_request(&launch);
        let config: Config = serde_json::from_value(explicit.config.unwrap()).unwrap();
        assert_eq!(config.tools, ["search"]);
    }
}
