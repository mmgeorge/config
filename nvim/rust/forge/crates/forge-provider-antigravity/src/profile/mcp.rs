//! Keep native MCP launches under CLI ownership and record only permission and picker metadata.

use crate::tools::permission::HOST_TOOL_SERVER;
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpTransportKind, ResourceScope};
use forge_provider_api::session::ResourceOverrides;
use forge_provider_api::{ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::io;
use std::path::Path;

#[derive(Default, Deserialize, Serialize)]
struct Configuration {
    #[serde(default, rename = "mcpServers")]
    servers: BTreeMap<String, Server>,
    // The CLI owns additional config keys. An override must preserve provider extensions.
    #[serde(flatten)]
    extensions: BTreeMap<String, serde_json::Value>,
}

#[derive(Default, Deserialize, Serialize)]
struct Server {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    disabled: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    command: Option<String>,
    #[serde(default, rename = "serverUrl", skip_serializing_if = "Option::is_none")]
    server_url: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    url: Option<String>,
    // Forward opaque provider-specific settings only inside a private override file.
    #[serde(flatten)]
    extensions: BTreeMap<String, serde_json::Value>,
}

impl Server {
    /// Describe transport and configuration without inferring connection readiness.
    fn definition(&self, source: &Path, scope: ResourceScope, name: String) -> McpDefinition {
        let enabled = !self.disabled.unwrap_or_default();
        McpDefinition {
            resource_id: Some(format!("native:antigravity:{name}")),
            scope: Some(scope),
            source_path: Some(source.to_string_lossy().into_owned()),
            name,
            transport: if self.command.is_some() {
                McpTransportKind::Stdio
            } else if self.server_url.is_some() || self.url.is_some() {
                McpTransportKind::Http
            } else {
                McpTransportKind::Unknown
            },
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
        }
    }
}

/// Discover native sources in precedence order. Only a thread open supplies an override target.
pub(super) fn discover(
    workspace: &str,
    target: Option<(&Path, &ResourceOverrides)>,
) -> Result<Vec<McpDefinition>, ProviderError> {
    let sources = forge_provider_antigravity_definition::native_sources(Path::new(workspace), None);
    let operation = if target.is_some() {
        ProviderOperation::ThreadOpen
    } else {
        ProviderOperation::McpList
    };
    let mut definitions = BTreeMap::new();
    for (path, scope) in sources.mcp {
        let mut config = match read(&path) {
            Ok(Some(config)) => config,
            Ok(None) => continue,
            Err(error) => {
                return Err(ProviderError::from_failure(
                    ProviderFailure::new(operation, ProviderFailureKind::Rejected),
                    Some(format!("Cannot read {} ({})", path.display(), error.kind())),
                ));
            }
        };
        if let Some((profile, overrides)) = target {
            apply(&mut config, &path, scope, profile, overrides)?;
        }
        for (name, server) in config.servers {
            definitions.insert(name.clone(), server.definition(&path, scope, name));
        }
    }
    Ok(definitions.into_values().collect())
}

/// Omit absent files and keep diagnostic messages free of credentials.
fn read(path: &Path) -> io::Result<Option<Configuration>> {
    let bytes = match std::fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    };
    let source = bytes.strip_prefix(b"\xef\xbb\xbf").unwrap_or(&bytes);
    serde_json::from_slice(source)
        .map(Some)
        .map_err(|_| io::ErrorKind::InvalidData.into())
}

/// Link unchanged personal configuration. Only explicit changes require a private overlay.
fn apply(
    config: &mut Configuration,
    path: &Path,
    scope: ResourceScope,
    profile: &Path,
    overrides: &ResourceOverrides,
) -> Result<(), ProviderError> {
    let mut changed = false;
    for (name, server) in &mut config.servers {
        if name == HOST_TOOL_SERVER || overrides.mcp.iter().any(|extra| extra.name == *name) {
            return Err(ProviderError::from_failure(
                ProviderFailure::new(ProviderOperation::ThreadOpen, ProviderFailureKind::Rejected),
                Some(format!("Native MCP server name {name:?} is already reserved")),
            ));
        }
        if let Some(enabled) = overrides.mcp_overrides.get(name)
            && *enabled == server.disabled.unwrap_or_default()
        {
            if scope == ResourceScope::Workspace {
                return Err(ProviderError::from_failure(
                    ProviderFailure::new(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::Rejected,
                    ),
                    Some(format!(
                        "Antigravity cannot override workspace MCP server {name:?} without editing {}",
                        path.display()
                    )),
                ));
            }
            server.disabled = Some(!*enabled);
            changed = true;
        }
    }
    if scope == ResourceScope::Global {
        let destination = profile.join("config/mcp_config.json");
        let result = if changed {
            write_overlay(&destination, config)
        } else {
            super::link_file(path, &destination)
        };
        result.map_err(|error| {
            super::ProfileError::Io(error).into_provider_error(ProviderOperation::ThreadOpen)
        })?;
    }
    Ok(())
}

/// Create a binding-local CLI configuration with restrictive permissions.
fn write_overlay(destination: &Path, config: &Configuration) -> io::Result<()> {
    let mut options = std::fs::OpenOptions::new();
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let file = options.create_new(true).write(true).open(destination)?;
    serde_json::to_writer(file, config).map_err(io::Error::other)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build personal settings whose default server states disagree with the saved choices.
    fn fixture() -> (tempfile::TempDir, Configuration, ResourceOverrides) {
        let directory = tempfile::tempdir().unwrap();
        std::fs::create_dir(directory.path().join("config")).unwrap();
        let mut config = Configuration::default();
        for (name, disabled) in [("painter", None), ("baker", Some(true)), ("cutter", None)] {
            config.servers.insert(
                name.into(),
                Server {
                    disabled,
                    command: Some(name.into()),
                    ..Default::default()
                },
            );
        }
        let mut overrides = ResourceOverrides::default();
        overrides.mcp_overrides.insert("painter".into(), false);
        overrides.mcp_overrides.insert("baker".into(), true);
        (directory, config, overrides)
    }

    /// The ACP wire only carries explicit launches. Inspect the private overlay to catch
    /// accidental changes to the original config or removal of an unrelated native server.
    #[test]
    fn explicit_overrides_change_only_the_private_server_flags() {
        let (directory, mut config, overrides) = fixture();
        let source = directory.path().join("personal.json");
        write_overlay(&source, &config).unwrap();
        let original = std::fs::read(&source).unwrap();
        apply(
            &mut config,
            &source,
            ResourceScope::Global,
            directory.path(),
            &overrides,
        )
        .unwrap();
        assert_eq!(std::fs::read(source).unwrap(), original);
        let file = directory.path().join("config/mcp_config.json");
        let effective = read(&file).unwrap().unwrap();
        assert_eq!(effective.servers["painter"].disabled, Some(true));
        assert_eq!(effective.servers["baker"].disabled, Some(false));
        assert_eq!(effective.servers["cutter"].disabled, None);
    }
}
