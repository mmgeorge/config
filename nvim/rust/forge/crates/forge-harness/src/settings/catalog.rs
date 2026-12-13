use super::import::{ImportedServer, ImportedTransport, NativeValues};
use crate::provider::ResourceScope;
use anyhow::{Context, Result, ensure};
use forge_provider_api::session::{McpLaunch, McpTransport};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::path::Path;

#[derive(Clone, Deserialize, Serialize)]
/// Identifies one skill definition independently of provider installation paths.
pub(crate) struct SkillResource {
    /// Identifies the canonical Rulesync definition across content changes.
    pub(crate) id: String,
    /// Names the skill in provider selection requests.
    pub(crate) name: String,
    /// Supplies the parsed frontmatter description without retaining prompt contents.
    pub(crate) description: String,
    /// Identifies the exact canonical definition path.
    pub(crate) source: String,
    #[serde(skip)]
    /// Carries discovery or import scope without duplicating persisted import ownership.
    pub(crate) scope: Option<ResourceScope>,
    /// Restricts provider bindings when the source declares targets.
    pub(crate) targets: Vec<String>,
    /// Determines whether the skill appears in explicit invocation menus.
    pub(crate) user_invocable: bool,
}

impl SkillResource {
    pub(crate) fn parse(
        source: &Path,
        text: &str,
        scope: Option<ResourceScope>,
        namespace: &str,
    ) -> Result<Self> {
        let text = text.replace("\r\n", "\n");
        let body = text
            .strip_prefix("---\n")
            .with_context(|| format!("skill frontmatter missing: {}", source.display()))?;
        let (header, _) = body
            .split_once("\n---")
            .context("skill frontmatter closing delimiter missing")?;
        let metadata: SkillMetadata = serde_yaml_ng::from_str(header)
            .with_context(|| format!("skill frontmatter invalid: {}", source.display()))?;
        ensure!(
            !metadata.name.is_empty()
                && metadata.name.chars().all(
                    |character| character.is_ascii_alphanumeric() || "-_.:".contains(character)
                ),
            "skill name is invalid"
        );
        let identity = source.to_string_lossy().replace('\\', "/");
        let identity = if cfg!(windows) {
            identity.to_lowercase()
        } else {
            identity
        };
        Ok(Self {
            id: format!(
                "{namespace}:{}",
                hex::encode(Sha256::digest(identity.as_bytes()))
            ),
            name: metadata.name,
            description: metadata.description,
            source: source.display().to_string(),
            scope,
            targets: metadata.targets,
            user_invocable: metadata.user_invocable,
        })
    }
}

#[derive(Deserialize)]
struct SkillMetadata {
    name: String,
    #[serde(default)]
    description: String,
    #[serde(default)]
    targets: Vec<String>,
    #[serde(default = "invocable", rename = "user-invocable")]
    user_invocable: bool,
}

fn invocable() -> bool {
    true
}

#[derive(Clone, Serialize)]
/// Identifies one Rulesync server without exposing launch credentials to presentation.
pub(crate) struct ServerResource {
    /// Identifies the canonical source path and source key across content revisions.
    pub(crate) id: String,
    /// Retains the Rulesync key used by provider bindings.
    pub(crate) name: String,
    /// Records the actual definition source.
    pub(crate) source: String,
    /// Carries the scope of the source definition.
    pub(crate) scope: Option<ResourceScope>,
    /// Records which provider targets can express this definition.
    pub(crate) targets: Vec<String>,
    /// Records the configured transport independently of live availability.
    pub(crate) transport: ServerTransport,
    #[serde(skip)]
    definition: ServerDefinition,
}

#[derive(Clone, Copy, Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum ServerTransport {
    Stdio,
    Http,
    Sse,
}

enum ResolvedLaunch {
    Stdio {
        command: String,
        argument: Vec<String>,
        environment: BTreeMap<String, String>,
    },
    Http(RemoteLaunch),
    Sse(RemoteLaunch),
}

struct RemoteLaunch {
    url: String,
    headers: BTreeMap<String, String>,
}

impl ResolvedLaunch {
    fn into_transport(self) -> McpTransport {
        match self {
            Self::Stdio {
                command,
                argument,
                environment,
            } => McpTransport::Stdio {
                command,
                arguments: argument,
                environment,
            },
            Self::Http(RemoteLaunch { url, headers }) => McpTransport::Http { url, headers },
            Self::Sse(RemoteLaunch { url, headers }) => McpTransport::Sse { url, headers },
        }
    }
}

#[derive(Clone)]
enum ServerDefinition {
    Imported(ImportedServer),
    Rulesync(RulesyncServer),
}

#[derive(Clone, Deserialize, Default)]
#[serde(default)]
struct RulesyncServer {
    #[serde(rename = "type")]
    transport: Option<String>,
    targets: Vec<String>,
    tools: Option<Vec<String>>,
    timeout: Option<u64>,
    cwd: Option<std::path::PathBuf>,
    command: Option<String>,
    args: Vec<String>,
    url: Option<String>,
    #[serde(rename = "envVars")]
    environment: Vec<String>,
    env: BTreeMap<String, String>,
    headers: BTreeMap<String, String>,
    http_headers: BTreeMap<String, String>,
    env_http_headers: BTreeMap<String, String>,
    bearer_token_env_var: Option<String>,
}

impl ServerResource {
    /// Validate an imported launch definition without resolving credential references.
    pub(crate) fn imported(
        id: String,
        name: String,
        source: String,
        definition: ImportedServer,
    ) -> Result<Self> {
        let transport = match definition.transport {
            ImportedTransport::Stdio { .. } => ServerTransport::Stdio,
            ImportedTransport::Http { .. } => ServerTransport::Http,
            ImportedTransport::Sse { .. } => ServerTransport::Sse,
        };
        Ok(Self {
            id,
            name,
            source,
            scope: None,
            transport,
            targets: definition.targets.clone().unwrap_or_default(),
            definition: ServerDefinition::Imported(definition),
        })
    }

    /// Resolve credentials into a typed, ephemeral launch request.
    pub(crate) fn launch(&self) -> Result<McpLaunch> {
        let (timeout, working_directory, tools) = match &self.definition {
            ServerDefinition::Imported(server) => (None, None, server.tools.clone()),
            ServerDefinition::Rulesync(server) => (
                server.timeout.map(std::time::Duration::from_millis),
                server.cwd.clone(),
                server.tools.clone(),
            ),
        };
        let tools = tools
            .map(forge_provider_api::session::McpToolSelection::from_names)
            .transpose()?;
        Ok(McpLaunch {
            name: self.name.clone(),
            transport: self.resolve()?.into_transport(),
            timeout,
            working_directory,
            tools,
        })
    }

    /// Resolve only the selected launch, using one native snapshot for its secret references.
    fn resolve(&self) -> Result<ResolvedLaunch> {
        let mut native = NativeValues::default();
        let environment_variable = |name: &str| {
            std::env::var(name)
                .with_context(|| format!("MCP {} requires environment variable {name}", self.name))
        };
        let mut environment = BTreeMap::new();
        let mut headers = BTreeMap::new();
        let (url, header_variables, bearer) = match &self.definition {
            ServerDefinition::Imported(server) => {
                native.validate(&self.name, server)?;
                for name in &server.environment {
                    environment.insert(name.clone(), environment_variable(name)?);
                }
                for (name, reference) in server.native_env.iter().flatten() {
                    environment.insert(name.clone(), native.resolve(reference)?);
                }
                let url = match &server.transport {
                    ImportedTransport::Stdio {
                        command,
                        native_args,
                        ..
                    } => {
                        let argument = native_args
                            .iter()
                            .map(|reference| native.resolve(reference))
                            .collect::<Result<_>>()?;
                        return Ok(ResolvedLaunch::Stdio {
                            command: command.clone(),
                            argument,
                            environment,
                        });
                    }
                    ImportedTransport::Http { native_url }
                    | ImportedTransport::Sse { native_url } => native.resolve(native_url)?,
                };
                for (name, reference) in server.native_headers.iter().flatten() {
                    headers.insert(name.clone(), native.resolve(reference)?);
                }
                (
                    url,
                    server.env_http_headers.as_ref(),
                    server.bearer_token_env_var.as_deref(),
                )
            }
            ServerDefinition::Rulesync(server) => {
                for name in &server.environment {
                    environment.insert(name.clone(), environment_variable(name)?);
                }
                for (name, value) in &server.env {
                    environment.insert(name.clone(), expand(value)?);
                }
                if matches!(self.transport, ServerTransport::Stdio) {
                    return Ok(ResolvedLaunch::Stdio {
                        command: server
                            .command
                            .clone()
                            .context("stdio MCP command missing")?,
                        argument: server.args.clone(),
                        environment,
                    });
                }
                for (name, value) in server.headers.iter().chain(&server.http_headers) {
                    headers.insert(name.clone(), expand(value)?);
                }
                (
                    server.url.clone().context("HTTP MCP URL missing")?,
                    Some(&server.env_http_headers),
                    server.bearer_token_env_var.as_deref(),
                )
            }
        };
        for (name, reference) in header_variables.into_iter().flatten() {
            headers.insert(name.clone(), environment_variable(reference)?);
        }
        if let Some(name) = bearer {
            headers.insert(
                "Authorization".into(),
                format!("Bearer {}", environment_variable(name)?),
            );
        }
        let launch = RemoteLaunch { url, headers };
        Ok(match self.transport {
            ServerTransport::Http => ResolvedLaunch::Http(launch),
            ServerTransport::Sse => ResolvedLaunch::Sse(launch),
            ServerTransport::Stdio => unreachable!("stdio returned its command"),
        })
    }
}

/// Reads shared resource definitions without modifying Rulesync or generated provider files.
pub(crate) struct ResourceCatalog;

impl ResourceCatalog {
    /// Resolve the configured User source and the active Workspace source.
    pub(crate) fn rulesync_roots(
        config_dir: Option<&Path>,
        workspace: &Path,
    ) -> Vec<(std::path::PathBuf, ResourceScope)> {
        config_dir
            .into_iter()
            .map(|root| {
                (
                    root.join("rulesync-global/.rulesync"),
                    ResourceScope::Global,
                )
            })
            .chain(std::iter::once((
                workspace.join(".rulesync"),
                ResourceScope::Workspace,
            )))
            .collect()
    }
    /// Accept empty targets, the all-provider `*`, or an exact provider target name.
    pub(crate) fn supports_target(targets: &[String], target: &str) -> bool {
        targets.is_empty()
            || targets
                .iter()
                .any(|candidate| candidate == "*" || candidate == target)
    }

    /// Parse global and workspace skill sources without importing generated files.
    pub(crate) fn skills(
        config_dir: Option<&Path>,
        workspace: &Path,
    ) -> Result<Vec<SkillResource>> {
        let pending = Self::rulesync_roots(config_dir, workspace)
            .into_iter()
            .map(|(root, scope)| (root.join("skills"), Some(scope)))
            .collect();
        Self::skill_sources(pending, "rulesync")
    }

    /// Inspect native skill metadata without importing it into shared configuration.
    pub(crate) fn native_skills(directory: Vec<std::path::PathBuf>) -> Result<Vec<SkillResource>> {
        Self::skill_sources(
            directory.into_iter().map(|path| (path, None)).collect(),
            "native",
        )
    }

    fn skill_sources(
        mut pending: Vec<(std::path::PathBuf, Option<ResourceScope>)>,
        namespace: &str,
    ) -> Result<Vec<SkillResource>> {
        let mut visited = std::collections::HashSet::new();
        let mut resource = Vec::new();
        while let Some((directory, scope)) = pending.pop() {
            if !directory.is_dir() {
                continue;
            }
            let directory = dunce::canonicalize(directory)?;
            if !visited.insert(directory.clone()) {
                continue;
            }
            let source = directory.join("SKILL.md");
            if source.is_file() {
                let text = std::fs::read_to_string(&source)?;
                let source = dunce::canonicalize(source)?;
                resource.push(SkillResource::parse(&source, &text, scope, namespace)?);
            } else {
                for entry in std::fs::read_dir(directory)? {
                    let path = entry?.path();
                    if path.is_dir() {
                        pending.push((path, scope));
                    }
                }
            }
        }
        resource.sort_by(|first, second| first.source.cmp(&second.source));
        Ok(resource)
    }

    /// Load global defaults and an explicitly present workspace source with distinct identities.
    pub(crate) fn servers(
        config_dir: Option<&Path>,
        workspace: &Path,
    ) -> Result<Vec<ServerResource>> {
        let mut server_list = Vec::new();
        for (root, scope) in Self::rulesync_roots(config_dir, workspace) {
            let source = root.join("mcp.json");
            if !source.is_file() {
                continue;
            }
            let source = dunce::canonicalize(source)?;
            let source_identity = source.to_string_lossy().replace('\\', "/");
            let source_identity = if cfg!(windows) {
                source_identity.to_lowercase()
            } else {
                source_identity
            };
            #[derive(Deserialize)]
            struct Catalog {
                #[serde(default, rename = "mcpServers")]
                servers: BTreeMap<String, RulesyncServer>,
            }
            let catalog: Catalog = serde_json::from_slice(&std::fs::read(&source)?)
                .with_context(|| format!("read Rulesync MCP source {}", source.display()))?;
            for (name, definition) in catalog.servers {
                let identity = format!("{source_identity}\0{name}");
                let id = format!(
                    "rulesync:{}",
                    hex::encode(Sha256::digest(identity.as_bytes()))
                );
                let transport = match definition.transport.as_deref() {
                    Some("stdio") => ServerTransport::Stdio,
                    Some("http") => ServerTransport::Http,
                    Some("sse") => ServerTransport::Sse,
                    None if definition.url.is_some() => ServerTransport::Http,
                    None => ServerTransport::Stdio,
                    Some(transport) => anyhow::bail!("unsupported MCP transport {transport}"),
                };
                server_list.push(ServerResource {
                    id,
                    name,
                    source: source.display().to_string(),
                    scope: Some(scope),
                    transport,
                    targets: definition.targets.clone(),
                    definition: ServerDefinition::Rulesync(definition),
                });
            }
        }
        Ok(server_list)
    }
}

fn expand(value: &str) -> Result<String> {
    let mut result = String::new();
    let mut remainder = value;
    while let Some(start) = remainder.find('$') {
        result.push_str(&remainder[..start]);
        remainder = &remainder[start + 1..];
        let (name, rest) = if let Some(braced) = remainder.strip_prefix('{') {
            let end = braced
                .find('}')
                .context("unterminated MCP environment reference")?;
            (&braced[..end], &braced[end + 1..])
        } else {
            let end = remainder
                .find(|character: char| !character.is_ascii_alphanumeric() && character != '_')
                .unwrap_or(remainder.len());
            (&remainder[..end], &remainder[end..])
        };
        ensure!(!name.is_empty(), "MCP environment reference is empty");
        result.push_str(
            &std::env::var(name)
                .with_context(|| format!("MCP requires environment variable {name}"))?,
        );
        remainder = rest;
    }
    result.push_str(remainder);
    Ok(result)
}
