use super::import::{ImportedServer, ImportedTransport, NativeValues};
use crate::error::{Context, Result, ensure};
use crate::provider::ResourceScope;
use forge_provider_api::session::{McpLaunch, McpTransport};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::path::Path;

#[derive(Clone, Deserialize, Serialize)]
/// Identifies one skill definition independently of provider installation paths.
pub(crate) struct SkillResource {
    /// Identifies the canonical native definition across content changes.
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
        Self::from_metadata(source, metadata, scope, namespace)
    }

    pub(crate) fn in_memory(source: &Path, name: String) -> Result<Self> {
        Self::from_metadata(
            source,
            SkillMetadata {
                name,
                description: String::new(),
                user_invocable: invocable(),
            },
            Some(ResourceScope::Workspace),
            "memory",
        )
    }

    fn from_metadata(
        source: &Path,
        metadata: SkillMetadata,
        scope: Option<ResourceScope>,
        namespace: &str,
    ) -> Result<Self> {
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
            user_invocable: metadata.user_invocable,
        })
    }
}

#[derive(Deserialize)]
struct SkillMetadata {
    name: String,
    #[serde(default)]
    description: String,
    #[serde(default = "invocable", rename = "user-invocable")]
    user_invocable: bool,
}

fn invocable() -> bool {
    true
}

#[derive(Clone, Serialize)]
/// Identifies one native server without exposing launch credentials to presentation.
pub(crate) struct ServerResource {
    /// Identifies the canonical source path and source key across content revisions.
    pub(crate) id: String,
    /// Retains the native key used by provider bindings.
    pub(crate) name: String,
    /// Records the actual definition source.
    pub(crate) source: String,
    /// Carries the scope of the source definition.
    pub(crate) scope: Option<ResourceScope>,
    /// Records the configured transport independently of live availability.
    pub(crate) transport: ServerTransport,
    /// Native state before applying a Forge preference.
    pub(crate) enabled: bool,
    #[serde(skip)]
    definition: Option<ImportedServer>,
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
            enabled: true,
            definition: Some(definition),
        })
    }

    pub(super) fn is_native(&self) -> bool {
        self.definition.is_none()
    }

    /// Only manually added servers require Harness to resolve a launch.
    pub(crate) fn launch(&self) -> Result<McpLaunch> {
        let server = self.definition.as_ref().context("native servers launch in the provider")?;
        let tools = server.tools.clone()
            .map(forge_provider_api::session::McpToolSelection::from_names)
            .transpose()?;
        Ok(McpLaunch {
            name: self.name.clone(),
            transport: self.resolve(server)?.into_transport(),
            timeout: None,
            working_directory: None,
            tools,
        })
    }

    /// Resolve only the selected launch, using one native snapshot for its secret references.
    fn resolve(&self, server: &ImportedServer) -> Result<ResolvedLaunch> {
        let environment_variable = |name: &str| {
            std::env::var(name)
                .with_context(|| format!("MCP {} requires environment variable {name}", self.name))
        };
        let mut environment = BTreeMap::new();
        let mut headers = BTreeMap::new();
        let (url, header_variables, bearer) = {
            let native = NativeValues::load(&self.name, server)?;
            for name in &server.environment {
                environment.insert(name.clone(), environment_variable(name)?);
            }
            environment.extend(native.environment);
            if let ImportedTransport::Stdio { command, .. } = &server.transport {
                return Ok(ResolvedLaunch::Stdio {
                    command: command.clone(),
                    argument: native.arguments,
                    environment,
                });
            }
            let url = native.url.context("HTTP MCP URL missing")?;
            headers.extend(native.headers);
            (
                url,
                server.env_http_headers.as_ref(),
                server.bearer_token_env_var.as_deref(),
            )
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

/// Read native sources for the editor without changing provider configuration.
pub(crate) struct ResourceCatalog;

impl ResourceCatalog {
    pub(crate) fn skills(
        sources: &forge_provider_api::discovery::NativeSources,
        provider: &str,
    ) -> Result<Vec<SkillResource>> {
        let mut skills = BTreeMap::new();
        for (path, scope) in &sources.skills {
            for skill in Self::skill_sources(vec![(path.clone(), Some(*scope))], provider)? {
                skills.insert((skill.name.clone(), *scope == ResourceScope::Workspace), skill);
            }
        }
        Ok(skills.into_values().rev().collect())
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
                match SkillResource::parse(&source, &text, scope, namespace) {
                    Ok(mut skill) => {
                        if scope.is_some() {
                            skill.id = format!("native:{namespace}:{}", skill.name);
                        }
                        resource.push(skill);
                    }
                    Err(_) if scope.is_some() => continue,
                    Err(error) => return Err(error),
                }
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

    pub(crate) fn servers(
        sources: &forge_provider_api::discovery::NativeSources,
        provider: &str,
        workspace: &Path,
    ) -> Result<Vec<ServerResource>> {
        let mut servers = BTreeMap::new();
        for (path, scope) in &sources.mcp {
            if !path.is_file() {
                continue;
            }
            for (name, transport, enabled) in super::import::native_servers(path, workspace)? {
                servers.insert(name.clone(), ServerResource {
                    id: format!("native:{provider}:{name}"),
                    name,
                    source: path.display().to_string(),
                    scope: Some(*scope),
                    transport,
                    enabled,
                    definition: None,
                });
            }
        }
        Ok(servers.into_values().collect())
    }
}
