use super::catalog::{ServerResource, SkillResource, import_skills};
use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

#[derive(Clone, Copy, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Selects the native source format without importing authentication or tuning.
pub enum ImportKind {
    /// Reads one native JSON or TOML MCP configuration file.
    Mcp,
    /// Reads a native skill directory and retains its canonical definitions.
    Skills,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Stores explicit resource imports independently from generated provider files.
pub(crate) enum ImportedResource {
    /// Retains a skill source and its portable metadata.
    Skill { resource: SkillResource },
    /// Retains a sanitized MCP definition with unresolved credential references.
    Mcp {
        id: String,
        name: String,
        source: String,
        definition: Box<ImportedServer>,
    },
}

impl ImportedResource {
    /// Identify the persistent canonical source binding.
    pub(crate) fn id(&self) -> &str {
        match self {
            Self::Skill { resource } => &resource.id,
            Self::Mcp { id, .. } => id,
        }
    }

    /// Identify the provider-visible resource name used for collision validation.
    pub(crate) fn name(&self) -> &str {
        match self {
            Self::Skill { resource } => &resource.name,
            Self::Mcp { name, .. } => name,
        }
    }

    /// Identify the preference map that controls this resource.
    pub(crate) fn kind(&self) -> &'static str {
        match self {
            Self::Skill { .. } => "skill",
            Self::Mcp { .. } => "mcp",
        }
    }

    /// Reconstruct a provider-independent launch definition without reading native configuration.
    pub(crate) fn into_server(self) -> Option<ServerResource> {
        match self {
            Self::Mcp {
                id,
                name,
                source,
                definition,
            } => Some(ServerResource::imported(id, name, source, *definition)),
            Self::Skill { .. } => None,
        }
    }
}

#[derive(Serialize)]
/// Shows import provenance and rejection reasons without exposing credential values.
pub(crate) struct ImportCandidate {
    /// Identifies one source entry across preview and apply.
    pub(crate) id: String,
    /// Identifies the native resource name.
    pub(crate) name: String,
    /// Distinguishes skills from MCP definitions.
    pub(crate) kind: &'static str,
    /// Records the canonical file supplying the entry.
    pub(crate) source: String,
    /// Reports MCP transport when applicable.
    pub(crate) transport: Option<String>,
    /// Reports an actionable validation failure without native values.
    pub(crate) blocked: Option<String>,
    /// Reports colliding selected source names before application.
    pub(crate) conflict: Vec<String>,
}

#[derive(Serialize)]
/// Retains a source revision and the entries the user can explicitly import.
pub(crate) struct NativeImport {
    /// Identifies the canonical source directory or configuration file.
    pub(crate) source: PathBuf,
    /// Detects native source changes between preview and application.
    pub(crate) fingerprint: String,
    /// Identifies the committed preference revision used for conflict inspection.
    pub(crate) revision: u64,
    /// Exposes only provenance and portable import readiness.
    pub(crate) candidate: Vec<ImportCandidate>,
    #[serde(skip)]
    resource: Vec<ImportedResource>,
}

impl NativeImport {
    /// Read native resource definitions without changing provider files or resolving credentials.
    pub(crate) fn read(
        kind: ImportKind,
        source: &Path,
        namespace: &str,
        workspace: &Path,
    ) -> Result<Self> {
        let source = if source.is_absolute() {
            source.to_path_buf()
        } else {
            workspace.join(source)
        };
        let source = dunce::canonicalize(source).context("native import source does not exist")?;
        let mut digest = Sha256::new();
        digest.update(source.to_string_lossy().as_bytes());
        let mut imported = Self {
            source: source.clone(),
            fingerprint: String::new(),
            revision: 0,
            candidate: Vec::new(),
            resource: Vec::new(),
        };
        match kind {
            ImportKind::Skills => {
                ensure!(source.is_dir(), "skill import requires a directory");
                let resource = import_skills(source)?;
                for mut skill in resource {
                    digest.update(skill.source.as_bytes());
                    digest.update(std::fs::read(&skill.source)?);
                    skill.id = identity(namespace, &skill.source, &skill.name);
                    imported.candidate.push(ImportCandidate {
                        id: skill.id.clone(),
                        name: skill.name.clone(),
                        kind: "skill",
                        source: skill.source.clone(),
                        transport: None,
                        blocked: None,
                        conflict: Vec::new(),
                    });
                    imported
                        .resource
                        .push(ImportedResource::Skill { resource: skill });
                }
            }
            ImportKind::Mcp => {
                ensure!(source.is_file(), "MCP import requires a configuration file");
                let content = std::fs::read(&source)?;
                digest.update(&content);
                let document = document(&source, &content)?;
                for (name, (definition, pointer)) in document.definitions(workspace)? {
                    let id = identity(namespace, source.to_string_lossy().as_ref(), &name);
                    let sanitized = sanitize_server(&name, definition, &source, &pointer)
                        .map(|(definition, _)| definition);
                    let (transport, blocked) = match &sanitized {
                        Ok(definition) => (Some(definition.transport.name().to_owned()), None),
                        Err(error) => (None, Some(error.to_string())),
                    };
                    imported.candidate.push(ImportCandidate {
                        id: id.clone(),
                        name: name.clone(),
                        kind: "mcp",
                        source: source.display().to_string(),
                        transport,
                        blocked,
                        conflict: Vec::new(),
                    });
                    if let Ok(definition) = sanitized {
                        imported.resource.push(ImportedResource::Mcp {
                            id,
                            name,
                            source: source.display().to_string(),
                            definition: Box::new(definition),
                        });
                    }
                }
            }
        }
        ensure!(
            !imported.candidate.is_empty(),
            "native source contains no importable resource entries"
        );
        imported.fingerprint = hex::encode(digest.finalize());
        Ok(imported)
    }

    /// Resolve an exact reviewed selection, rejecting blocked, duplicated, or changed source entries.
    pub(crate) fn select(
        &self,
        fingerprint: &str,
        selected: &[String],
    ) -> Result<Vec<ImportedResource>> {
        ensure!(
            self.fingerprint == fingerprint,
            "native import source changed. Refresh its preview before applying"
        );
        ensure!(
            !selected.is_empty(),
            "native import requires an explicit resource selection"
        );
        let mut seen = BTreeSet::new();
        selected
            .iter()
            .map(|id| {
                ensure!(
                    seen.insert(id),
                    "native import selection contains duplicate entries"
                );
                let candidate = self
                    .candidate
                    .iter()
                    .find(|candidate| &candidate.id == id)
                    .context("native import entry no longer exists")?;
                ensure!(
                    candidate.blocked.is_none(),
                    "native import entry is blocked: {}",
                    candidate.name
                );
                ensure!(
                    candidate.conflict.is_empty(),
                    "native import conflicts with selected definitions: {}",
                    candidate.name
                );
                self.resource
                    .iter()
                    .find(|resource| resource.id() == id)
                    .cloned()
                    .context("native import entry cannot be stored")
            })
            .collect()
    }
}

/// Keep native credentials separate from the persisted launch references.
#[derive(Default)]
pub(super) struct NativeValues {
    pub(super) arguments: Vec<String>,
    pub(super) url: Option<String>,
    pub(super) environment: BTreeMap<String, String>,
    pub(super) headers: BTreeMap<String, String>,
}

impl NativeValues {
    /// Revalidate the exact imported server before using credentials from the same snapshot.
    pub(super) fn load(name: &str, definition: &ImportedServer) -> Result<Self> {
        let NativeReference { source, pointer } = &definition.native_definition;
        let document = document(source, &std::fs::read(source)?)?;
        let server = document
            .server(pointer)
            .context("native MCP referenced value no longer exists")?;
        let (current, values) = sanitize_server(name, server, source, pointer)?;
        ensure!(
            &current == definition,
            "native MCP launch structure changed. Import its definition again"
        );
        Ok(values)
    }
}

fn identity(namespace: &str, source: &str, name: &str) -> String {
    let source = path_identity(source);
    format!(
        "import:{}",
        hex::encode(Sha256::digest(
            format!("{namespace}\0{source}\0{name}").as_bytes()
        ))
    )
}

fn path_identity(source: &str) -> String {
    let source = source.replace('\\', "/");
    let source = source.trim_end_matches('/');
    if cfg!(windows) {
        source.to_lowercase()
    } else {
        source.to_owned()
    }
}

/// Retain a native field location without copying its credential into settings.
#[derive(Clone, Deserialize, Serialize, PartialEq)]
pub(super) struct NativeReference {
    source: PathBuf,
    pointer: String,
}

#[derive(Clone, Deserialize, Serialize, PartialEq)]
#[serde(tag = "type", rename_all = "lowercase")]
pub(super) enum ImportedTransport {
    Stdio {
        command: String,
        args: Vec<String>,
        native_args: Vec<NativeReference>,
    },
    Http {
        native_url: NativeReference,
    },
    Sse {
        native_url: NativeReference,
    },
}

impl ImportedTransport {
    /// Get the public transport name shown during import review.
    fn name(&self) -> &'static str {
        match self {
            Self::Stdio { .. } => "stdio",
            Self::Http { .. } => "http",
            Self::Sse { .. } => "sse",
        }
    }
}

/// Store only reviewed launch options and references to native secrets.
#[derive(Clone, Deserialize, Serialize, PartialEq)]
pub(crate) struct ImportedServer {
    #[serde(flatten)]
    pub(super) transport: ImportedTransport,
    pub(super) native_definition: NativeReference,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) tools: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) native_env: Option<BTreeMap<String, NativeReference>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) native_headers: Option<BTreeMap<String, NativeReference>>,
    #[serde(
        default,
        rename = "envVars",
        skip_serializing_if = "BTreeSet::is_empty"
    )]
    pub(super) environment: BTreeSet<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) bearer_token_env_var: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) env_http_headers: Option<BTreeMap<String, String>>,
}

/// Treat a malformed option as a blocked candidate without exposing its value or
/// discarding other valid servers in the same native configuration.
#[derive(Default, Deserialize)]
#[serde(untagged)]
enum NativeField<T> {
    Present(T),
    Invalid(serde::de::IgnoredAny),
    #[default]
    #[serde(skip)]
    Missing,
}

impl<T> NativeField<T> {
    fn optional(self, diagnostic: &'static str) -> Result<Option<T>> {
        match self {
            Self::Present(value) => Ok(Some(value)),
            Self::Missing => Ok(None),
            Self::Invalid(_) => crate::error::bail!(diagnostic),
        }
    }

    fn value(self) -> Option<T> {
        match self {
            Self::Present(value) => Some(value),
            Self::Missing | Self::Invalid(_) => None,
        }
    }
}

type NativeServers = BTreeMap<String, NativeField<NativeServer>>;

#[derive(Default, Deserialize)]
#[serde(default)]
struct NativeDocument {
    #[serde(rename = "mcpServers", alias = "servers")]
    servers: NativeField<NativeServers>,
    mcp_servers: NativeField<NativeServers>,
    projects: NativeField<BTreeMap<String, NativeField<NativeProject>>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct NativeProject {
    #[serde(rename = "mcpServers")]
    servers: NativeField<NativeServers>,
}

impl NativeDocument {
    /// Match the stored pointer without applying workspace overrides a second time.
    fn server(self, pointer: &str) -> Option<NativeField<NativeServer>> {
        let (collection, name) = pointer.rsplit_once('/')?;
        let entries = match collection {
            "/mcpServers" => self.servers,
            "/mcp_servers" => self.mcp_servers,
            _ => {
                let workspace = collection
                    .strip_prefix("/projects/")?
                    .strip_suffix("/mcpServers")?;
                let (_, project) = self
                    .projects
                    .value()?
                    .into_iter()
                    .find(|(path, _)| pointer_key(path) == workspace)?;
                project.value()?.servers
            }
        };
        entries.value()?.remove(name)
    }

    fn definitions(
        self,
        workspace: &Path,
    ) -> Result<BTreeMap<String, (NativeField<NativeServer>, String)>> {
        let mut servers = BTreeMap::new();
        for (key, entries) in [
            ("mcpServers", self.servers),
            ("mcp_servers", self.mcp_servers),
        ] {
            for (name, definition) in entries.value().unwrap_or_default() {
                let pointer = format!("/{key}/{}", pointer_key(&name));
                servers.insert(name, (definition, pointer));
            }
        }
        let workspace = path_identity(workspace.to_string_lossy().as_ref());
        let mut projects = self
            .projects
            .value()
            .unwrap_or_default()
            .into_iter()
            .filter(|(path, _)| path_identity(path) == workspace);
        if let Some((path, project)) = projects.next() {
            ensure!(
                projects.next().is_none(),
                "native MCP source contains ambiguous workspace entries"
            );
            if let Some(entries) = project.value().and_then(|project| project.servers.value()) {
                for (name, definition) in entries {
                    let pointer = format!(
                        "/projects/{}/mcpServers/{}",
                        pointer_key(&path),
                        pointer_key(&name)
                    );
                    servers.insert(name, (definition, pointer));
                }
            }
        }
        Ok(servers)
    }
}

/// Native values live only while checking or launching a definition. Persisted settings
/// refer to their original file locations, including argument and header values.
#[derive(Default, Deserialize)]
#[serde(default)]
struct NativeServer {
    enabled: NativeField<bool>,
    disabled: NativeField<bool>,
    #[serde(rename = "serverUrl")]
    server_url: NativeField<String>,
    #[serde(rename = "type")]
    transport: NativeField<String>,
    command: NativeField<String>,
    args: NativeField<Vec<String>>,
    url: NativeField<String>,
    env: NativeField<BTreeMap<String, NativeField<String>>>,
    headers: NativeField<BTreeMap<String, NativeField<String>>>,
    http_headers: NativeField<BTreeMap<String, NativeField<String>>>,
    #[serde(rename = "envVars")]
    environment: NativeField<Vec<NativeField<String>>>,
    env_vars: NativeField<Vec<NativeField<String>>>,
    bearer_token_env_var: NativeField<String>,
    env_http_headers: NativeField<BTreeMap<String, String>>,
    tools: NativeField<Vec<String>>,
    #[serde(flatten)]
    unsupported: BTreeMap<String, serde::de::IgnoredAny>,
}

/// Validate the provider's native definition before retaining any portable fields.
fn sanitize_server(
    name: &str,
    source: NativeField<NativeServer>,
    file: &Path,
    pointer: &str,
) -> Result<(ImportedServer, NativeValues)> {
    ensure!(
        !name.is_empty()
            && name
                .chars()
                .all(|character| character.is_ascii_alphanumeric() || "-_.:".contains(character)),
        "MCP name is not portable"
    );
    ensure!(
        name != "forge-harness-control",
        "MCP name is reserved by Forge"
    );
    let source = source.value().context("MCP definition must be an object")?;
    for (name, present) in [
        ("enabled", !matches!(source.enabled, NativeField::Missing)),
        ("disabled", !matches!(source.disabled, NativeField::Missing)),
        (
            "serverUrl",
            !matches!(source.server_url, NativeField::Missing),
        ),
    ] {
        ensure!(
            !present,
            "MCP option cannot transfer without changing behavior: {name}"
        );
    }
    ensure!(
        source.unsupported.is_empty(),
        "MCP options cannot transfer without changing behavior: {}",
        source
            .unsupported
            .into_keys()
            .collect::<Vec<_>>()
            .join(", ")
    );
    let tools = source
        .tools
        .optional("MCP tools must be a list of nonempty names")?;
    ensure!(
        tools.iter().flatten().all(|tool| !tool.trim().is_empty()),
        "MCP tools must be a list of nonempty names"
    );
    let mut values = NativeValues {
        url: source.url.value(),
        ..Default::default()
    };
    let transport = source.transport.value();
    let transport = transport.as_deref().unwrap_or(if values.url.is_some() {
        "http"
    } else {
        "stdio"
    });
    let reference = |pointer: String| NativeReference {
        source: file.to_owned(),
        pointer,
    };
    let transport = match transport {
        "stdio" | "local" => {
            let command = source
                .command
                .value()
                .filter(|command| !command.is_empty())
                .context("stdio MCP command missing")?;
            values.arguments = source
                .args
                .optional("MCP arguments must be text")?
                .unwrap_or_default();
            let native_args = values
                .arguments
                .iter()
                .enumerate()
                .map(|(index, _)| reference(format!("{pointer}/args/{index}")))
                .collect();
            ImportedTransport::Stdio {
                command,
                args: Vec::new(),
                native_args,
            }
        }
        "http" | "remote" | "sse" => {
            ensure!(
                values.url.as_ref().is_some_and(|url| !url.is_empty()),
                "HTTP MCP URL missing"
            );
            let native_url = reference(format!("{pointer}/url"));
            if transport == "sse" {
                ImportedTransport::Sse { native_url }
            } else {
                ImportedTransport::Http { native_url }
            }
        }
        _ => crate::error::bail!("MCP transport is not portable"),
    };
    let mut native_env = None;
    let mut native_headers = None;
    for (key, field) in [
        ("env", source.env),
        ("headers", source.headers),
        ("http_headers", source.http_headers),
    ] {
        if let Some(fields) = field.optional("MCP credential fields must be objects")? {
            let (references, credentials) = if key == "env" {
                (&mut native_env, &mut values.environment)
            } else {
                (&mut native_headers, &mut values.headers)
            };
            let references = references.get_or_insert_with(BTreeMap::new);
            for (name, field) in fields {
                let value = field
                    .value()
                    .context("MCP environment and header values must be text")?;
                let location = reference(format!("{pointer}/{key}/{}", pointer_key(&name)));
                references.insert(name.clone(), location);
                credentials.insert(name, value);
            }
        }
    }
    let mut environment = BTreeSet::new();
    for field in [source.environment, source.env_vars] {
        for name in field
            .optional("MCP environment references must be a list")?
            .into_iter()
            .flatten()
        {
            let name = name
                .value()
                .filter(|name| variable_name(name))
                .context("MCP environment reference is invalid")?;
            environment.insert(name);
        }
    }
    let bearer_token_env_var = source
        .bearer_token_env_var
        .optional("MCP bearer token reference is invalid")?;
    ensure!(
        bearer_token_env_var.as_deref().is_none_or(variable_name),
        "MCP bearer token reference is invalid"
    );
    let env_http_headers = source
        .env_http_headers
        .optional("MCP header environment reference is invalid")?;
    ensure!(
        env_http_headers
            .as_ref()
            .is_none_or(|headers| headers.values().all(|name| variable_name(name))),
        "MCP header environment reference is invalid"
    );
    let definition = ImportedServer {
        transport,
        native_definition: reference(pointer.into()),
        native_env,
        native_headers,
        environment,
        tools,
        bearer_token_env_var,
        env_http_headers,
    };
    Ok((definition, values))
}

fn pointer_key(value: &str) -> String {
    value.replace('~', "~0").replace('/', "~1")
}

fn document(source: &Path, content: &[u8]) -> Result<NativeDocument> {
    if source
        .extension()
        .is_some_and(|extension| extension == "toml")
    {
        Ok(
            toml::from_str::<NativeDocument>(std::str::from_utf8(content)?)
                .map_err(crate::error::NativeMcpError::Toml)?,
        )
    } else {
        Ok(serde_json::from_slice(content).map_err(crate::error::NativeMcpError::Json)?)
    }
}

fn variable_name(name: &str) -> bool {
    !name.is_empty()
        && name
            .chars()
            .all(|character| character.is_ascii_alphanumeric() || character == '_')
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Rejected launches have no provider catalog row. Verify their private
    /// diagnostics before the provider sees only the surviving launches.
    #[test]
    fn imported_server_explains_policy_and_command_drift() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let file = directory.path().join("sources.toml");
        std::fs::write(&file, "[mcp_servers.labels]\ncommand = 'printer'\n")?;
        let preview = NativeImport::read(ImportKind::Mcp, &file, "workspace", directory.path())?;
        let server = preview
            .resource
            .into_iter()
            .next()
            .and_then(ImportedResource::into_server)
            .context("missing server")?;
        for (definition, reason) in [
            ("command = 'scanner'", "launch structure changed"),
            (
                "command = 'printer'\ndisabled_tools = ['stamp']",
                "disabled_tools",
            ),
        ] {
            std::fs::write(&file, format!("[mcp_servers.labels]\n{definition}\n"))?;
            let error = server.launch().err().context("accepted a changed import")?;
            assert!(error.to_string().contains(reason), "{error:#}");
        }
        Ok(())
    }

    #[test]
    fn invalid_document_retains_parser_error_without_exposing_native_secrets() {
        for (name, content) in [
            ("servers.toml", "token = 'private-value"),
            ("servers.json", "{\"token\": \"private-value"),
        ] {
            let Err(error) = document(Path::new(name), content.as_bytes()) else {
                panic!("invalid native document was accepted");
            };
            assert!(error.chain().any(|cause| if name.ends_with(".toml") {
                cause.is::<toml::de::Error>()
            } else {
                cause.is::<serde_json::Error>()
            }));
            for message in [format!("{error:#}"), format!("{error:?}")] {
                assert!(message.contains("native MCP"));
                assert!(!message.contains("private-value"));
            }
        }
    }
}
