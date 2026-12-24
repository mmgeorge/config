use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::PermissionTarget;
use forge_shell::shell::CommandShell;
use serde::{Deserialize, de::IgnoredAny};

/// Retain malformed permission input while allowing callers to keep conservative targets.
#[derive(Debug, thiserror::Error)]
#[error("provider permission data could not be decoded")]
pub struct PermissionInputError(#[source] Box<dyn std::error::Error + Send + Sync>);

impl PermissionInputError {
    fn new(source: impl std::error::Error + Send + Sync + 'static) -> Self {
        Self(Box::new(source))
    }
}
/// Project independent path, shell and permission evidence from one native request.
/// Each untagged input form reads named fields only, so positional arrays cannot authorize work.
#[derive(Default, Deserialize)]
pub struct PermissionInput {
    #[serde(flatten)]
    shell: Option<Shell>,
    #[serde(flatten)]
    file: Option<FileArgument>,
    #[serde(flatten)]
    request: Option<PermissionRequest>,
}

impl PermissionInput {
    pub fn shell(&self) -> Option<CommandShell> {
        let executable = match self.shell.as_ref()? {
            Shell::Explicit {
                shell: Field::Present(name),
            }
            | Shell::Executable { shell_path: name } => name,
            Shell::Explicit { .. } => return None,
        };
        Some(CommandShell::from_executable(executable))
    }

    pub fn path(self) -> Option<String> {
        let path = match self.file? {
            FileArgument::Path { path }
            | FileArgument::Name { name: path }
            | FileArgument::FileName { file_name: path }
            | FileArgument::Location { location: path }
            | FileArgument::FilePath { file_path: path }
            | FileArgument::File {
                file: NestedFile::Location { path },
            } => path,
        };
        (!path.trim().is_empty()).then_some(path)
    }

    pub fn targets(self) -> Vec<PermissionTarget> {
        let shell = self.shell();
        match self.request {
            Some(PermissionRequest::Tool {
                call: Field::Present(call),
            }) => vec![call.target(shell)],
            Some(PermissionRequest::Access {
                permissions: Permissions::Access { files, network },
            }) => access_targets(files, network),
            _ => vec![PermissionTarget::Unknown],
        }
    }
}

/// An explicit invalid operation must survive alongside valid targets.
#[derive(Default, Deserialize)]
#[serde(untagged)]
enum Field<T> {
    Present(T),
    Invalid(IgnoredAny),
    #[serde(skip)]
    #[default]
    Missing,
}

// Untagged struct variants require named fields. Positional arrays must never
// supply a command, path, or network host as authorization evidence.
#[derive(Deserialize)]
#[serde(untagged)]
enum Shell {
    Explicit {
        shell: Field<String>,
    },
    Executable {
        #[serde(rename = "shellPath")]
        shell_path: String,
    },
}

pub fn provider_shell<'de, Deserializer>(
    params: Deserializer,
) -> Result<Option<CommandShell>, PermissionInputError>
where
    Deserializer: serde::Deserializer<'de>,
    Deserializer::Error: Send + Sync + 'static,
{
    PermissionInput::deserialize(params)
        .map(|input| input.shell())
        .map_err(PermissionInputError::new)
}

#[derive(Deserialize)]
#[serde(untagged)]
enum FileArgument {
    Path {
        path: String,
    },
    Name {
        #[serde(rename = "fileName")]
        name: String,
    },
    FileName {
        file_name: String,
    },
    Location {
        #[serde(rename = "filePath")]
        location: String,
    },
    FilePath {
        file_path: String,
    },
    File {
        file: NestedFile,
    },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum NestedFile {
    Location { path: String },
}

pub fn provider_path<'de, Deserializer>(
    params: Deserializer,
) -> Result<Option<String>, PermissionInputError>
where
    Deserializer: serde::Deserializer<'de>,
    Deserializer::Error: Send + Sync + 'static,
{
    PermissionInput::deserialize(params)
        .map(PermissionInput::path)
        .map_err(PermissionInputError::new)
}

#[derive(Deserialize)]
#[serde(untagged)]
enum PermissionRequest {
    Tool {
        #[serde(rename = "toolCall")]
        call: Field<ToolCall>,
    },
    Access {
        permissions: Permissions,
    },
}

#[derive(Deserialize)]
#[serde(
    tag = "kind",
    rename_all = "lowercase",
    rename_all_fields = "camelCase"
)]
enum ToolCall {
    Read,
    Search,
    Edit,
    Delete,
    Move,
    Execute { raw_input: CommandInput },
    Fetch { raw_input: NetworkInput },
    Mcp { raw_input: McpInput },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum CommandInput {
    Text(String),
    Command { command: String },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum NetworkInput {
    Fetch { url: String },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum McpInput {
    Tool {
        #[serde(rename = "serverName")]
        server: String,
        #[serde(rename = "toolName")]
        tool: String,
    },
}

impl ToolCall {
    fn target(self, shell: Option<CommandShell>) -> PermissionTarget {
        match self {
            Self::Read | Self::Search => PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            Self::Edit | Self::Delete | Self::Move => PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            Self::Execute {
                raw_input: CommandInput::Text(command) | CommandInput::Command { command },
            } if !command.trim().is_empty() => PermissionTarget::Command { command, shell },
            Self::Fetch {
                raw_input: NetworkInput::Fetch { url },
            } if !url.trim().is_empty() => PermissionTarget::Network { target: url },
            Self::Mcp {
                raw_input: McpInput::Tool { server, tool },
            } if !server.is_empty() && !tool.is_empty() => PermissionTarget::Mcp {
                target: format!("{server}/{tool}"),
            },
            _ => PermissionTarget::Unknown,
        }
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Permissions {
    Access {
        #[serde(default, rename = "fileSystem")]
        files: Field<FileSystem>,
        network: Option<Network>,
    },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum FileSystem {
    Paths {
        #[serde(default)]
        read: Field<Vec<Field<String>>>,
        #[serde(default)]
        write: Field<Vec<Field<String>>>,
    },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Network {
    Enabled(bool),
    Host { host: String },
    Invalid(IgnoredAny),
}

/// Decode structured operation fields without using display text as authorization evidence.
pub fn normalize_permission_payload<'de, Deserializer>(
    params: Deserializer,
) -> Result<Vec<PermissionTarget>, PermissionInputError>
where
    Deserializer: serde::Deserializer<'de>,
    Deserializer::Error: Send + Sync + 'static,
{
    PermissionInput::deserialize(params)
        .map(PermissionInput::targets)
        .map_err(PermissionInputError::new)
}

fn access_targets(files: Field<FileSystem>, network: Option<Network>) -> Vec<PermissionTarget> {
    let mut targets = Vec::new();
    if let Field::Present(FileSystem::Paths { read, write }) = files {
        for (operation, paths) in [
            (DirectoryOperation::Read, read),
            (DirectoryOperation::Write, write),
        ] {
            match paths {
                Field::Missing => {}
                Field::Invalid(_) => targets.push(PermissionTarget::Unknown),
                Field::Present(paths) => targets.extend(paths.into_iter().map(|path| match path {
                    Field::Present(path) if !path.trim().is_empty() => match operation {
                        DirectoryOperation::Read => PermissionTarget::Read { path },
                        DirectoryOperation::Write => PermissionTarget::Write { path },
                    },
                    _ => PermissionTarget::Unknown,
                })),
            }
        }
    }
    match network {
        None | Some(Network::Enabled(false)) => {}
        Some(Network::Enabled(true)) => {
            targets.push(PermissionTarget::Network { target: "*".into() })
        }
        Some(Network::Host { host }) if !host.trim().is_empty() => {
            targets.push(PermissionTarget::Network { target: host })
        }
        _ => targets.push(PermissionTarget::Unknown),
    }
    if targets.is_empty() {
        targets.push(PermissionTarget::Unknown);
    }
    targets
}
