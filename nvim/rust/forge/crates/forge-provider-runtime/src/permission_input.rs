use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::PermissionTarget;
use forge_shell::shell::CommandShell;
use serde::{Deserialize, de::IgnoredAny};
use serde_json::Value;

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

pub fn provider_shell(params: &Value) -> Option<CommandShell> {
    let executable = match Shell::deserialize(params).ok()? {
        Shell::Explicit {
            shell: Field::Present(name),
        }
        | Shell::Executable { shell_path: name } => name,
        Shell::Explicit { .. } => return None,
    };
    Some(CommandShell::from_executable(&executable))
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

pub fn provider_path(params: &Value) -> Option<String> {
    let path = match FileArgument::deserialize(params).ok()? {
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
    fn target(self, params: &Value) -> PermissionTarget {
        match self {
            Self::Read | Self::Search => PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            Self::Edit | Self::Delete | Self::Move => PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            Self::Execute {
                raw_input: CommandInput::Text(command) | CommandInput::Command { command },
            } if !command.trim().is_empty() => PermissionTarget::Command {
                command,
                shell: provider_shell(params),
            },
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
pub fn normalize_permission_payload(params: &Value) -> Vec<PermissionTarget> {
    let (files, network) = match PermissionRequest::deserialize(params) {
        Ok(PermissionRequest::Tool {
            call: Field::Present(call),
        }) => return vec![call.target(params)],
        Ok(PermissionRequest::Access {
            permissions: Permissions::Access { files, network },
        }) => (files, network),
        _ => return vec![PermissionTarget::Unknown],
    };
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
