//! Decode and redact native tool arguments for normalized display titles.

use forge_provider_api::tool::ToolSemantics;
use forge_provider_api::{ProviderChangeKind, ProviderFileChange};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::Value;

#[derive(Deserialize)]
#[serde(untagged)]
enum ReadPath<'a> {
    Direct {
        path: &'a str,
    },
    File {
        file_path: &'a str,
    },
    FilePath {
        #[serde(rename = "filePath")]
        path: &'a str,
    },
    Absolute {
        absolute_path: &'a str,
    },
    AbsolutePath {
        #[serde(rename = "AbsolutePath")]
        path: &'a str,
    },
    Target {
        #[serde(rename = "TargetFile")]
        path: &'a str,
    },
}

impl<'a> ReadPath<'a> {
    fn path(self) -> &'a str {
        match self {
            Self::Direct { path }
            | Self::File { file_path: path }
            | Self::FilePath { path }
            | Self::Absolute {
                absolute_path: path,
            }
            | Self::AbsolutePath { path }
            | Self::Target { path } => path,
        }
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Locations<'a> {
    Reported {
        #[serde(borrow)]
        locations: Vec<Location<'a>>,
    },
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Location<'a> {
    File { path: &'a str },
    Unsupported(IgnoredAny),
}

/// Keep reported locations separate from the primary path so each can be absent independently.
#[derive(Default)]
pub struct ReadArguments<'a> {
    pub path: Option<&'a str>,
    pub locations: Vec<&'a str>,
}

impl<'a> ReadArguments<'a> {
    pub fn decode(input: impl serde::Deserializer<'a> + Copy) -> Self {
        let path = ReadPath::deserialize(input).ok().map(ReadPath::path);
        let locations = Locations::deserialize(input)
            .ok()
            .into_iter()
            .flat_map(|Locations::Reported { locations }| locations)
            .filter_map(|location| match location {
                Location::File { path } => Some(path),
                Location::Unsupported(_) => None,
            })
            .collect();
        Self { path, locations }
    }
}

/// Get a tool's bare lowercase name from a native name such as `functions.exec_command(…)`.
pub fn tool_name(native: &str) -> String {
    let name = native.split('(').next().unwrap_or(native).trim();
    name.rsplit('.').next().unwrap_or(name).to_ascii_lowercase()
}

/// Get the directory that a tool call names in its arguments.
pub fn working_directory(arguments: &Value) -> Option<String> {
    text_argument(arguments, &["cwd", "workdir"])
}

/// Recognize a shell command by its [`tool_name`] and the argument names that providers use.
///
/// `command_title` is the title of a call that the provider itself reported as a command. Such a
/// call is a command whatever its name, and its title is the command when no argument holds one.
pub fn command_tool(
    name: &str,
    arguments: &Value,
    command_title: Option<&str>,
) -> Option<ToolSemantics> {
    let shell_tool = matches!(
        name,
        "bash" | "powershell" | "shell" | "exec_command" | "run_shell_command"
    );
    if command_title.is_none() && !shell_tool {
        return None;
    }
    let text = text_argument(arguments, &["command", "cmd", "commandLine", "CommandLine"])
        .or_else(|| command_title.map(str::to_owned))?;
    let shell = text_argument(arguments, &["shell"])
        .or_else(|| matches!(name, "bash" | "powershell").then(|| name.to_owned()));
    Some(ToolSemantics::Command {
        text,
        shell,
        directory: working_directory(arguments),
    })
}

fn text_argument(arguments: &Value, names: &[&str]) -> Option<String> {
    names
        .iter()
        .find_map(|name| arguments.get(name)?.as_str())
        .map(str::to_owned)
}

/// Recognize a native read tool by its normalized lowercase name.
///
/// Returns the read's semantics and, when it names any path, its display title: `Read` followed
/// by each path, relative to `workspace` when inside it and as reported otherwise. Native titles
/// such as `view({"path":"C:\\…"})` repeat the arguments as escaped JSON, so every adapter titles
/// reads here instead.
pub fn read_tool(
    name: &str,
    arguments: ReadArguments<'_>,
    directory: Option<String>,
    workspace: &str,
) -> Option<(Option<String>, ToolSemantics)> {
    if !is_read_tool(name) {
        return None;
    }
    Some(read_paths(arguments, [], directory, workspace))
}

/// Recognize read tool names independently of the provider's argument representation.
pub fn is_read_tool(name: &str) -> bool {
    matches!(
        name,
        "read" | "read_file" | "readfile" | "view" | "view_file" | "viewfile"
    )
}

/// Build a read descriptor from native file locations and recognized argument paths.
pub fn read_paths<'location>(
    arguments: ReadArguments<'location>,
    native_locations: impl IntoIterator<Item = &'location str>,
    directory: Option<String>,
    workspace: &str,
) -> (Option<String>, ToolSemantics) {
    let mut seen = std::collections::HashSet::new();
    let paths = arguments
        .path
        .into_iter()
        .chain(arguments.locations)
        .chain(native_locations)
        .filter(|path| !path.is_empty() && seen.insert(*path))
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let title = (!paths.is_empty()).then(|| {
        let shown = paths
            .iter()
            .map(|path| workspace_relative(path, workspace).unwrap_or_else(|| path.clone()))
            .collect::<Vec<_>>();
        format!("Read {}", shown.join(", "))
    });
    (title, ToolSemantics::Read { paths, directory })
}

/// Express a reported path relative to the workspace, with `/` separators, when it is inside.
///
/// Copilot sometimes drops the leading `/` of a workspace path in Git headers, so a path that
/// starts with the workspace minus that slash also counts as inside.
pub fn workspace_relative(path: &str, workspace: &str) -> Option<String> {
    let path = display_path(path);
    let workspace = display_path(workspace);
    let workspace = workspace.trim_end_matches('/');
    if workspace.is_empty() || path.split('/').any(|component| component == "..") {
        return None;
    }
    let windows = workspace.as_bytes().get(1) == Some(&b':') || workspace.starts_with("//");
    [workspace, workspace.trim_start_matches('/')]
        .into_iter()
        .filter(|prefix| !windows || *prefix == workspace)
        .find_map(|prefix| {
            let suffix = if windows {
                let (path_prefix, suffix) = path.split_at_checked(prefix.len())?;
                path_prefix.eq_ignore_ascii_case(prefix).then_some(suffix)
            } else {
                path.strip_prefix(prefix)
            };
            suffix
                .and_then(|suffix| suffix.strip_prefix('/'))
                .map(str::to_owned)
        })
}

/// Describe one file edit as a unified diff that stops refining matches at `deadline`.
///
/// `before` is absent for a new file. A `deleted` file keeps no path on the new side.
pub fn file_change(
    path: &str,
    before: Option<&str>,
    after: &str,
    deleted: bool,
    deadline: std::time::Instant,
) -> ProviderFileChange {
    let kind = match before {
        None => ProviderChangeKind::Add,
        Some(_) if deleted => ProviderChangeKind::Delete,
        Some(_) => ProviderChangeKind::Update,
    };
    let missing_on = |side| if kind == side { "/dev/null" } else { path };
    let diff = similar::TextDiff::configure()
        .deadline(deadline)
        .diff_lines(before.unwrap_or_default(), after)
        .unified_diff()
        .context_radius(3)
        .header(
            missing_on(ProviderChangeKind::Add),
            missing_on(ProviderChangeKind::Delete),
        )
        .to_string();
    ProviderFileChange {
        path: path.into(),
        move_path: None,
        kind,
        diff,
    }
}

/// Normalize Windows separator and verbatim spellings for display comparison.
fn display_path(path: &str) -> String {
    let path = path.replace('\\', "/");
    if let Some(suffix) = path.strip_prefix("//?/UNC/") {
        format!("//{suffix}")
    } else if let Some(suffix) = path.strip_prefix("//?/") {
        suffix.to_owned()
    } else {
        path
    }
}

/// Format native arguments after decoding and redacting credential fields.
/// Reject empty names and invalid encoded JSON.
pub fn call_title(name: &str, arguments: &Value) -> Option<String> {
    let name = name.split_whitespace().collect::<Vec<_>>().join(" ");
    if name.is_empty() {
        return None;
    }
    let mut arguments = match arguments {
        Value::String(encoded) => serde_json::from_str(encoded).ok()?,
        arguments => arguments.clone(),
    };
    redact_arguments(&mut arguments);
    arguments.sort_all_objects();
    Some(format!(
        "{name}({})",
        serde_json::to_string(&arguments).ok()?
    ))
}

/// Redact credentials recursively before displaying native tool arguments.
fn redact_arguments(value: &mut Value) {
    match value {
        Value::Array(values) => values.iter_mut().for_each(redact_arguments),
        Value::Object(fields) => {
            for (key, argument) in fields {
                if sensitive_argument(key) {
                    *argument = Value::String("[REDACTED]".into());
                } else {
                    redact_arguments(argument);
                }
            }
        }
        _ => {}
    }
}

/// Recognize credential-bearing native argument names.
fn sensitive_argument(key: &str) -> bool {
    matches!(
        key.to_ascii_lowercase().replace(['-', '_'], "").as_str(),
        "token"
            | "apikey"
            | "key"
            | "secret"
            | "password"
            | "passphrase"
            | "authorization"
            | "bearer"
            | "cookie"
            | "session"
            | "credential"
            | "accesstoken"
            | "refreshtoken"
            | "clientsecret"
            | "privatekey"
    )
}
