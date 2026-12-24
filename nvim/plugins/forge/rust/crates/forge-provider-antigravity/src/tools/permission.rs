use super::{command_arguments, decode_arguments, is_command_name};
use crate::AcpKind as ProviderKind;
use crate::events as wire;
use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{PermissionRequest, PermissionSubject, PermissionTarget};
use serde::Deserialize;
use serde_json::Value;
use std::collections::{BTreeSet, HashSet};

/// Reject incomplete or contradictory permission evidence from an ACP tool.
#[derive(Debug, thiserror::Error)]
pub(crate) enum PermissionError {
    #[error("{0}")]
    Invalid(&'static str),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error(transparent)]
    CommandArguments(#[from] super::CommandArgumentsError),
    #[error("ACP tool metadata must be an object: {0}")]
    ToolMetadata(#[source] crate::events::InvalidEvidenceError),
    #[error("ACP tool locations must be an array: {0}")]
    ToolLocations(#[source] crate::events::InvalidEvidenceError),
    #[error("ACP tool content must be an array: {0}")]
    ToolContent(#[source] crate::events::InvalidEvidenceError),
}

/// Name of the MCP server through which Harness exposes its own control tools.
pub(crate) const HOST_TOOL_SERVER: &str = "forge-harness-control";

#[derive(Deserialize)]
struct Network<'a> {
    url: Option<&'a str>,
}

#[derive(Deserialize)]
struct Search<'a> {
    query: &'a str,
}

#[derive(Deserialize)]
#[serde(rename_all = "PascalCase")]
struct WrappedTool<'a> {
    server_name: &'a str,
    tool_name: &'a str,
}

#[derive(Deserialize)]
struct ArgumentLocation<'a> {
    path: &'a str,
}

/// Distinct aliases can coexist. Never drop a path by decoding one alias over another.
#[derive(Deserialize, Default)]
struct FileArguments<'a> {
    file_path: Option<&'a str>,
    #[serde(rename = "filePath")]
    camel_file_path: Option<&'a str>,
    path: Option<&'a str>,
    absolute_path: Option<&'a str>,
    #[serde(rename = "AbsolutePath")]
    native_absolute_path: Option<&'a str>,
    #[serde(rename = "TargetFile")]
    target_file: Option<&'a str>,
    #[serde(borrow)]
    locations: Option<Vec<ArgumentLocation<'a>>>,
}

#[derive(Deserialize, Default)]
struct MoveArguments<'a> {
    source_path: Option<&'a str>,
    #[serde(rename = "sourcePath")]
    camel_source_path: Option<&'a str>,
    #[serde(rename = "SourcePath")]
    native_source_path: Option<&'a str>,
    destination_path: Option<&'a str>,
    #[serde(rename = "destinationPath")]
    camel_destination_path: Option<&'a str>,
    #[serde(rename = "DestinationPath")]
    native_destination_path: Option<&'a str>,
}

/// The two native actions Harness can honor without delegating persistence to the agent.
pub(crate) struct OncePermissionOptions<'request> {
    pub(crate) allow: &'request str,
    pub(crate) reject: &'request str,
}

impl<'request> OncePermissionOptions<'request> {
    /// Validate the offered choices before Harness can commit either decision.
    pub(crate) fn parse(options: &'request [wire::PermissionOption]) -> Option<Self> {
        let mut allow = None;
        let mut reject = None;
        let mut ids = HashSet::new();
        for option in options {
            let id = option.option_id.as_str();
            if id.trim().is_empty() {
                return None;
            }
            if !ids.insert(id) {
                return None;
            }
            let slot = match option.kind.as_str() {
                "allow_once" => &mut allow,
                "reject_once" => &mut reject,
                _ => continue,
            };
            if slot.replace(id).is_some() {
                return None;
            }
        }
        Some(Self {
            allow: allow?,
            reject: reject?,
        })
    }
}

/// The file authority that the native descriptor must establish.
#[derive(Clone, Copy, PartialEq, Eq)]
enum FileOperation {
    Read,
    Write,
    Move,
}

/// Encode a one-time choice or cancel without granting authority.
pub(crate) fn permission_reply(
    selection: Option<&str>,
) -> agent_client_protocol::v1::schema::RequestPermissionResponse {
    use agent_client_protocol::v1::schema::{
        RequestPermissionOutcome, RequestPermissionResponse, SelectedPermissionOutcome,
    };
    let outcome = match selection {
        Some(id) => {
            RequestPermissionOutcome::Selected(SelectedPermissionOutcome::new(id.to_owned()))
        }
        None => RequestPermissionOutcome::Cancelled,
    };
    RequestPermissionResponse::new(outcome)
}

/// Resolve a complete ACP tool snapshot into shared permission targets.
///
/// `subject` names the host tool item the session admitted for this tool call, which only the
/// session can resolve.
pub fn permission_request(
    kind: ProviderKind,
    tool: &wire::Tool,
    subject: PermissionSubject,
    server_names: &[String],
) -> Result<PermissionRequest, PermissionError> {
    let input = decode_arguments(&tool.raw_input);
    let programmatic_name = tool.name.as_deref().filter(|name| !name.trim().is_empty());
    let name = programmatic_name.or_else(|| {
        tool.title
            .as_deref()
            .filter(|title| !title.trim().is_empty())
    });
    let operation = tool.kind.as_deref();
    let target_list = if let Some(target) = bundled_mcp_target(tool, &input, server_names)? {
        vec![target]
    } else if operation == Some("fetch") {
        vec![PermissionTarget::Network {
            target: Network::deserialize(input.as_ref())
                .ok()
                .and_then(|network| network.url)
                .unwrap_or("*")
                .into(),
        }]
    } else if let Some(operation) = file_operation(operation, programmatic_name)? {
        if name.is_some_and(is_command_name) {
            return Err(PermissionError::Invalid(
                "ACP command name conflicts with file operation semantics",
            ));
        }
        file_targets(tool, &input, operation)?
    } else if let Some((command, shell)) = command_arguments(&input, name.unwrap_or_default())? {
        vec![PermissionTarget::Command {
            command: command.into(),
            shell,
        }]
    } else if operation == Some("execute") || name.is_some_and(is_command_name) {
        return Err(PermissionError::Invalid(
            "ACP command permission omitted the command",
        ));
    } else {
        if !file_paths(tool, &input)?.is_empty() {
            return Err(PermissionError::Invalid(
                "ACP file permission omitted known read/write operation semantics",
            ));
        }
        native_tool_targets(name, &input, server_names)
    };
    Ok(PermissionRequest {
        id: uuid::Uuid::new_v4().to_string(),
        provider: kind.id(),
        subject,
        reason: None,
        target_list,
    })
}

/// Resolve native MCP identities against the servers launched for this binding.
fn bundled_mcp_target(
    tool: &wire::Tool,
    input: &Value,
    server_names: &[String],
) -> Result<Option<PermissionTarget>, PermissionError> {
    let metadata = tool
        .meta
        .as_ref()
        .map(wire::Reported::checked)
        .transpose()
        .map_err(PermissionError::ToolMetadata)?;
    let name = tool.name.as_deref();
    if name.is_some_and(|name| name.trim().is_empty()) {
        return Err(PermissionError::Invalid("ACP tool name is invalid"));
    }
    let structured = metadata
        .and_then(|metadata| metadata.mcp.as_ref().and_then(Option::as_ref))
        .map(|identity| {
            if identity.server.trim().is_empty() {
                return Err(PermissionError::Invalid("ACP MCP server is missing"));
            }
            if identity.tool.trim().is_empty() {
                return Err(PermissionError::Invalid("ACP MCP tool is missing"));
            }
            Ok((identity.server.as_str(), identity.tool.as_str()))
        })
        .transpose()?;
    let bundled = if name == Some("call_mcp_tool") {
        let wrapped = WrappedTool::deserialize(input)?;
        if wrapped.server_name.trim().is_empty() {
            return Err(PermissionError::Invalid("ACP MCP server is missing"));
        }
        if wrapped.tool_name.trim().is_empty() {
            return Err(PermissionError::Invalid("ACP MCP tool is missing"));
        }
        Some((wrapped.server_name, wrapped.tool_name))
    } else {
        name.and_then(|name| name.strip_prefix("mcp_"))
            .map(|name| {
                let mut matches = server_names.iter().filter_map(|server| {
                    let name = name.strip_prefix(server.as_str())?.strip_prefix('_')?;
                    (!name.trim().is_empty()).then_some((server.as_str(), name))
                });
                match (matches.next(), matches.next()) {
                    (Some(identity), None) => Ok(identity),
                    _ => Err(PermissionError::Invalid(
                        "ACP MCP tool name does not resolve to one launched server",
                    )),
                }
            })
            .transpose()?
    };
    if let (Some(structured), Some(_)) = (structured, name)
        && Some(structured) != bundled
    {
        return Err(PermissionError::Invalid(
            "ACP MCP name conflicts with its structured identity",
        ));
    }
    let Some((server, name)) = structured.or(bundled) else {
        return Ok(None);
    };
    if !server_names.iter().any(|launched| launched == server) {
        return Err(PermissionError::Invalid("ACP MCP server was not launched"));
    }
    Ok(Some(if server == HOST_TOOL_SERVER {
        PermissionTarget::HostTool { name: name.into() }
    } else {
        PermissionTarget::Mcp {
            target: format!("{server}/{name}"),
        }
    }))
}

/// Recognize file authority from the native kind or a known bundled operation name.
fn file_operation(
    kind: Option<&str>,
    name: Option<&str>,
) -> Result<Option<FileOperation>, PermissionError> {
    let named = match name {
        Some("read_file") => Some(FileOperation::Read),
        Some("edit_file" | "write_file" | "delete_file") => Some(FileOperation::Write),
        Some("move_file") => Some(FileOperation::Move),
        _ => None,
    };
    let reported = match kind {
        Some("read" | "search") => Some(FileOperation::Read),
        Some("edit" | "delete") => Some(FileOperation::Write),
        Some("move") => Some(FileOperation::Move),
        None | Some("other") => return Ok(named),
        _ => None,
    };
    if !(named.is_none() || named == reported) {
        return Err(PermissionError::Invalid(
            "ACP file name conflicts with its reported operation",
        ));
    }
    Ok(reported)
}

/// Require both move operands and authorize every reported path.
fn file_targets(
    tool: &wire::Tool,
    input: &Value,
    operation: FileOperation,
) -> Result<Vec<PermissionTarget>, PermissionError> {
    if !(input.is_null() || input.is_object()) {
        return Err(PermissionError::Invalid(
            "ACP file operation arguments must be an object",
        ));
    }
    let arguments = Option::<FileArguments>::deserialize(input)?.unwrap_or_default();
    let mut paths = reported_paths(tool, &arguments)?;
    if matches!(operation, FileOperation::Move) {
        let endpoints = Option::<MoveArguments>::deserialize(input)?.unwrap_or_default();
        let source = path_fields([
            endpoints.source_path,
            endpoints.camel_source_path,
            endpoints.native_source_path,
        ])?;
        let destination = path_fields([
            endpoints.destination_path,
            endpoints.camel_destination_path,
            endpoints.native_destination_path,
        ])?;
        if source.is_empty() && destination.is_empty() {
            if paths.len() < 2 {
                return Err(PermissionError::Invalid(
                    "ACP move omitted one or both endpoints",
                ));
            }
        } else {
            if source.is_empty() || destination.is_empty() {
                return Err(PermissionError::Invalid(
                    "ACP move omitted one or both endpoints",
                ));
            }
            paths.extend(source);
            paths.extend(destination);
        }
    }
    paths.extend(argument_paths(&arguments)?);
    let write = matches!(operation, FileOperation::Write | FileOperation::Move);
    if paths.is_empty() {
        return Ok(vec![PermissionTarget::UnknownFile {
            operation: if write {
                DirectoryOperation::Write
            } else {
                DirectoryOperation::Read
            },
        }]);
    }
    Ok(paths
        .into_iter()
        .map(|path| {
            if write {
                PermissionTarget::Write { path: path.into() }
            } else {
                PermissionTarget::Read { path: path.into() }
            }
        })
        .collect())
}

/// Collect path arguments and every protocol location and diff.
fn file_paths<'tool>(
    tool: &'tool wire::Tool,
    input: &'tool Value,
) -> Result<BTreeSet<&'tool str>, PermissionError> {
    let arguments = if input.is_object() {
        FileArguments::deserialize(input)?
    } else {
        FileArguments::default()
    };
    let mut paths = reported_paths(tool, &arguments)?;
    paths.extend(argument_paths(&arguments)?);
    Ok(paths)
}

/// Collect location and diff paths from well-formed collections only.
fn reported_paths<'tool>(
    tool: &'tool wire::Tool,
    input: &FileArguments<'tool>,
) -> Result<BTreeSet<&'tool str>, PermissionError> {
    let mut paths = BTreeSet::new();
    for location in tool.locations.iter().map(wire::Reported::checked) {
        for row in location.map_err(PermissionError::ToolLocations)? {
            let row = row.checked().map_err(PermissionError::ToolLocations)?;
            paths.insert(nonempty_path(&row.path)?);
        }
    }
    for location in input.locations.iter().flatten() {
        paths.insert(nonempty_path(location.path)?);
    }
    for content in tool.content.iter().map(wire::Reported::checked) {
        for row in content.map_err(PermissionError::ToolContent)? {
            if let wire::Block::Diff { path, .. } =
                row.checked().map_err(PermissionError::ToolContent)?
            {
                paths.insert(nonempty_path(path)?);
            }
        }
    }
    Ok(paths)
}

/// Reject whitespace paths without rewriting a valid path.
fn nonempty_path(path: &str) -> Result<&str, PermissionError> {
    if path.trim().is_empty() {
        return Err(PermissionError::Invalid("ACP tool path is empty"));
    }
    Ok(path)
}

/// Collect every supplied argument alias and reject malformed paths.
fn argument_paths<'a>(fields: &FileArguments<'a>) -> Result<BTreeSet<&'a str>, PermissionError> {
    path_fields([
        fields.file_path,
        fields.camel_file_path,
        fields.path,
        fields.absolute_path,
        fields.native_absolute_path,
        fields.target_file,
    ])
}

fn path_fields<const N: usize>(
    paths: [Option<&str>; N],
) -> Result<BTreeSet<&str>, PermissionError> {
    paths.into_iter().flatten().map(nonempty_path).collect()
}

/// Normalize a native tool that carries no file, command, network, or MCP target.
///
/// Agents ask permission for their own tools, such as a tool search. Denying them as unknown
/// operations silently blocks Harness workflows, because the agent discovers deferred Harness
/// control tools through that search. A search limited to the mounted Forge catalog follows the
/// host endpoint route; any other native tool asks under its native name.
fn native_tool_targets(
    name: Option<&str>,
    input: &Value,
    server_names: &[String],
) -> Vec<PermissionTarget> {
    let Some(name) = name.map(str::trim) else {
        return vec![PermissionTarget::Unknown];
    };
    if (name.eq_ignore_ascii_case("ToolSearch") || name.eq_ignore_ascii_case("tool_search"))
        && server_names.iter().any(|server| server == HOST_TOOL_SERVER)
        && let Some(host_tools) = Search::deserialize(input)
            .ok()
            .map(|search| search.query)
            .and_then(|query| query.trim().strip_prefix("select:"))
            .and_then(|selection| {
                selection
                    .split(',')
                    .map(|selected| {
                        selected
                            .trim()
                            .strip_prefix("mcp__")
                            .and_then(|name| name.strip_prefix(HOST_TOOL_SERVER))
                            .and_then(|name| name.strip_prefix("__"))
                            .filter(|name| !name.is_empty())
                    })
                    .collect::<Option<Vec<_>>>()
            })
            .filter(|host_tools| !host_tools.is_empty())
    {
        return host_tools
            .into_iter()
            .map(|name| PermissionTarget::HostTool { name: name.into() })
            .collect();
    }
    vec![PermissionTarget::Tool {
        target: name.to_owned(),
    }]
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde::Serialize;
    use serde_json::to_value;

    #[derive(Serialize)]
    struct PathArgument<'a> {
        path: &'a str,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Move<'a> {
        source_path: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        destination_path: Option<&'a str>,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "PascalCase")]
    struct Wrapped<'a> {
        server_name: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        tool_name: Option<&'a str>,
    }

    fn metadata(server: &str, tool: &str) -> Option<wire::Reported<wire::ToolMetadata>> {
        Some(wire::Reported::Valid(wire::ToolMetadata {
            mcp: Some(Some(wire::Identity {
                server: server.into(),
                tool: tool.into(),
                ..Default::default()
            })),
            ..Default::default()
        }))
    }

    fn move_tool(destination_path: Option<&str>) -> wire::Tool {
        let mut tool = wire::Tool::default();
        tool.kind = Some("move".into());
        tool.raw_input = to_value(Move {
            source_path: "before.txt",
            destination_path,
        })
        .unwrap();
        tool
    }

    fn named_tool(name: &str) -> wire::Tool {
        let mut tool = wire::Tool::default();
        tool.name = Some(name.into());
        tool.kind = Some("other".into());
        tool
    }

    fn file_tool(kind: Option<&str>) -> wire::Tool {
        let mut tool = wire::Tool::default();
        tool.raw_input = to_value(PathArgument { path: "file" }).unwrap();
        tool.kind = kind.map(str::to_owned);
        tool
    }

    #[test]
    fn includes_every_location_and_diff_path_and_rejects_partial_targets()
    -> Result<(), Box<dyn std::error::Error>> {
        let mut tool = file_tool(Some("move"));
        tool.locations = Some(wire::Reported::Valid(vec![wire::Reported::Valid(
            wire::Location {
                path: "before.rs".into(),
                ..Default::default()
            },
        )]));
        tool.content = Some(wire::Reported::Valid(vec![wire::Reported::Valid(
            wire::Block::Diff {
                path: "after.rs".into(),
                extensions: Default::default(),
                old_text: None,
                new_text: None,
            },
        )]));
        let request = permission_request(
            ProviderKind::Antigravity,
            &tool,
            PermissionSubject::Unattached,
            &[],
        )?;
        assert_eq!(request.target_list.len(), 3);
        assert!(request.target_list.contains(&PermissionTarget::Write {
            path: "before.rs".into()
        }));
        assert!(request.target_list.contains(&PermissionTarget::Write {
            path: "after.rs".into()
        }));
        let mut partial = file_tool(Some("edit"));
        partial.locations = Some(wire::Reported::Valid(vec![
            wire::Reported::Valid(wire::Location {
                path: "valid".into(),
                ..Default::default()
            }),
            wire::Reported::Malformed(to_value(crate::support::peer::Empty {})?),
        ]));
        assert!(
            permission_request(
                ProviderKind::Antigravity,
                &partial,
                PermissionSubject::Unattached,
                &[],
            )
            .is_err()
        );
        Ok(())
    }

    /// The bundled permission request reports the tool name without MCP metadata.
    #[test]
    fn bundled_names_preserve_host_and_external_mcp_authority() {
        let server_names = [HOST_TOOL_SERVER.into(), "project_tools".into()];
        for (name, expected) in [
            (
                "mcp_forge-harness-control_harness_config",
                PermissionTarget::HostTool {
                    name: "harness_config".into(),
                },
            ),
            (
                "mcp_project_tools_read_item",
                PermissionTarget::Mcp {
                    target: "project_tools/read_item".into(),
                },
            ),
        ] {
            let tool = named_tool(name);
            let request = permission_request(
                ProviderKind::Antigravity,
                &tool,
                PermissionSubject::Unattached,
                &server_names,
            )
            .unwrap();
            assert_eq!(request.target_list, vec![expected]);
        }
        let server_names = ["project".into(), "project_tools".into()];
        for name in [
            "mcp_project_tools_read_item",
            "mcp_unknown_read_item",
            "mcp_forge-harness-control_harness_config",
        ] {
            let tool = named_tool(name);
            assert!(bundled_mcp_target(&tool, &Value::Null, &server_names).is_err());
        }
        let mut host_metadata = wire::Tool::default();
        host_metadata.meta = metadata(HOST_TOOL_SERVER, "harness_config");
        assert!(bundled_mcp_target(&host_metadata, &Value::Null, &server_names).is_err());
    }

    /// A malformed or contradictory MCP identity must never reach policy.
    #[test]
    fn bundled_names_reject_malformed_and_conflicting_mcp_metadata() {
        let server_names = vec!["project_tools".into(), "other_tools".into()];
        let mut tool = named_tool("mcp_project_tools_read_item");
        for invalid in [
            Some(wire::Reported::Malformed("unstructured metadata".into())),
            metadata("other_tools", "read_item"),
        ] {
            tool.meta = invalid;
            assert!(bundled_mcp_target(&tool, &Value::Null, &server_names).is_err());
        }
        tool.meta = metadata("project_tools", "read_item");
        assert_eq!(
            bundled_mcp_target(&tool, &Value::Null, &server_names).unwrap(),
            Some(PermissionTarget::Mcp {
                target: "project_tools/read_item".into()
            })
        );
    }

    /// Require a launched server and matching metadata for a wrapped MCP call.
    #[test]
    fn wrapped_mcp_calls_reject_unknown_and_conflicting_identities() {
        let server_names = [HOST_TOOL_SERVER.into(), "project_tools".into()];
        for (server_name, tool_name, meta) in [
            ("project_tools", None, None),
            ("disabled", Some("read_item"), None),
            (
                "project_tools",
                Some("read_item"),
                metadata(HOST_TOOL_SERVER, "harness_config"),
            ),
        ] {
            let mut tool = named_tool("call_mcp_tool");
            tool.kind = Some("execute".into());
            tool.raw_input = to_value(Wrapped {
                server_name,
                tool_name,
            })
            .unwrap();
            tool.meta = meta;
            assert!(
                permission_request(
                    ProviderKind::Antigravity,
                    &tool,
                    PermissionSubject::Unattached,
                    &server_names,
                )
                .is_err()
            );
        }
    }

    /// A file move needs independent evidence of both endpoints.
    #[test]
    fn move_requires_both_endpoints_and_permissions_cover_every_path() {
        let mut location = wire::Tool::default();
        location.kind = Some("move".into());
        location.locations = Some(wire::Reported::Valid(vec![wire::Reported::Valid(
            wire::Location {
                path: "before.txt".into(),
                ..Default::default()
            },
        )]));
        let mut malformed = file_tool(Some("edit"));
        malformed.content = Some(wire::Reported::Malformed(
            to_value(crate::support::peer::Empty {}).unwrap(),
        ));
        for tool in [location, move_tool(None), malformed] {
            assert!(
                permission_request(
                    ProviderKind::Antigravity,
                    &tool,
                    PermissionSubject::Unattached,
                    &[]
                )
                .is_err()
            );
        }
        let tool = move_tool(Some("after.txt"));
        let request = permission_request(
            ProviderKind::Antigravity,
            &tool,
            PermissionSubject::Unattached,
            &[],
        )
        .unwrap();
        assert_eq!(
            request.target_list,
            vec![
                PermissionTarget::Write {
                    path: "after.txt".into()
                },
                PermissionTarget::Write {
                    path: "before.txt".into()
                },
            ]
        );
    }

    /// A command without executable source cannot fall back to a generic native tool.
    #[test]
    fn incomplete_execute_does_not_authorize_its_display_title() {
        let mut tool = wire::Tool::default();
        tool.kind = Some("execute".into());
        tool.title = Some("Describe fixture".into());
        assert!(
            permission_request(
                ProviderKind::Antigravity,
                &tool,
                PermissionSubject::Unattached,
                &[]
            )
            .is_err()
        );
    }

    /// An opaque path-bearing native operation cannot gain write authority through a read decision.
    #[test]
    fn path_permissions_require_positive_native_read_or_write_semantics() {
        for provider in [ProviderKind::Antigravity] {
            for kind in [None, Some("other"), Some("future")] {
                assert!(
                    permission_request(
                        provider,
                        &file_tool(kind),
                        PermissionSubject::Unattached,
                        &[],
                    )
                    .is_err()
                );
            }
            let read = permission_request(
                provider,
                &file_tool(Some("read")),
                PermissionSubject::Unattached,
                &[],
            )
            .unwrap();
            assert!(matches!(
                read.target_list.as_slice(),
                [PermissionTarget::Read { .. }]
            ));
            let write = permission_request(
                provider,
                &file_tool(Some("edit")),
                PermissionSubject::Unattached,
                &[],
            )
            .unwrap();
            assert!(matches!(
                write.target_list.as_slice(),
                [PermissionTarget::Write { .. }]
            ));
        }
    }
}
