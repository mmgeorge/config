use crate::error::CodexError;
use crate::events::decode::CallbackReply;
use crate::transport::protocol::NativeMessage;
use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{
    CommandAnalysisError, PermissionRequest, PermissionResponse, PermissionSubject,
    PermissionTarget,
};
use forge_shell::command::command_from_posix_arguments;
use forge_shell::shell::{CommandAnalysisFailure, CommandShell};
use serde::Deserialize;
use serde::de::IgnoredAny;
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex};
use uuid::Uuid;

type Result<T, E = CodexError> = std::result::Result<T, E>;

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
struct OperationKey {
    thread_id: String,
    turn_id: String,
    item_id: String,
}

struct FileProposal {
    revision: String,
    targets: std::result::Result<Vec<PermissionTarget>, String>,
}

/// Retains authorization metadata only for the current connection's active operations.
#[derive(Clone, Default)]
pub(crate) struct ApprovalContext {
    proposal: Arc<Mutex<HashMap<OperationKey, FileProposal>>>,
}

/// Hold a permission request and the exact file proposal it can authorize.
pub(crate) struct ApprovalRequest {
    pub(crate) request: PermissionRequest,
    proposal_revision: Option<ProposalRevision>,
}

/// The file proposal whose targets an approval request showed.
struct ProposalRevision {
    context: ApprovalContext,
    key: OperationKey,
    revision: String,
}

impl<'de> Deserialize<'de> for FileProposal {
    fn deserialize<D: serde::Deserializer<'de>>(input: D) -> std::result::Result<Self, D::Error> {
        // The revision covers native diffs and extension fields, even when paths stay unchanged.
        let native = Value::deserialize(input)?;
        let changes = Vec::<FileChange>::deserialize(&native).map_err(CodexError::ProposalChanges);
        Ok(Self {
            revision: digest(native.to_string().as_bytes()),
            targets: changes
                .and_then(file_targets)
                .map_err(|error| error.to_string()),
        })
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Proposal<'a> {
    thread_id: Option<&'a str>,
    turn_id: Option<&'a str>,
    item_id: Option<&'a str>,
    #[serde(borrow)]
    item: Option<ProposalItem<'a>>,
    #[serde(borrow)]
    turn: Option<ProposalTurn<'a>>,
    changes: Option<FileProposal>,
    grant_root: Option<&'a str>,
}

#[derive(Deserialize)]
struct ProposalTurn<'a> {
    id: Option<&'a str>,
}

#[derive(Deserialize)]
struct ProposalItem<'a> {
    id: Option<&'a str>,
    r#type: Option<&'a str>,
    changes: Option<FileProposal>,
}

impl ApprovalContext {
    /// Apply ordered item metadata before asynchronous permission dispatch.
    pub(crate) fn update_proposals(&self, message: &NativeMessage) {
        let method = message.method.as_str();
        let Ok(params) = Proposal::deserialize(&message.params) else {
            return;
        };
        let mut proposal = self
            .proposal
            .lock()
            .expect("approval metadata lock poisoned");
        if method == "turn/completed" {
            let thread = params.thread_id;
            let turn = params.turn.and_then(|turn| turn.id).or(params.turn_id);
            proposal.retain(|key, _| {
                Some(key.thread_id.as_str()) != thread || Some(key.turn_id.as_str()) != turn
            });
            return;
        }
        let Some(key) = operation_key(&params) else {
            return;
        };
        let changes = match method {
            "item/completed" => {
                proposal.remove(&key);
                None
            }
            "item/started" => params
                .item
                .filter(|item| item.r#type == Some("fileChange"))
                .and_then(|item| item.changes),
            // Each update carries the complete change list, replacing the one shown before it.
            "item/fileChange/patchUpdated" => params.changes,
            _ => None,
        };
        if let Some(changes) = changes {
            proposal.insert(key, changes);
        }
    }

    /// Resolve every target, rejecting malformed metadata without returning a partial request.
    ///
    /// `subject` names the host tool item the native request gates, which only the caller can
    /// resolve through the normalizer's item table.
    pub(crate) fn resolve_request(
        &self,
        message: &NativeMessage,
        subject: PermissionSubject,
    ) -> Result<ApprovalRequest> {
        let params = &message.params;
        let mut proposal_revision = None;
        let mut target_list = match message.method.as_str() {
            "item/commandExecution/requestApproval" => command_targets(params)?,
            "item/fileChange/requestApproval" => {
                let (targets, revision) = self.proposed_targets(params)?;
                proposal_revision = revision;
                targets
            }
            "item/permissions/requestApproval" => access_targets(&params["permissions"]),
            "mcpServer/elicitation/request" => vec![mcp_target(params)?],
            _ => Vec::new(),
        };
        // Harness refuses an unknown target, so a request that names nothing is never granted.
        if target_list.is_empty() {
            target_list.push(PermissionTarget::Unknown);
        }
        Ok(ApprovalRequest {
            request: PermissionRequest {
                id: format!("approval-{}", Uuid::new_v4()),
                provider: crate::REGISTRATION.identity(),
                subject,
                reason: None,
                target_list,
            },
            proposal_revision,
        })
    }

    /// Get the paths of the item's current proposal, which the approval itself never repeats.
    fn proposed_targets(
        &self,
        params: &Value,
    ) -> Result<(Vec<PermissionTarget>, Option<ProposalRevision>)> {
        let params = Proposal::deserialize(params).map_err(CodexError::ApprovalRequest)?;
        let mut targets = vec![PermissionTarget::UnknownFile {
            operation: DirectoryOperation::Write,
        }];
        let mut shown = None;
        if let Some(key) = operation_key(&params) {
            let proposals = self
                .proposal
                .lock()
                .expect("approval metadata lock poisoned");
            if let Some(proposal) = proposals.get(&key) {
                targets = proposal
                    .targets
                    .clone()
                    .map_err(CodexError::ProposalTargets)?;
                shown = Some(ProposalRevision {
                    context: self.clone(),
                    revision: proposal.revision.clone(),
                    key,
                });
            }
        }
        if let Some(root) = params.grant_root {
            targets.push(PermissionTarget::Write { path: root.into() });
        }
        Ok((targets, shown))
    }
}

impl ApprovalRequest {
    /// Reject an acceptance if its proposal changed or retired after evaluation.
    pub(crate) fn validate(&self) -> Result<()> {
        let Some(shown) = &self.proposal_revision else {
            return Ok(());
        };
        let proposals = shown
            .context
            .proposal
            .lock()
            .expect("approval metadata lock poisoned");
        if proposals
            .get(&shown.key)
            .is_some_and(|proposal| proposal.revision == shown.revision)
        {
            return Ok(());
        }
        Err(CodexError::ProposalChanged)
    }
}

fn operation_key(params: &Proposal<'_>) -> Option<OperationKey> {
    Some(OperationKey {
        thread_id: params.thread_id?.to_owned(),
        turn_id: params.turn_id?.to_owned(),
        item_id: params
            .item_id
            .or_else(|| params.item.as_ref()?.id)?
            .to_owned(),
    })
}

#[derive(Deserialize)]
struct FileChange<'a> {
    path: &'a str,
    #[serde(borrow)]
    kind: ChangeKind<'a>,
}

#[derive(Deserialize)]
struct ChangeKind<'a> {
    move_path: Option<&'a str>,
}

fn file_targets(changes: Vec<FileChange<'_>>) -> Result<Vec<PermissionTarget>> {
    if changes.is_empty() {
        return Err(CodexError::EmptyProposal);
    }
    let mut targets = Vec::new();
    let mut seen = HashSet::new();
    for change in changes {
        for path in [Some(change.path), change.kind.move_path]
            .into_iter()
            .flatten()
        {
            if path.trim().is_empty() {
                return Err(CodexError::MissingPath);
            }
            if seen.insert(path) {
                targets.push(PermissionTarget::Write { path: path.into() });
            }
        }
    }
    Ok(targets)
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CommandApproval<'a> {
    /// Absent when Codex asks for managed network access instead of a command.
    command: Option<&'a str>,
    #[serde(borrow)]
    network_approval_context: Option<NetworkApproval<'a>>,
    #[serde(default)]
    additional_permissions: Value,
}

#[derive(Deserialize)]
struct NetworkApproval<'a> {
    host: &'a str,
}

/// Decode the command, network host and extra access that accepting one request would allow.
fn command_targets(params: &Value) -> Result<Vec<PermissionTarget>> {
    let approval = CommandApproval::deserialize(params)?;
    let mut targets = Vec::new();
    if let Some(command) = approval.command {
        let (command, shell) =
            command_from_posix_arguments(command).ok_or(CommandAnalysisError {
                shell: CommandShell::Unknown,
                failure: CommandAnalysisFailure::MalformedTransport,
            })?;
        targets.push(PermissionTarget::Command {
            command,
            shell: Some(shell),
        });
    }
    if let Some(network) = approval.network_approval_context {
        targets.push(PermissionTarget::Network {
            target: network.host.into(),
        });
    }
    if !approval.additional_permissions.is_null() {
        targets.extend(access_targets(&approval.additional_permissions));
    }
    Ok(targets)
}

// An acceptance echoes the native permissions, so a field these types do not know could grant
// access that the prompt never showed.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct RequestedAccess {
    file_system: Option<RequestedFiles>,
    network: Option<RequestedNetwork>,
}

#[derive(Default, Deserialize)]
#[serde(deny_unknown_fields)]
struct RequestedFiles {
    entries: Option<Vec<FileAccess>>,
    read: Option<Vec<String>>,
    write: Option<Vec<String>>,
    #[serde(rename = "globScanMaxDepth")]
    _glob_scan_max_depth: Option<IgnoredAny>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RequestedNetwork {
    enabled: Option<bool>,
}

#[derive(Deserialize)]
struct FileAccess {
    access: AccessMode,
    path: AccessPath,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
enum AccessMode {
    Read,
    Write,
    Deny,
}

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum AccessPath {
    Path {
        path: String,
    },
    /// A glob or a symbolic location, which no single path can show.
    #[serde(other)]
    Unshowable,
}

/// Decode requested access, marking whatever a prompt could not show as unknown.
fn access_targets(permissions: &Value) -> Vec<PermissionTarget> {
    let Ok(requested) = RequestedAccess::deserialize(permissions) else {
        return vec![PermissionTarget::Unknown];
    };
    let files = requested.file_system.unwrap_or_default();
    let listed = |paths: Option<Vec<String>>, access| {
        paths.into_iter().flatten().map(move |path| FileAccess {
            access,
            path: AccessPath::Path { path },
        })
    };
    let entries = files.entries.into_iter().flatten();
    let entries = entries
        .chain(listed(files.read, AccessMode::Read))
        .chain(listed(files.write, AccessMode::Write));
    let mut targets = Vec::new();
    for entry in entries {
        let target = match (entry.access, entry.path) {
            // A denied path only narrows the grant.
            (AccessMode::Deny, _) => continue,
            (AccessMode::Read, AccessPath::Path { path }) if !path.trim().is_empty() => {
                PermissionTarget::Read { path }
            }
            (AccessMode::Write, AccessPath::Path { path }) if !path.trim().is_empty() => {
                PermissionTarget::Write { path }
            }
            _ => PermissionTarget::Unknown,
        };
        // Codex repeats plain paths in `entries` and in the older `read` and `write` lists.
        if !targets.contains(&target) {
            targets.push(target);
        }
    }
    if requested.network.and_then(|network| network.enabled) == Some(true) {
        targets.push(PermissionTarget::Network { target: "*".into() });
    }
    targets
}

/// Name the MCP tool one approval-only elicitation authorizes.
fn mcp_target(params: &Value) -> Result<PermissionTarget> {
    #[derive(Deserialize)]
    struct Elicitation<'a> {
        #[serde(rename = "serverName")]
        server_name: Option<&'a str>,
        #[serde(borrow, rename = "_meta")]
        meta: Option<ToolMetadata<'a>>,
    }
    #[derive(Deserialize)]
    struct ToolMetadata<'a> {
        #[serde(alias = "toolName")]
        tool_name: Option<&'a str>,
    }
    let elicitation = Elicitation::deserialize(params)?;
    let server = elicitation.server_name.unwrap_or("unknown");
    let tool = elicitation
        .meta
        .and_then(|meta| meta.tool_name)
        .unwrap_or("*");
    Ok(PermissionTarget::Mcp {
        target: format!("{server}/{tool}"),
    })
}

/// Encode the normalized host decision in the reply shape of the original Codex request.
///
/// Harness has already applied saved rules, grants, and deadlines; the adapter sees only whether
/// the request was allowed, denied, or cancelled.
pub(crate) fn codex_response(
    message: &NativeMessage,
    response: &PermissionResponse,
) -> Result<CallbackReply> {
    let allow = matches!(response, PermissionResponse::Allow);
    let decision = match response {
        PermissionResponse::Allow => "accept",
        PermissionResponse::Deny { .. } => "decline",
        PermissionResponse::Cancelled => "cancel",
    };
    #[derive(Deserialize)]
    struct PermissionProfile {
        permissions: Value,
    }
    Ok(match message.method.as_str() {
        "mcpServer/elicitation/request" => CallbackReply::Elicitation {
            action: decision,
            content: allow.then_some(crate::transport::requests::Empty {}),
        },
        "item/permissions/requestApproval" => CallbackReply::Permissions {
            permissions: if allow {
                PermissionProfile::deserialize(&message.params)?.permissions
            } else {
                Value::Object(Default::default())
            },
            scope: "turn",
        },
        _ => CallbackReply::Approval { decision },
    })
}

fn digest(content: &[u8]) -> String {
    use sha2::Digest;
    hex::encode(sha2::Sha256::digest(content))
}

#[cfg(test)]
mod tests {
    use super::*;

    type TestResult<T> = std::result::Result<T, Box<dyn std::error::Error>>;

    #[derive(serde::Serialize)]
    #[serde(tag = "method", content = "params", rename_all_fields = "camelCase")]
    enum FileEvent<'a> {
        #[serde(rename = "item/started")]
        Started {
            thread_id: &'a str,
            turn_id: &'a str,
            item: Edit,
        },
        #[serde(rename = "item/fileChange/requestApproval")]
        Approval {
            thread_id: &'a str,
            turn_id: &'a str,
            item_id: &'a str,
        },
    }

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename = "fileChange")]
    struct Edit {
        id: &'static str,
        changes: [Change; 2],
    }

    #[derive(serde::Serialize)]
    struct Change {
        path: &'static str,
        kind: Kind,
        diff: &'static str,
    }

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename_all = "lowercase")]
    enum Kind {
        Update { move_path: &'static str },
        Add,
    }

    fn approval(thread_id: &str, turn_id: &str) -> NativeMessage {
        crate::transport::protocol::fixture(FileEvent::Approval {
            thread_id,
            turn_id,
            item_id: "edit",
        })
    }

    #[derive(serde::Serialize)]
    struct CommandRequest {
        method: &'static str,
        params: Invocation,
    }

    #[derive(serde::Serialize)]
    struct Invocation {
        command: String,
    }

    #[test]
    fn correlates_all_paths_and_rename_destinations_without_crossing_turns() -> TestResult<()> {
        let context = ApprovalContext::default();
        let item = Edit {
            id: "edit",
            changes: [
                Change {
                    path: "source.rs",
                    kind: Kind::Update {
                        move_path: "moved.rs",
                    },
                    diff: "old",
                },
                Change {
                    path: "second.rs",
                    kind: Kind::Add,
                    diff: "new",
                },
            ],
        };
        context.update_proposals(&crate::transport::protocol::fixture(FileEvent::Started {
            thread_id: "thread",
            turn_id: "turn",
            item,
        }));
        let edit = PermissionSubject::Tool(forge_provider_api::ItemId::new("host-edit")?);
        let resolved_request =
            context.resolve_request(&approval("thread", "turn"), edit.clone())?;
        assert_eq!(resolved_request.request.subject, edit);
        assert_eq!(
            resolved_request.request.target_list,
            vec![
                PermissionTarget::Write {
                    path: "source.rs".into()
                },
                PermissionTarget::Write {
                    path: "moved.rs".into()
                },
                PermissionTarget::Write {
                    path: "second.rs".into()
                }
            ]
        );
        for other in [approval("other", "turn"), approval("thread", "other")] {
            assert!(matches!(
                context
                    .resolve_request(&other, PermissionSubject::Unattached)?
                    .request
                    .target_list[0],
                PermissionTarget::UnknownFile { .. }
            ));
        }
        assert!(
            ApprovalContext::default()
                .resolve_request(&approval("thread", "turn"), PermissionSubject::Unattached)?
                .proposal_revision
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn provider_command_quoting_roundtrips_every_supported_shell() {
        for (executable, shell) in [
            (
                r"C:\Program Files\PowerShell\7\pwsh.exe",
                CommandShell::PowerShell,
            ),
            (
                r"C:\Windows\System32\WindowsPowerShell\v1.0\powershell.exe",
                CommandShell::PowerShell,
            ),
            ("/usr/bin/pwsh", CommandShell::PowerShell),
            ("/bin/sh", CommandShell::Bash),
            ("/bin/bash", CommandShell::Bash),
            ("/bin/zsh", CommandShell::Zsh),
            ("/opt/homebrew/bin/nu", CommandShell::Nushell),
            (r"C:\Program Files\nu\bin\nu.exe", CommandShell::Nushell),
        ] {
            for source in [
                r#"probe "timeline|markdown|table|wrap""#,
                r#"probe 'one; two & three | four'"#,
                r#"probe "" 'café 世界' 'C:\space path\file.txt'"#,
                "probe first\nprobe second",
                "probe 'quote\" and $value and `tick and \\path'",
            ] {
                let command = shlex::try_join([executable, "-c", source]).unwrap();
                let message = crate::transport::protocol::fixture(CommandRequest {
                    method: "item/commandExecution/requestApproval",
                    params: Invocation { command },
                });
                let resolved = ApprovalContext::default()
                    .resolve_request(&message, PermissionSubject::Unattached)
                    .unwrap();
                assert_eq!(
                    resolved.request.target_list,
                    vec![PermissionTarget::Command {
                        command: source.into(),
                        shell: Some(shell),
                    }]
                );
            }
        }
    }
}
