use crate::error::CodexError;
use crate::events::decode::CallbackReply;
use crate::transport::protocol::NativeMessage;
use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{
    CommandAnalysisError, PermissionRequest, PermissionResponse, PermissionSubject,
    PermissionTarget,
};
use forge_provider_runtime::permission_input::{
    normalize_permission_payload, provider_path, provider_shell,
};
use forge_shell::shell::{CommandAnalysisFailure, CommandShell};
use serde::Deserialize;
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
pub struct ApprovalContext {
    proposal: Arc<Mutex<HashMap<OperationKey, FileProposal>>>,
}

/// Hold a permission request and the exact file proposal it can authorize.
pub struct ApprovalRequest {
    pub request: PermissionRequest,
    proposal_revision: Option<(ApprovalContext, OperationKey, String)>,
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
    pub fn update_proposals(&self, message: &NativeMessage) {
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
        if method == "item/completed" {
            proposal.remove(&key);
            return;
        }
        if method == "item/started"
            && let Some(item) = params.item.filter(|item| item.r#type == Some("fileChange"))
        {
            let changes = item.changes.unwrap_or_else(|| FileProposal {
                revision: digest(b"null"),
                targets: Ok(vec![PermissionTarget::UnknownFile {
                    operation: DirectoryOperation::Write,
                }]),
            });
            proposal.insert(key, changes);
        } else if method == "item/fileChange/patchUpdated" {
            // A patch notification alone does not provide a complete structured target list.
            proposal.insert(
                key,
                FileProposal {
                    revision: digest(
                        &serde_json::to_vec(message).expect("native patch notification"),
                    ),
                    targets: Err(
                        "file proposal changed without a complete structured target list".into(),
                    ),
                },
            );
        }
    }

    /// Resolve every target, rejecting malformed metadata without returning a partial request.
    ///
    /// `subject` names the host tool item the native request gates, which only the caller can
    /// resolve through the normalizer's item table.
    pub fn resolve_request(
        &self,
        message: &NativeMessage,
        subject: PermissionSubject,
    ) -> Result<ApprovalRequest> {
        let method = message.method.as_str();
        let params = Proposal::deserialize(&message.params).map_err(CodexError::ApprovalRequest)?;
        let mut request = permission_from_provider(method, message, "", subject)?;
        let mut proposal_revision = None;
        if method == "item/fileChange/requestApproval" {
            if let Some(key) = operation_key(&params) {
                let proposal = self
                    .proposal
                    .lock()
                    .expect("approval metadata lock poisoned");
                if let Some(proposal) = proposal.get(&key) {
                    request.target_list = proposal
                        .targets
                        .as_ref()
                        .map_err(|error| CodexError::ProposalTargets(error.clone()))?
                        .clone();
                    proposal_revision = Some((self.clone(), key, proposal.revision.clone()));
                }
            }
            if proposal_revision.is_none()
                && let Some(changes) = params.changes
            {
                request.target_list = changes.targets.map_err(CodexError::ProposalTargets)?;
            }
        }
        Ok(ApprovalRequest {
            request,
            proposal_revision,
        })
    }
}

impl ApprovalRequest {
    /// Reject an acceptance if its proposal changed or retired after evaluation.
    pub fn validate(&self) -> Result<()> {
        if let Some((context, key, revision)) = &self.proposal_revision {
            let proposal = context
                .proposal
                .lock()
                .expect("approval metadata lock poisoned");
            if !proposal
                .get(key)
                .is_some_and(|proposal| &proposal.revision == revision)
            {
                return Err(CodexError::ProposalChanged);
            }
        }
        Ok(())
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
    path: Option<&'a str>,
    #[serde(borrow)]
    kind: Option<ChangeKind<'a>>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ChangeKind<'a> {
    Structured {
        #[serde(alias = "movePath")]
        move_path: Option<&'a str>,
    },
    Named(#[serde(deserialize_with = "named_change")] ()),
}

fn named_change<'de, D: serde::Deserializer<'de>>(input: D) -> Result<(), D::Error> {
    <&str>::deserialize(input).map(|_| ())
}

fn file_targets(changes: Vec<FileChange<'_>>) -> Result<Vec<PermissionTarget>> {
    if changes.is_empty() {
        return Err(CodexError::EmptyProposal);
    }
    let mut targets = Vec::new();
    let mut seen = HashSet::new();
    for change in changes {
        let path = change
            .path
            .filter(|path| !path.trim().is_empty())
            .ok_or(CodexError::MissingPath)?;
        let mut paths = vec![path];
        if let Some(ChangeKind::Structured {
            move_path: Some(destination),
        }) = change.kind
        {
            paths.push(
                Some(destination)
                    .filter(|path| !path.trim().is_empty())
                    .ok_or(CodexError::InvalidMovePath)?,
            );
        }
        for path in paths {
            let target = PermissionTarget::Write { path: path.into() };
            if seen.insert(path.to_owned()) {
                targets.push(target);
            }
        }
    }
    Ok(targets)
}

pub fn permission_from_provider(
    method: &str,
    message: &NativeMessage,
    _workspace: &str,
    subject: PermissionSubject,
) -> Result<PermissionRequest> {
    let params = &message.params;
    let id = format!("approval-{}", Uuid::new_v4());
    let provider = crate::REGISTRATION.identity();
    let reason = None;
    let target_list = if method == "mcpServer/elicitation/request" {
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Elicitation<'a> {
            server_name: Option<&'a str>,
            #[serde(borrow)]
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
        vec![PermissionTarget::Mcp {
            target: format!("{server}/{tool}"),
        }]
    } else if method.contains("commandExecution") || method == "terminal/create" {
        let (command, shell) = provider_command(params, method.contains("commandExecution"))?;
        vec![PermissionTarget::Command { command, shell }]
    } else if method.contains("fileChange") || method == "fs/write_text_file" {
        vec![provider_path(params)?.map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            |path| PermissionTarget::Write { path },
        )]
    } else if method == "fs/read_text_file" {
        vec![provider_path(params)?.map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            |path| PermissionTarget::Read { path },
        )]
    } else if method.contains("permission") || method.contains("permissions") {
        normalize_permission_payload(params)?
    } else {
        vec![PermissionTarget::Unknown]
    };
    Ok(PermissionRequest {
        id,
        provider,
        subject,
        reason,
        target_list,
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

/// Recovers provider arguments before applying the selected shell's quoting rules.
///
/// Command approvals and command tool rows both read a command through this function, so the row
/// names the same script, in the same shell, that permission analysis checked.
pub(crate) fn provider_command(
    params: &Value,
    uses_argv_serialization: bool,
) -> Result<(String, Option<CommandShell>)> {
    let shell = provider_shell(params)?;
    let parse_error = || CommandAnalysisError {
        shell: shell.unwrap_or(CommandShell::Unknown),
        failure: CommandAnalysisFailure::MalformedTransport,
    };
    #[derive(Deserialize)]
    struct Invocation<'a> {
        #[serde(borrow)]
        command: Option<Command<'a>>,
        args: Option<Vec<String>>,
    }
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Command<'a> {
        Script(&'a str),
        Arguments(Vec<String>),
    }
    let Invocation { command, args } =
        Invocation::deserialize(params).map_err(|source| CodexError::CommandInput {
            classification: parse_error(),
            source,
        })?;
    let invocation = if let Some(mut arguments) = args {
        if let Some(Command::Script(executable)) = command {
            arguments.insert(0, executable.to_owned());
        }
        forge_shell::command::command_from_arguments(arguments)
    } else if let Some(Command::Arguments(arguments)) = command {
        forge_shell::command::command_from_arguments(arguments)
    } else if let Some(Command::Script(command)) = command {
        if !uses_argv_serialization {
            return Ok((command.to_owned(), shell));
        }
        forge_shell::command::command_from_posix_arguments(command)
    } else {
        None
    };
    let (command, shell) = invocation.ok_or_else(parse_error)?;
    Ok((command, Some(shell)))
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
    #[serde(untagged)]
    enum Invocation<'a> {
        Rendered { command: String },
        Arguments { args: [&'a str; 3] },
    }

    #[derive(serde::Serialize)]
    struct CommandApproval<'a> {
        method: &'static str,
        params: Invocation<'a>,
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
        let resolved_request = context.resolve_request(&approval("thread", "turn"), edit.clone())?;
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
                let arguments = [executable, "-c", source];
                let rendered = shlex::try_join(arguments).unwrap();
                for params in [
                    Invocation::Rendered { command: rendered },
                    Invocation::Arguments { args: arguments },
                ] {
                    let message = crate::transport::protocol::fixture(CommandApproval {
                        method: "item/commandExecution/requestApproval",
                        params,
                    });
                    let request = permission_from_provider(
                        "item/commandExecution/requestApproval",
                        &message,
                        ".",
                        PermissionSubject::Unattached,
                    )
                    .unwrap();
                    assert_eq!(
                        request.target_list,
                        vec![PermissionTarget::Command {
                            command: source.into(),
                            shell: Some(shell),
                        }]
                    );
                }
            }
        }
    }
}
