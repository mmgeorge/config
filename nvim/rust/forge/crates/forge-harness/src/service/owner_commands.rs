//! Normalize child control and checkpoint aliases into durable owner commands.
use super::*;
use crate::agent::{AgentOperation, AgentPromptSelection};
use crate::attachment::AttachmentSelection;
use crate::exchange::agent_command::{AgentCommand, AgentOutcome};
use crate::exchange::command::{Command, CommandId, CommandOutcome, CommandRequest, InputControl};
use crate::exchange::rollback::{
    PreparedRollbackToken, RollbackCommand, RollbackOutcome, RollbackSelection,
};
use crate::protocol::agent::{
    Admission, FollowUp, Interrupt, Interrupted, SendMessage, StartAgent,
};
use crate::protocol::rollback::{ApplyRollback, PrepareRollback, RestorePreview, RestoreResult};
use serde::Deserialize;

/// Identify mutation aliases owned by this adapter; recovery status stays a query.
pub(super) fn handles(method: RuntimeMethod, request: &Request) -> bool {
    match method {
        RuntimeMethod::SessionAgentStart
        | RuntimeMethod::SessionAgentMessageSend
        | RuntimeMethod::SessionAgentFollowup
        | RuntimeMethod::SessionAgentInterrupt
        | RuntimeMethod::SessionAgentInterruptAll
        | RuntimeMethod::SessionExchangeRollbackPrepare
        | RuntimeMethod::SessionExchangeRollbackApply => true,
        RuntimeMethod::SessionExchangeRecovery => {
            matches!(requested_action(request), Some("continue" | "undo"))
        }
        RuntimeMethod::SessionCommandApply => requested_action(request) == Some("undo"),
        _ => false,
    }
}

/// Reuse retained intent before capturing mutable child, preview, or journal authority.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    method: RuntimeMethod,
    sink: &MessageSender,
) -> Result<CommandReply> {
    let id = CommandId::new(
        OperationIdentity::deserialize(&request.params)?
            .id()
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let AgentInput {
        mut operation,
        attachments,
        selection,
        task_id,
    } = agent_input(method, request)?;
    let attachments = if attachments.is_empty() {
        Vec::new()
    } else {
        let workspace = &controller.catalog_request.read().await.workspace;
        crate::attachment::resolve_selections(Path::new(workspace), attachments)?
    };
    let references = crate::attachment::format_source_references(&attachments);
    let previous = controller.exchange_owner.command_status(id.clone()).await?;
    let authored = if let Some(operation) = &mut operation {
        prepare_agent_body(controller, operation, &references, previous.is_none()).await?
    } else {
        None
    };
    let command = if let Some(previous) = previous {
        let command = previous.request.command;
        let matches = match (&command, &operation) {
            (Command::Agent(command), Some(operation)) => {
                command.matches_operation(operation) && command.matches_selection(&selection)
            }
            (Command::Rollback(command), None) => rollback_matches(command, method, request)?,
            _ => false,
        };
        ensure!(
            matches,
            "command identity was reused for a different intent"
        );
        command
    } else if let Some(operation) = operation {
        crate::attachment::validate_source_references(&attachments)?;
        Command::Agent(
            AgentCommand::capture(operation, &controller.agent_coordinator, task_id.as_deref())?
                .with_selection(selection)
                .with_authored_text(authored),
        )
    } else {
        let command = capture_rollback(controller, method, request).await?;
        Command::Rollback(controller.broker.lock().await.capture_rollback(&command)?)
    };
    let result = controller
        .execute_command(
            CommandRequest {
                id,
                command,
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await;
    match result {
        Ok(result) => {
            let body = match &result.outcome {
                CommandOutcome::Agent(outcome) => agent_response(outcome)?,
                CommandOutcome::Rollback(outcome) => rollback_response(outcome)?,
                _ => anyhow::bail!("owner returned a different command family"),
            };
            Ok(CommandReply::Completed(CommandCompletion {
                id: result.id.as_str().to_owned(),
                body,
                receipt: serde_json::to_value(&result)?,
            }))
        }
        Err(error) => Ok(CommandReply::Rejected {
            code: error.code(),
            message: error.to_string(),
        }),
    }
}

#[derive(Default)]
struct AgentInput {
    operation: Option<AgentOperation>,
    attachments: Vec<AttachmentSelection>,
    selection: Option<AgentPromptSelection>,
    task_id: Option<String>,
}

/// Decode agent aliases without consulting mutable child ownership.
fn agent_input(method: RuntimeMethod, request: &Request) -> Result<AgentInput> {
    let params = &request.params;
    let mut input = AgentInput::default();
    let target = |target: String| -> Result<String> {
        ensure!(!target.trim().is_empty(), "owner command requires target");
        Ok(target)
    };
    let operation = match method {
        RuntimeMethod::SessionAgentStart => {
            let start = StartAgent::deserialize(params)?;
            input.attachments = start.attachments;
            input.selection = start.selection;
            Some(AgentOperation::Spawn(start.assignment))
        }
        RuntimeMethod::SessionAgentFollowup => {
            let FollowUp { prompt, selection } = FollowUp::deserialize(params)?;
            input.attachments = prompt.attachments;
            input.selection = selection;
            Some(AgentOperation::Followup {
                target: target(prompt.target)?,
                message: prompt.message,
            })
        }
        RuntimeMethod::SessionAgentMessageSend => {
            let note = SendMessage::deserialize(params)?;
            input.attachments = note.attachments;
            Some(AgentOperation::Message {
                target: target(note.target)?,
                message: note.message.into(),
            })
        }
        RuntimeMethod::SessionAgentInterrupt => {
            let interrupt = Interrupt::deserialize(params)?;
            input.task_id = interrupt.task_id;
            Some(AgentOperation::Interrupt {
                target: target(interrupt.target)?,
            })
        }
        RuntimeMethod::SessionAgentInterruptAll => Some(AgentOperation::InterruptAll),
        _ => None,
    };
    if !matches!(
        method,
        RuntimeMethod::SessionAgentStart | RuntimeMethod::SessionAgentFollowup
    ) {
        #[derive(Deserialize)]
        struct ModelSelection {
            #[serde(default, deserialize_with = "supplied")]
            selection: Option<serde::de::IgnoredAny>,
        }
        ensure!(
            ModelSelection::deserialize(params)?.selection.is_none(),
            "model settings apply to a child assignment"
        );
    }
    input.operation = operation;
    Ok(input)
}

/// Prepare the authored body before generated source references enter the delivery record.
async fn prepare_agent_body(
    controller: &SessionController,
    operation: &mut AgentOperation,
    references: &str,
    expand_skill: bool,
) -> Result<Option<String>> {
    let authored = match &*operation {
        AgentOperation::Spawn(spawn) => &spawn.text,
        AgentOperation::Message { message, .. } => message.as_ref(),
        AgentOperation::Followup { message, .. } => message,
        _ => return Ok(None),
    };
    let authored_retry = append_agent_sources(authored.to_owned(), references);
    let expanded = if expand_skill
        && matches!(
            crate::provider::parse_user_input(authored),
            forge_provider_api::PromptInput::Skill { .. }
        ) {
        let owner = controller.observer.session_id();
        let (destination, provider) = match &*operation {
            AgentOperation::Spawn(spawn) => (
                owner.to_owned(),
                controller
                    .agent_provider_factory
                    .profile_provider(spawn.profile.as_deref())?,
            ),
            AgentOperation::Message { target, .. } | AgentOperation::Followup { target, .. } => {
                let child = controller.agent_coordinator.resolve(target)?;
                (
                    child.id,
                    child
                        .selection
                        .context("managed child has no skill catalog")?
                        .provider,
                )
            }
            _ => unreachable!("only child prompt operations have authored text"),
        };
        let workspace = &controller.catalog_request.read().await.workspace;
        Some(crate::skill::expand_text_prompt(
            controller.observer.providers,
            &controller.data_root,
            workspace,
            &destination,
            provider.as_str(),
            authored,
        )?)
    } else {
        None
    };
    let (body, authored_retry) = match expanded {
        Some(expanded) => (
            append_agent_sources(expanded, references),
            Some(authored_retry),
        ),
        None => (authored_retry, None),
    };
    match operation {
        AgentOperation::Spawn(spawn) => spawn.text = body,
        AgentOperation::Message { message, .. } => *message = body.into(),
        AgentOperation::Followup { message, .. } => *message = body,
        _ => unreachable!("only child prompt operations have authored text"),
    }
    Ok(authored_retry)
}

fn append_agent_sources(mut body: String, references: &str) -> String {
    if !references.is_empty() {
        if !body.trim().is_empty() {
            body.push_str("\n\n");
        }
        body.push_str(references);
    }
    body
}
/// Capture fresh authority only after ruling out a retained command with this identity.
async fn capture_rollback(
    controller: &SessionController,
    method: RuntimeMethod,
    request: &Request,
) -> Result<RollbackCommand> {
    match method {
        RuntimeMethod::SessionExchangeRollbackPrepare => {
            let input = PrepareRollback::deserialize(&request.params)?;
            ensure!(
                !input.exchange_id.trim().is_empty(),
                "owner command requires exchange_id"
            );
            let latest = match input.latest_exchange_id {
                Some(latest) => latest,
                None => {
                    let history = controller
                        .observer
                        .query(
                            RuntimeMethod::SessionExchangeList,
                            serde_json::to_value(crate::protocol::history::ListExchanges {})?,
                        )?
                        .context("exchange history is unavailable")?;
                    #[derive(Deserialize)]
                    struct ExchangeIdentity {
                        id: String,
                    }
                    serde_json::from_value::<Vec<ExchangeIdentity>>(history)?
                        .pop()
                        .context("exchange history is empty")?
                        .id
                }
            };
            Ok(RollbackCommand::Prepare(RollbackSelection::new(
                input.exchange_id,
                latest,
            )))
        }
        RuntimeMethod::SessionExchangeRollbackApply => {
            let target = RollbackTarget::deserialize(&request.params)?;
            ensure!(
                matches!(
                    target.scope.as_deref(),
                    None | Some("workspace" | "conversation")
                ),
                "unknown rollback scope"
            );
            if target.scope.as_deref() == Some("conversation") {
                return Ok(RollbackCommand::Apply(target.conversation_token()?));
            }
            let input = ApplyRollback::deserialize(&request.params)?;
            ensure!(
                !input.preview_id.trim().is_empty(),
                "owner command requires preview_id"
            );
            Ok(RollbackCommand::Apply(
                controller
                    .broker
                    .lock()
                    .await
                    .rollback_token(&input.preview_id)?,
            ))
        }
        RuntimeMethod::SessionExchangeRecovery => {
            let revision = controller.broker.lock().await.restore_revision()?;
            if let Some(expected) = RollbackTarget::deserialize(&request.params)?.preview_id {
                ensure!(expected == revision.preview_id, "restore journal changed");
            }
            match requested_action(request) {
                Some("continue") => Ok(RollbackCommand::ResumeRestore(revision)),
                Some("undo") => Ok(RollbackCommand::PrepareUndoRestore(revision)),
                _ => anyhow::bail!("recovery status is read-only"),
            }
        }
        RuntimeMethod::SessionCommandApply => Ok(RollbackCommand::Apply(
            Undo::deserialize(&request.params)?
                .rollback
                .conversation_token()?,
        )),
        _ => anyhow::bail!("unsupported owner command alias"),
    }
}

#[derive(Deserialize)]
struct Undo {
    rollback: RollbackTarget,
}

/// Project the selected identities without consulting mutable rollback authority.
#[derive(Deserialize)]
struct RollbackTarget {
    #[serde(default, deserialize_with = "advisory")]
    scope: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    exchange_id: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    latest_exchange_id: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    preview_id: Option<String>,
}

impl RollbackTarget {
    fn conversation_token(self) -> Result<PreparedRollbackToken> {
        ensure!(
            self.scope.as_deref() == Some("conversation"),
            "undo requires conversation rollback scope"
        );
        Ok(PreparedRollbackToken::Conversation {
            selection: RollbackSelection::new(
                text(self.exchange_id, "exchange_id")?,
                text(self.latest_exchange_id, "latest_exchange_id")?,
            ),
        })
    }

    fn matches(self, selection: &RollbackSelection) -> Result<bool> {
        Ok(self.scope.as_deref() == Some("conversation")
            && selection.exchange_id == text(self.exchange_id, "exchange_id")?
            && selection.latest_exchange_id == text(self.latest_exchange_id, "latest_exchange_id")?)
    }
}

/// Compare retry intent to the captured request without reopening current authority.
fn rollback_matches(
    command: &RollbackCommand,
    method: RuntimeMethod,
    request: &Request,
) -> Result<bool> {
    let target = RollbackTarget::deserialize(&request.params)?;
    Ok(match (command, method) {
        (RollbackCommand::Prepare(selection), RuntimeMethod::SessionExchangeRollbackPrepare) => {
            selection.exchange_id == text(target.exchange_id, "exchange_id")?
                && target
                    .latest_exchange_id
                    .is_none_or(|latest| latest == selection.latest_exchange_id)
        }
        (
            RollbackCommand::Apply(PreparedRollbackToken::Workspace { preview_id, .. }),
            RuntimeMethod::SessionExchangeRollbackApply,
        ) => {
            target.scope.as_deref() != Some("conversation")
                && preview_id == &text(target.preview_id, "preview_id")?
        }
        (
            RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }),
            RuntimeMethod::SessionExchangeRollbackApply,
        ) => target.matches(selection)?,
        (
            RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }),
            RuntimeMethod::SessionCommandApply,
        ) => {
            requested_action(request) == Some("undo")
                && Undo::deserialize(&request.params)?
                    .rollback
                    .matches(selection)?
        }
        (RollbackCommand::ResumeRestore(revision), RuntimeMethod::SessionExchangeRecovery) => {
            requested_action(request) == Some("continue")
                && target
                    .preview_id
                    .is_none_or(|preview| preview == revision.preview_id)
        }
        (RollbackCommand::PrepareUndoRestore(revision), RuntimeMethod::SessionExchangeRecovery) => {
            requested_action(request) == Some("undo")
                && target
                    .preview_id
                    .is_none_or(|preview| preview == revision.preview_id)
        }
        _ => false,
    })
}

/// Preserve legacy child response bodies while adding the durable command receipt.
pub(super) fn agent_response(outcome: &AgentOutcome) -> Result<Value> {
    Ok(match outcome {
        AgentOutcome::Admitted { agent, task } => serde_json::to_value(Admission { agent, task })?,
        AgentOutcome::Message { message, .. } => serde_json::to_value(message)?,
        AgentOutcome::Interrupted { targets } => serde_json::to_value(Interrupted {
            interrupted: true,
            targets: targets.clone(),
        })?,
    })
}

/// Preserve preview pagination and restore completion fields expected by existing clients.
fn rollback_response(outcome: &RollbackOutcome) -> serde_json::Result<Value> {
    match outcome {
        RollbackOutcome::Prepared {
            token,
            files,
            warnings,
        } => {
            let preview_id = match token {
                PreparedRollbackToken::Workspace { preview_id, .. } => preview_id,
                PreparedRollbackToken::Conversation { .. } => {
                    unreachable!("only workspace preparation returns a preview")
                }
            };
            serde_json::to_value(RestorePreview::page(preview_id, *files, warnings, 0))
        }
        RollbackOutcome::Restored => serde_json::to_value(RestoreResult { restored: true }),
    }
}

/// Require nonempty transport identity or content at the adapter boundary.
fn text(value: Option<String>, field: &str) -> Result<String> {
    value
        .filter(|text| !text.trim().is_empty())
        .with_context(|| format!("owner command requires {field}"))
}
