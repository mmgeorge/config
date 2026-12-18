//! Drive native callbacks on the same connection as ordinary turn observations.
use super::*;
use forge_provider_api::{ItemCompletion, ItemEvent, tool::ToolOutcome};

/// Fail the fixture if a child callback reaches the root tool endpoint.
struct UnreachableChildCallbacks;

#[async_trait]
impl ProviderTools for UnreachableChildCallbacks {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::control::ToolCall,
    ) -> Result<String, ProviderError> {
        panic!("native child must never reach the root callback");
    }
}

/// Native delegation metadata cannot authorize the child's native callback.
#[tokio::test]
async fn native_child_host_callback_is_rejected() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    start(&provider, &session, &mut socket, input, "parent").await;
    send(
        &mut socket,
        peer::Notification {
            method: "item/completed",
            params: Delegation {
                thread_id: peer::THREAD,
                turn_id: "parent",
                item: Child {
                    id: "delegation",
                    kind: "started",
                    agent_thread_id: "native-child",
                },
            },
        },
    )
    .await;
    no_background_terminals(&mut socket).await;
    send(
        &mut socket,
        tool_call(10, "native-child", "child-turn", "child-call", "lsp_rename"),
    )
    .await;
    let response = receive(&mut socket).await;
    assert_eq!(response.id, Some(10));
    assert!(response.error.is_some());
    finish(&mut socket, &mut events, "parent", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// Refuse every approval with the reason Harness gives for a shell file write.
struct ReasonedDenial;

const SHELL_WRITE_REASON: &str = "Set-Content writes files through the shell.";

#[async_trait]
impl ProviderPermissions for ReasonedDenial {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Deny {
            reason: Some(SHELL_WRITE_REASON.into()),
        }
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
}

/// Cancel every approval, as Harness does when it stops the turn that waits on one.
struct CancelledApproval;

#[async_trait]
impl ProviderPermissions for CancelledApproval {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Cancelled
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Err(ProviderError::Cancelled)
    }
}

/// Collect command outcomes through the end of the turn, including any duplicate completions.
async fn command_results(
    socket: &mut Socket,
    events: &mut ProviderEventStream,
    command: &str,
) -> Vec<ToolOutcome> {
    send(socket, command_item("item/completed", command, "declined")).await;
    no_background_terminals(socket).await;
    send(socket, completed("native-turn", "completed")).await;
    let mut results = Vec::new();
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(completion)),
                ..
            } => results.push(completion.outcome),
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } => return results,
            _ => {}
        }
    }
}

/// Associate the native tool item with its owning turn.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolEvent<Item> {
    thread_id: &'static str,
    turn_id: &'static str,
    item: Item,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "fileChange")]
struct FileChange {
    id: &'static str,
    status: &'static str,
    changes: Vec<Change>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Change {
    path: &'static str,
    kind: &'static str,
    move_path: Option<&'static str>,
    diff: &'static str,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "commandExecution")]
struct Command<'a> {
    id: &'static str,
    cwd: &'static str,
    command: &'a str,
    status: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Approval<'a> {
    thread_id: &'static str,
    turn_id: &'static str,
    item_id: &'static str,
    command: &'a str,
    cwd: &'static str,
}

fn command_item<'a>(
    method: &'static str,
    command: &'a str,
    status: &'a str,
) -> peer::Notification<ToolEvent<Command<'a>>> {
    peer::Notification {
        method,
        params: ToolEvent {
            thread_id: peer::THREAD,
            turn_id: "native-turn",
            item: Command {
                id: "waited-command",
                cwd: ".",
                command,
                status,
            },
        },
    }
}

/// Collect the final file snapshot emitted for a successful patch.
async fn file_changes(
    socket: &mut Socket,
    events: &mut ProviderEventStream,
    changes: Vec<Change>,
) -> forge_provider_api::ProviderChangeSet {
    send(
        socket,
        peer::Notification {
            method: "item/completed",
            params: ToolEvent {
                thread_id: peer::THREAD,
                turn_id: "native-turn",
                item: FileChange { id: "plants", status: "completed", changes },
            },
        },
    )
    .await;
    no_background_terminals(socket).await;
    send(socket, completed("native-turn", "completed")).await;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                event: ItemEvent::Completed(ItemCompletion::FileChange(completion)),
                ..
            } => {
                super::completion(events).await;
                return completion.changes;
            }
            ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Completed(_), .. } => {
                panic!("missing file change")
            }
            _ => {}
        }
    }
}

/// Distinguish a move separator from a patch and from literal file contents.
#[tokio::test]
async fn pure_moves_discard_only_the_line_separator() {
    use forge_provider_api::ProviderChangeKind::Move;

    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "native-turn").await;
    let changes = vec![
        Change { path: "fern", kind: "update", move_path: None, diff: "\n\nMoved to: moss" },
        Change { path: "oak", kind: "move", move_path: Some("ash"), diff: "\r\n" },
        Change {
            path: "pine",
            kind: "update",
            move_path: None,
            diff: "@@ -1 +1 @@\n-red\n+white\n\nMoved to: fir",
        },
        Change { path: "elm", kind: "add", move_path: None, diff: "\n" },
    ];
    let changes = file_changes(&mut socket, &mut events, changes).await;
    provider.shutdown(context()).await.unwrap();
    let [pure, explicit, edited, added] = changes.files() else {
        panic!("{changes:?}")
    };
    assert_eq!(pure.kind, Move);
    assert_eq!(pure.move_path.as_deref(), Some("moss"));
    assert_eq!(pure.diff, "");
    assert_eq!(explicit.diff, "");
    assert_eq!(edited.move_path.as_deref(), Some("fir"));
    assert_eq!(edited.diff, "@@ -1 +1 @@\n-red\n+white\n");
    assert_eq!(added.diff, "\n");
}

/// Wait for the command to reach the public event stream before requesting approval.
async fn begin_command(socket: &mut Socket, events: &mut ProviderEventStream, command: &str) {
    send(socket, command_item("item/started", command, "inProgress")).await;
    no_background_terminals(socket).await;
    loop {
        if let ProviderEvent::Item {
            event: ItemEvent::Started(_),
            ..
        } = events.recv().await.unwrap().unwrap().event
        {
            break;
        }
    }
}

/// Ask for a decision on the command the peer has just announced.
async fn approval(socket: &mut Socket, command: &str) {
    send(
        socket,
        Envelope {
            id: 21,
            body: peer::Notification {
                method: "item/commandExecution/requestApproval",
                params: Approval {
                    thread_id: peer::THREAD,
                    turn_id: "native-turn",
                    item_id: "waited-command",
                    command,
                    cwd: ".",
                },
            },
        },
    )
    .await;
}

/// Codex's decline reply has no reason field and tells the model the user rejected the call,
/// so the host's reason reaches the model as a developer message queued into the running
/// turn before the decline, and reaches the user on the declined item.
///
/// Without the message, a model whose shell write Harness refused read the refusal as the
/// user's, never learned to use its file-editing tool, and blocked its goal waiting for an
/// approval the user was never asked for.
#[tokio::test]
async fn host_denial_reason_reaches_the_model_and_the_declined_command() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.permissions = Arc::new(ReasonedDenial);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "Set-Content notes.txt wave";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let injection = answer_native_request(&mut socket, "thread/inject_items", ACK).await;
    let reply = receive(&mut socket).await;
    let injection: peer::Injection = injection.parameters();
    assert_eq!(injection.thread_id, "compaction-thread");
    let item = &injection.items[0];
    assert_eq!(item.role, "developer");
    let note = &item.content[0].text;
    assert!(note.contains(SHELL_WRITE_REASON), "{note}");
    assert!(note.contains("rejected by user"), "{note}");
    assert_eq!(reply.result.unwrap().decision, "decline");

    let outcomes = command_results(&mut socket, &mut events, command).await;
    assert!(
        matches!(outcomes.as_slice(), [ToolOutcome::Denied { reason }] if reason.as_str() == SHELL_WRITE_REASON)
    );
    provider.shutdown(context()).await.unwrap();
}

/// Reject a tool callback whose host authority was revoked during a stop.
#[tokio::test]
async fn tool_callback_cancellation_preserves_observation() {
    use futures_util::StreamExt;

    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut request = request(&session);
    request.permissions = Arc::new(CancelledApproval);
    request
        .tools
        .push(forge_provider_api::control::ControlToolDefinition {
            name: "agent_spawn",
            description: "fixture",
            input_schema: Default::default(),
        });
    start(&provider, &session, &mut socket, request, "native-turn").await;
    let callback = tool_call(23, peer::THREAD, "native-turn", "delegate", "agent_spawn");
    send(&mut socket, callback).await;
    let message = socket.next().await.unwrap().unwrap();
    let reply: Frame = serde_json::from_str(message.to_text().unwrap()).unwrap();
    assert_eq!(reply.id, Some(23));
    assert!(reply.error.is_some(), "{reply:?}");
    finish(&mut socket, &mut events, "native-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// An approval that Harness cancelled because it stopped the turn is not a denial, although
/// Codex reports the command it then abandons as declined.
///
/// The command kept a `denied` status, so after a compaction stopped a turn whose command
/// waited for approval, the rerun turn read that status through the session tools and
/// answered that the command "was denied before it ran", which nobody had done.
#[tokio::test]
async fn approval_cancelled_by_a_stop_leaves_the_declined_command_cancelled() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.permissions = Arc::new(CancelledApproval);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "check-project";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let reply = receive(&mut socket).await;
    assert_eq!(reply.result.unwrap().decision, "cancel");
    let outcomes = command_results(&mut socket, &mut events, command).await;
    assert_eq!(outcomes, [ToolOutcome::Cancelled]);
    provider.shutdown(context()).await.unwrap();
}

/// A command the turn still waits on is foreground work, never a background terminal.
///
/// Codex can include a foreground command in its terminal list around a native interrupt.
#[tokio::test]
async fn terminal_inventory_omits_commands_of_unfinished_turns() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "native-turn",
    )
    .await;
    begin_command(&mut socket, &mut events, "check-project").await;
    let (result, _) = tokio::join!(
        provider.terminal_list(context(), &session.binding.id),
        answer_native_request(
            &mut socket,
            "thread/backgroundTerminals/list",
            Reply::Result(Terminals {
                data: [
                    Terminal {
                        process_id: "waited",
                        item_id: "waited-command",
                        command: "check-project"
                    },
                    Terminal {
                        process_id: "server",
                        item_id: "earlier-command",
                        command: "npm run dev"
                    },
                ],
                next_cursor: None
            })
        )
    );
    let inventory = result.unwrap();
    assert_eq!(
        inventory
            .terminal
            .iter()
            .map(|terminal| terminal.command.as_str())
            .collect::<Vec<_>>(),
        ["npm run dev"]
    );

    finish(&mut socket, &mut events, "native-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Delegation {
    thread_id: &'static str,
    turn_id: &'static str,
    item: Child,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "subAgentActivity", rename_all = "camelCase")]
struct Child {
    id: &'static str,
    kind: &'static str,
    agent_thread_id: &'static str,
}

#[derive(Serialize)]
struct Callback {
    id: u64,
    method: &'static str,
    params: ToolRequest,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolRequest {
    thread_id: &'static str,
    turn_id: &'static str,
    call_id: &'static str,
    tool: &'static str,
    arguments: peer::Empty,
}

fn tool_call(
    id: u64,
    thread_id: &'static str,
    turn_id: &'static str,
    call_id: &'static str,
    tool: &'static str,
) -> Callback {
    Callback {
        id,
        method: "item/tool/call",
        params: ToolRequest {
            thread_id,
            turn_id,
            call_id,
            tool,
            arguments: peer::Empty {},
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Terminals {
    data: [Terminal; 2],
    next_cursor: Option<String>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Terminal {
    process_id: &'static str,
    item_id: &'static str,
    command: &'static str,
}
