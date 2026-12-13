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
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let mut input = request(&session);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    start(&provider, &session, &mut socket, input, "parent").await;
    send(&mut socket, json!({"method":"item/completed","params":{"threadId":"compaction-thread","turnId":"parent","item":{"type":"subAgentActivity","id":"delegation","kind":"started","agentThreadId":"native-child"}}})).await;
    answer_native_request(
        &mut socket,
        "thread/backgroundTerminals/list",
        json!({"result":{"data":[]}}),
    )
    .await;
    send(&mut socket, json!({"id":10,"method":"item/tool/call","params":{"threadId":"native-child","turnId":"child-turn","callId":"child-call","tool":"lsp_rename","arguments":{}}})).await;
    let response = receive(&mut socket).await;
    assert_eq!(response["id"], 10);
    assert!(response.get("error").is_some());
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
    send(
        socket,
        json!({"method":"item/completed","params":command_item(command,"declined")}),
    )
    .await;
    answer_native_request(
        socket,
        "thread/backgroundTerminals/list",
        json!({"result":{"data":[]}}),
    )
    .await;
    send(socket, json!({"method":"turn/completed","params":{"threadId":"compaction-thread","turn":{"id":"native-turn","status":"completed"}}})).await;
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

/// Give every notification and approval the same native tool identity.
fn command_item(command: &str, status: &str) -> Value {
    json!({"threadId":"compaction-thread","turnId":"native-turn","item":{
        "type":"commandExecution","id":"waited-command","cwd":".","command":command,"status":status}})
}

/// Wait for the command to reach the public event stream before requesting approval.
async fn begin_command(socket: &mut Socket, events: &mut ProviderEventStream, command: &str) {
    send(
        socket,
        json!({"method":"item/started","params":command_item(command,"inProgress")}),
    )
    .await;
    answer_native_request(
        socket,
        "thread/backgroundTerminals/list",
        json!({"result":{"data":[]}}),
    )
    .await;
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
        json!({"id":21,"method":"item/commandExecution/requestApproval","params":{
        "threadId":"compaction-thread","turnId":"native-turn","itemId":"waited-command",
        "command":command,"cwd":"."}}),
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
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let mut input = request(&session);
    input.permissions = Arc::new(ReasonedDenial);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "Set-Content notes.txt wave";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let injection =
        answer_native_request(&mut socket, "thread/inject_items", json!({"result":{}})).await;
    let reply = receive(&mut socket).await;
    assert_eq!(injection["params"]["threadId"], "compaction-thread");
    let item = &injection["params"]["items"][0];
    assert_eq!(item["role"], "developer");
    let note = item["content"][0]["text"].as_str().unwrap();
    assert!(note.contains(SHELL_WRITE_REASON), "{note}");
    assert!(note.contains("rejected by user"), "{note}");
    assert_eq!(reply["result"], json!({"decision":"decline"}));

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

    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let mut request = request(&session);
    request.permissions = Arc::new(CancelledApproval);
    request
        .tools
        .push(forge_provider_api::control::ControlToolDefinition {
            name: "agent_spawn",
            description: "fixture",
            input_schema: json!({}),
        });
    start(&provider, &session, &mut socket, request, "native-turn").await;
    let callback = json!({"id":23,"method":"item/tool/call","params":{
            "threadId":"compaction-thread","turnId":"native-turn",
            "callId":"delegate","tool":"agent_spawn","arguments":{}}});
    send(&mut socket, callback).await;
    let message = socket.next().await.unwrap().unwrap();
    let reply: Value = serde_json::from_str(message.to_text().unwrap()).unwrap();
    assert_eq!(reply["id"], 23);
    assert!(reply.get("error").is_some(), "{reply}");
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
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let mut input = request(&session);
    input.permissions = Arc::new(CancelledApproval);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "check-project";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let reply = receive(&mut socket).await;
    assert_eq!(reply["result"], json!({"decision":"cancel"}));
    let outcomes = command_results(&mut socket, &mut events, command).await;
    assert_eq!(outcomes, [ToolOutcome::Cancelled]);
    provider.shutdown(context()).await.unwrap();
}

/// A command the turn still waits on is foreground work, never a background terminal.
///
/// Codex can include a foreground command in its terminal list around a native interrupt.
#[tokio::test]
async fn terminal_inventory_omits_commands_of_unfinished_turns() {
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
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
            json!({"result":{"data":[
            {"processId":"waited","itemId":"waited-command","command":"check-project"},
            {"processId":"server","itemId":"earlier-command","command":"npm run dev"},
        ],"nextCursor":null}})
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
