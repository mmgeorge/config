use super::{AcpHandler, callbacks::AcpCallbacks};
use crate::events::ClientReply;
use crate::events::{Block, Body, Location, Reported, Tool};
use async_trait::async_trait;
use forge_provider_api::events;
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, ProviderPermissions};
use forge_provider_api::{InvocationScope, ProviderError};
use serde::Serialize;

#[derive(Serialize)]
#[serde(
    tag = "sessionUpdate",
    rename_all = "snake_case",
    rename_all_fields = "camelCase"
)]
enum FixtureEvent {
    ToolCall(Tool),
    ToolCallUpdate(Tool),
    AgentThoughtChunk {
        content: agent_client_protocol::v1::schema::ContentBlock,
    },
    AgentMessageChunk {
        content: agent_client_protocol::v1::schema::ContentBlock,
    },
    SubagentSpawned {
        subagent_session_id: &'static str,
    },
    SubagentStateUpdate {
        subagent_session_id: &'static str,
        state: &'static str,
    },
}

#[derive(Serialize)]
struct Command<'a> {
    command: &'a str,
}

#[derive(Serialize)]
struct ShellCommand<'a> {
    cmd: &'a str,
    shell: &'a str,
}

#[derive(Serialize)]
struct File<'a> {
    file_path: &'a str,
}

#[derive(Serialize)]
struct Search<'a> {
    query: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "PascalCase")]
struct McpCall<'a> {
    server_name: &'a str,
    tool_name: &'a str,
}

fn tool(id: &str, kind: &str, title: &str) -> Tool {
    let mut call = Tool::default();
    call.tool_call_id = id.into();
    call.kind = (!kind.is_empty()).then(|| kind.into());
    call.title = (!title.is_empty()).then(|| title.into());
    call
}

fn input(mut call: Tool, args: impl Serialize) -> Tool {
    call.raw_input = serde_json::to_value(args).unwrap();
    call
}

fn named(id: &str, name: &str) -> Tool {
    let mut call = tool(id, "", "");
    call.name = Some(name.into());
    call
}

fn mcp_call(server: &str, name: &str) -> Tool {
    let mut call = named("wrapped", "call_mcp_tool");
    call.kind = Some("execute".into());
    input(
        call,
        McpCall {
            server_name: server,
            tool_name: name,
        },
    )
}

fn status(id: &str, status: &str) -> Tool {
    let mut call = tool(id, "", "");
    call.status = Some(status.into());
    call
}

fn read_tool() -> Tool {
    input(
        tool("fixture-read", "read", "Read"),
        File {
            file_path: "fixture.txt",
        },
    )
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Notification<'a, T> {
    session_id: &'a str,
    update: T,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Permission<'a> {
    session_id: &'a str,
    tool_call: Tool,
    options: &'a [Choice],
}

#[derive(Clone, Copy, Serialize)]
#[serde(rename_all = "camelCase")]
struct Choice {
    kind: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    option_id: Option<&'static str>,
}

const ALLOW: Choice = Choice {
    kind: "allow_once",
    option_id: Some("allow"),
};
const DENY: Choice = Choice {
    kind: "reject_once",
    option_id: Some("deny"),
};
const OPTIONS: &[Choice] = &[ALLOW, DENY];

fn permission_frame(
    session_id: &str,
    tool_call: Tool,
    options: &[Choice],
) -> crate::events::ClientRequest {
    let params = serde_json::to_value(Permission {
        session_id,
        tool_call,
        options,
    })
    .unwrap();
    crate::events::ClientRequest::decode("session/request_permission", &params)
}

fn selected(reply: ClientReply) -> Option<String> {
    use agent_client_protocol::v1::schema::RequestPermissionOutcome;
    let ClientReply::Permission(reply) = reply else {
        panic!("expected a permission response");
    };
    match reply.outcome {
        RequestPermissionOutcome::Selected(choice) => Some(choice.option_id.to_string()),
        RequestPermissionOutcome::Cancelled => None,
        _ => panic!("unknown permission response"),
    }
}

/// Encode a complete transcript record for a replay or cursor test.
pub(super) fn transcript_line(kind: &str, content: &str) -> String {
    #[derive(Serialize)]
    struct Record<'a> {
        #[serde(rename = "type")]
        kind: &'a str,
        status: &'static str,
        content: &'a str,
    }
    serde_json::to_string(&Record {
        kind,
        status: "DONE",
        content,
    })
    .unwrap()
}
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct FixturePermissions {
    requests: Mutex<Vec<PermissionRequest>>,
    rejection: Mutex<Option<String>>,
}

#[async_trait]
impl ProviderPermissions for FixturePermissions {
    async fn authorize(
        &self,
        _: &InvocationScope,
        request: PermissionRequest,
    ) -> PermissionResponse {
        self.requests.lock().unwrap().push(request);
        if let Some(reason) = self.rejection.lock().unwrap().take() {
            return PermissionResponse::Deny {
                reason: Some(reason),
            };
        }
        PermissionResponse::Allow
    }

    async fn before_tool(&self, _: &InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
}

async fn activate() -> (
    Arc<AcpCallbacks>,
    Arc<FixturePermissions>,
    events::ProviderEventStream,
) {
    let state = Arc::new(AcpCallbacks::new(Arc::new(true.into()), String::new()));
    let permission = Arc::new(FixturePermissions::default());
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("fixture"),
        "exchange",
    );
    let binding = forge_provider_api::BindingId::new("fixture-binding").unwrap();
    let (sink, stream) = events::channel(binding, scope.clone());
    state
        .begin_native("root", sink, permission.clone())
        .await
        .unwrap();
    (state, permission, stream)
}

/// Begin the turn that follows the one `activate` opened.
async fn begin_next_turn(
    state: &AcpCallbacks,
    permission: Arc<FixturePermissions>,
) -> events::ProviderEventStream {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("fixture"),
        "next-exchange",
    );
    let binding = forge_provider_api::BindingId::new("fixture-binding").unwrap();
    let (sink, stream) = events::channel(binding, scope);
    state.begin_native("root", sink, permission).await.unwrap();
    stream
}

fn drain(stream: &mut events::ProviderEventStream) -> Vec<forge_provider_api::ProviderEvent> {
    std::iter::from_fn(|| stream.try_next().transpose())
        .map(|event| event.map(|event| event.event))
        .collect::<Result<Vec<_>, _>>()
        .unwrap()
}

/// Deliver one update on the active fixture session.
async fn session_update(state: &AcpCallbacks, update: impl Serialize) {
    send_child_update(state, "root", update).await;
}

async fn message_chunk(state: &AcpCallbacks, id: Option<&str>, text: &str) {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Chunk<'a> {
        session_update: &'static str,
        content: agent_client_protocol::v1::schema::ContentBlock,
        #[serde(skip_serializing_if = "Option::is_none")]
        message_id: Option<&'a str>,
    }
    let update = Chunk {
        session_update: "agent_message_chunk",
        content: text.into(),
        message_id: id,
    };
    session_update(state, update).await;
}

fn normal_outcome() -> forge_provider_api::turn::TurnOutcome {
    forge_provider_api::turn::TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
    }
}

/// Preserve the pending item through kind refinement, live output, and completion.
#[tokio::test]
async fn pending_tool_keeps_its_identity_through_execution() {
    use forge_provider_api::{
        FinishedItem, ItemEvent, ItemStart, ProviderEvent, TextUpdate, ToolItemEvent,
        tool::ToolSemantics,
    };

    let (state, _, mut stream) = activate().await;
    session_update(&state, FixtureEvent::ToolCall(tool("call", "", "Working"))).await;
    let events = drain(&mut stream);
    let item = events
        .iter()
        .find_map(|event| match event {
            ProviderEvent::Item {
                item_id,
                event: ItemEvent::Started(ItemStart::ToolCall(_)),
                ..
            } => Some(item_id),
            _ => None,
        })
        .expect("pending default-kind call is admitted immediately");
    assert!(!events.iter().any(|event| matches!(
        event,
        ProviderEvent::Item {
            event: ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted
            },
            ..
        }
    )));

    session_update(
        &state,
        FixtureEvent::ToolCallUpdate({
            let mut call = input(
                status("call", "in_progress"),
                Command {
                    command: "Get-Location",
                },
            );
            call.kind = Some("execute".into());
            call.raw_output = "working".into();
            call
        }),
    )
    .await;
    let events = drain(&mut stream);
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { item_id, event: ItemEvent::Tool { event: ToolItemEvent::ExecutionStarted }, .. } if item_id == item)));
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { item_id, event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Replace(output)) }, .. }
        if item_id == item && output == "working")));
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { item_id, event: ItemEvent::Tool { event: ToolItemEvent::DescriptorUpdated(descriptor) }, .. }
        if item_id == item && matches!(&descriptor.semantics, ToolSemantics::Command { text, .. } if text == "Get-Location"))));

    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("call", "completed")),
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item { item_id, event: ItemEvent::Completed(FinishedItem::ToolCall(_)), .. }
        if item_id == item)));
}

/// Native name and locations refine the existing descriptor and raw arguments retain their shape.
#[tokio::test]
async fn tool_metadata_refinement_preserves_location_and_native_arguments() {
    use forge_provider_api::{ItemEvent, ProviderEvent, ToolItemEvent, tool::ToolSemantics};

    let (state, _, mut stream) = activate().await;
    session_update(
        &state,
        FixtureEvent::ToolCall(input(
            tool("call", "read", "Reading configuration"),
            "false",
        )),
    )
    .await;
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate({
            let mut call = named("call", "read_file");
            call.locations = Some(Reported::Valid(vec![Reported::Valid(Location {
                path: "D:/config/README.md".into(),
                ..Default::default()
            })]));
            call
        }),
    )
    .await;
    let events = drain(&mut stream);
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::DescriptorUpdated(descriptor) }, .. }
        if descriptor.name == "read_file" && descriptor.arguments.value() == "false"
            && matches!(&descriptor.semantics, ToolSemantics::Read { paths, .. } if paths == &["D:/config/README.md"]))));
}

/// An omitted oldText denotes a new file, and an empty content snapshot clears previous content.
#[tokio::test]
async fn tool_content_replacement_clears_output_and_file_changes() {
    use forge_provider_api::{
        ItemEvent, ProviderEvent, TextUpdate, ToolItemEvent, change::ProviderChangeKind,
    };

    let (state, _, mut stream) = activate().await;
    session_update(
        &state,
        FixtureEvent::ToolCall({
            let mut call = tool("call", "edit", "Edit");
            call.status = Some("in_progress".into());
            call.content = Some(Reported::Valid(vec![
                Reported::Valid(Block::Diff {
                    path: "D:/config/new.txt".into(),
                    new_text: Some(Some("new\n".into())),
                    old_text: None,
                    extensions: Default::default(),
                }),
                Reported::Valid(Block::Content {
                    content: Some(Some(Body {
                        kind: "text".into(),
                        text: Some(Some("working".into())),
                        ..Default::default()
                    })),
                    extensions: Default::default(),
                }),
            ]));
            call
        }),
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Changes(changes) }, .. }
        if changes.files().iter().any(|change| change.kind == ProviderChangeKind::Add && change.path == "D:/config/new.txt"))));

    session_update(
        &state,
        FixtureEvent::ToolCallUpdate({
            let mut call = status("call", "completed");
            call.content = Some(Reported::Valid(Vec::new()));
            call
        }),
    )
    .await;
    let events = drain(&mut stream);
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Replace(output)) }, .. } if output.is_empty())));
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Changes(changes) }, .. } if changes.is_empty())));
}

/// An identical terminal frame is a no-op even when its result contains output.
#[tokio::test]
async fn tool_terminal_replay_does_not_publish_output_twice() {
    let (state, permission, mut stream) = activate().await;
    session_update(
        &state,
        FixtureEvent::ToolCall(tool("call", "other", "Tool")),
    )
    .await;
    let completed = FixtureEvent::ToolCallUpdate({
        let mut call = status("call", "completed");
        call.raw_output = "result".into();
        call
    });
    session_update(&state, &completed).await;
    assert!(!drain(&mut stream).is_empty());
    session_update(&state, &completed).await;
    assert!(drain(&mut stream).is_empty());
    state.finish(normal_outcome()).await.unwrap();
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("fixture"),
        "next-exchange",
    );
    let binding = forge_provider_api::BindingId::new("fixture-binding").unwrap();
    let (sink, mut stream) = events::channel(binding, scope);
    state.begin_native("root", sink, permission).await.unwrap();
    session_update(&state, completed).await;
    assert!(drain(&mut stream).is_empty());
}

/// Collect the classification each assistant message received, keyed by its completed text.
fn message_classifications(
    events: &[forge_provider_api::ProviderEvent],
) -> Vec<(String, Vec<forge_provider_api::MessageClassification>)> {
    let mut message_list: Vec<(
        forge_provider_api::ItemId,
        String,
        Vec<forge_provider_api::MessageClassification>,
    )> = Vec::new();
    for event in events {
        let forge_provider_api::ProviderEvent::Item { item_id, event, .. } = event else {
            continue;
        };
        match event {
            forge_provider_api::ItemEvent::Started(
                forge_provider_api::ItemStart::AgentMessage(start),
            ) => message_list.push((item_id.clone(), start.text.as_ref().clone(), Vec::new())),
            forge_provider_api::ItemEvent::Message {
                event: forge_provider_api::MessageItemEvent::Classified(classification),
            } => {
                if let Some((_, _, classification_list)) = message_list
                    .iter_mut()
                    .find(|(message_id, ..)| message_id == item_id)
                {
                    classification_list.push(*classification);
                }
            }
            forge_provider_api::ItemEvent::Completed(
                forge_provider_api::FinishedItem::AgentMessage(snapshot),
            ) => {
                if let Some((_, text, _)) = message_list
                    .iter_mut()
                    .find(|(message_id, ..)| message_id == item_id)
                {
                    text.clone_from(&snapshot.text);
                }
            }
            _ => {}
        }
    }
    message_list
        .into_iter()
        .map(|(_, text, classification_list)| (text, classification_list))
        .collect()
}

const COMMENTARY: forge_provider_api::MessageClassification =
    forge_provider_api::MessageClassification::Known(
        forge_provider_api::AgentMessageRole::Commentary,
    );
const RESPONSE: forge_provider_api::MessageClassification =
    forge_provider_api::MessageClassification::Known(
        forge_provider_api::AgentMessageRole::Response,
    );

/// A late tool update does not classify already-streaming final prose as commentary.
#[tokio::test]
async fn late_update_for_an_earlier_tool_keeps_the_final_answer_a_response() {
    let (state, _, mut stream) = activate().await;
    message_chunk(&state, None, "progress").await;
    session_update(
        &state,
        FixtureEvent::ToolCall(tool("abandoned", "search", "grep")),
    )
    .await;
    message_chunk(&state, None, "final answer").await;
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("abandoned", "failed")),
    )
    .await;
    state.finish(normal_outcome()).await.unwrap();

    assert_eq!(
        message_classifications(&drain(&mut stream)),
        vec![
            ("progress".to_owned(), vec![COMMENTARY]),
            ("final answer".to_owned(), vec![RESPONSE]),
        ]
    );
}

/// A reply that a background task triggers after the turn ended leaves the binding usable.
///
/// A scripted peer cannot order the reply after the turn's local settlement, so only the callbacks
/// can show that it is ignored rather than attributed to the finished turn.
#[tokio::test]
async fn reply_after_the_turn_ended_keeps_the_binding_usable() {
    let (state, permission, mut stream) = activate().await;
    message_chunk(&state, None, "The kiln is firing").await;
    state.finish(normal_outcome()).await.unwrap();
    drain(&mut stream);

    message_chunk(&state, None, "The kiln has cooled").await;
    session_update(
        &state,
        FixtureEvent::AgentThoughtChunk {
            content: "Checking the glaze".into(),
        },
    )
    .await;
    assert!(drain(&mut stream).is_empty());
    assert!(state.gate.binding_failure().await.is_none());

    let mut stream = begin_next_turn(&state, permission).await;
    message_chunk(&state, None, "Unloading the shelves").await;
    state.finish(normal_outcome()).await.unwrap();
    assert_eq!(
        message_classifications(&drain(&mut stream)),
        vec![("Unloading the shelves".to_owned(), vec![RESPONSE])]
    );
}

/// Get the only notice in a batch that contains nothing else.
fn only_notice(events: &[forge_provider_api::ProviderEvent]) -> &str {
    use forge_provider_api::{ProviderConnectionEvent, ProviderEvent};
    match events {
        [
            ProviderEvent::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            },
        ] => warning.message.as_str(),
        _ => panic!("expected exactly one notice: {events:?}"),
    }
}

/// Refuse a tool call that starts after the turn ended, and keep refusing it in the next turn.
///
/// A scripted peer cannot order the call after the turn's local settlement, so only the callbacks
/// can show that it neither joins a turn nor invalidates the binding.
#[tokio::test]
async fn tool_call_after_the_turn_ended_is_refused_once() {
    let (state, permission, mut stream) = activate().await;
    session_update(&state, FixtureEvent::ToolCall(read_tool())).await;
    state.finish(normal_outcome()).await.unwrap();
    drain(&mut stream);

    // A replay for the finished turn's own tool reports nothing.
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("fixture-read", "completed")),
    )
    .await;
    assert!(drain(&mut stream).is_empty());

    session_update(
        &state,
        FixtureEvent::ToolCall(input(
            tool("late", "execute", "Run"),
            Command {
                command: "sweep kiln",
            },
        )),
    )
    .await;
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("late", "in_progress")),
    )
    .await;
    let response = state
        .request(permission_frame("root", tool("late", "", ""), OPTIONS))
        .await
        .unwrap();
    assert_eq!(selected(response), None);
    assert!(only_notice(&drain(&mut stream)).contains("sweep kiln"));
    assert!(state.gate.binding_failure().await.is_none());

    let mut stream = begin_next_turn(&state, permission.clone()).await;
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("late", "completed")),
    )
    .await;
    let response = state
        .request(permission_frame("root", tool("late", "", ""), OPTIONS))
        .await
        .unwrap();
    assert_eq!(selected(response), None);
    assert!(permission.requests.lock().unwrap().is_empty());
    message_chunk(&state, None, "Kiln unloaded").await;
    state.finish(normal_outcome()).await.unwrap();
    assert_eq!(
        message_classifications(&drain(&mut stream)),
        vec![("Kiln unloaded".to_owned(), vec![RESPONSE])]
    );
}

/// Cancel a permission request that arrives after the turn ended without consulting policy.
#[tokio::test]
async fn permission_request_after_the_turn_ended_is_cancelled() {
    let unannounced = input(
        tool("unannounced", "execute", "Run"),
        Command {
            command: "sweep kiln",
        },
    );
    let announced = input(
        tool("announced", "execute", "Run"),
        Command {
            command: "stack shelves",
        },
    );
    for (requested, name) in [
        (unannounced, "sweep kiln"),
        // The request can name a tool of the finished turn by ID alone.
        (tool("announced", "", ""), "stack shelves"),
    ] {
        let (state, permission, mut stream) = activate().await;
        session_update(&state, FixtureEvent::ToolCall(announced.clone())).await;
        state.finish(normal_outcome()).await.unwrap();
        drain(&mut stream);

        let response = state
            .request(permission_frame("root", requested, OPTIONS))
            .await
            .unwrap();
        assert_eq!(selected(response), None);
        assert!(permission.requests.lock().unwrap().is_empty());
        assert!(only_notice(&drain(&mut stream)).contains(name));
        assert!(state.gate.binding_failure().await.is_none());

        // The next prompt's own tool still reaches policy.
        let _stream = begin_next_turn(&state, permission.clone()).await;
        let response = state
            .request(permission_frame("root", read_tool(), OPTIONS))
            .await
            .unwrap();
        assert_eq!(selected(response).as_deref(), Some("allow"));
        assert_eq!(permission.requests.lock().unwrap().len(), 1);
    }
}

/// An interrupted turn settles its pending prose as a completed turn does.
///
/// Harness hides an interrupted response and keeps other prose, so prose left unclassified at
/// an interruption stayed in the transcript while other providers' interrupted replies left it.
#[tokio::test]
async fn interrupted_turn_classifies_its_last_prose_as_the_response() {
    let (state, _, mut stream) = activate().await;
    message_chunk(&state, Some("msg-1"), "progress").await;
    message_chunk(&state, Some("msg-2"), "partial answer").await;
    state
        .finish(forge_provider_api::turn::TurnOutcome::Interrupted)
        .await
        .unwrap();

    let events = drain(&mut stream);

    assert_eq!(
        message_classifications(&events),
        vec![
            ("progress".to_owned(), vec![COMMENTARY]),
            ("partial answer".to_owned(), vec![RESPONSE]),
        ]
    );
    assert!(events.iter().any(|event| matches!(event,
        forge_provider_api::ProviderEvent::Item { event: forge_provider_api::ItemEvent::Completed(forge_provider_api::FinishedItem::AgentMessage(forge_provider_api::MessageSnapshot { text, outcome })), .. }
            if text.as_str() == "partial answer" && *outcome == forge_provider_api::MessageOutcome::Interrupted)));
}

#[tokio::test]
async fn native_message_ids_split_adjacent_prose_into_separate_messages() {
    let (state, _, mut stream) = activate().await;
    for (native_message_id, text) in [
        (Some("msg-1"), "first "),
        (Some("msg-1"), "message"),
        (Some("msg-2"), "second message"),
        (None, " without"),
        (None, " an id"),
    ] {
        message_chunk(&state, native_message_id, text).await;
    }
    state.finish(normal_outcome()).await.unwrap();

    assert_eq!(
        message_classifications(&drain(&mut stream)),
        vec![
            ("first message".to_owned(), vec![COMMENTARY]),
            ("second message".to_owned(), vec![COMMENTARY]),
            (" without an id".to_owned(), vec![RESPONSE]),
        ]
    );
}

/// Reconcile anonymous wire text only when native history proves the whole item.
struct TranscriptReplay<'a> {
    message_id: Option<&'a str>,
    reply: Option<&'a str>,
    wire_tail: &'a str,
    trailing_thought: bool,
}

impl TranscriptReplay<'_> {
    async fn check(
        &self,
        outcome: forge_provider_api::turn::TurnOutcome,
        expected: &[(&str, forge_provider_api::MessageOutcome)],
    ) {
        let (state, _, mut stream) = activate().await;
        let directory = tempfile::tempdir().unwrap();
        let session_id = "35b67ea7-0c3f-4fcb-b3c0-8932fa0a064e";
        let logs = directory
            .path()
            .join("antigravity-cli/brain")
            .join(session_id)
            .join(".system_generated/logs");
        std::fs::create_dir_all(&logs).unwrap();
        let path = crate::events::transcript::path(directory.path(), session_id).unwrap();
        let history = crate::events::transcript::TranscriptCursor::capture(&path)
            .await
            .unwrap();
        let mut rows = vec![
            transcript_line("USER_INPUT", "original prompt"),
            transcript_line("PLANNER_RESPONSE", "first\n\nstill first"),
            transcript_line("USER_INPUT", "steer"),
            transcript_line("SYSTEM_MESSAGE", "runtime metadata"),
        ];
        if let Some(reply) = self.reply {
            rows.push(transcript_line("PLANNER_RESPONSE", reply));
        }
        if self.trailing_thought {
            #[derive(Serialize)]
            struct Thought {
                r#type: &'static str,
                status: &'static str,
                thinking: &'static str,
            }
            rows.push(
                serde_json::to_string(&Thought {
                    r#type: "PLANNER_RESPONSE",
                    status: "DONE",
                    thinking: "thinking",
                })
                .unwrap(),
            );
        }
        if matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted) {
            rows.push(transcript_line("ERROR_MESSAGE", "stopped"));
        }
        let records = rows
            .into_iter()
            .map(|row| format!("{row}\n"))
            .collect::<String>();
        std::fs::write(logs.join("transcript_full.jsonl"), records).unwrap();
        std::fs::write(logs.join("transcript.jsonl"), "abbreviated record\n").unwrap();
        for text in ["first\n\nstill ", "first", self.wire_tail] {
            message_chunk(&state, self.message_id, text).await;
        }
        if self.trailing_thought {
            session_update(
                &state,
                FixtureEvent::AgentThoughtChunk {
                    content: "thinking".into(),
                },
            )
            .await;
        }
        state
            .finish_with_transcript(outcome, Some(history))
            .await
            .unwrap();

        let events = drain(&mut stream);
        assert_reply_sequence(&events, expected);
    }
}

fn assert_reply_sequence(
    events: &[forge_provider_api::ProviderEvent],
    expected: &[(&str, forge_provider_api::MessageOutcome)],
) {
    let completed = events
        .iter()
        .enumerate()
        .filter_map(|(index, event)| match event {
            forge_provider_api::ProviderEvent::Item {
                item_id,
                event:
                    forge_provider_api::ItemEvent::Completed(
                        forge_provider_api::FinishedItem::AgentMessage(message),
                    ),
                ..
            } => Some((index, item_id, message)),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(
        completed
            .iter()
            .map(|(_, _, message)| (message.text.as_str(), message.outcome))
            .collect::<Vec<_>>(),
        expected,
    );
    for &(index, completed_id, snapshot) in completed.iter().skip(1) {
        let start = events[..index]
            .iter()
            .find_map(|event| match event {
                forge_provider_api::ProviderEvent::Item {
                    item_id,
                    event:
                        forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::AgentMessage(start),
                        ),
                    ..
                } if item_id == completed_id => Some(start),
                _ => None,
            })
            .expect("recovered reply starts before it completes");
        assert_eq!(start.text, snapshot.text);
    }
}

#[tokio::test]
async fn native_transcript_splits_only_exact_anonymous_replies() {
    use forge_provider_api::MessageOutcome::Completed;
    for (message_id, reply, expected) in [
        (
            None,
            "second",
            vec![("first\n\nstill first", Completed), ("second", Completed)],
        ),
        (
            None,
            "different",
            vec![("first\n\nstill first\n\nsecond", Completed)],
        ),
        (
            Some("wire-id"),
            "second",
            vec![("first\n\nstill first\n\nsecond", Completed)],
        ),
    ] {
        TranscriptReplay {
            message_id,
            reply: Some(reply),
            wire_tail: "\n\nsecond",
            trailing_thought: false,
        }
        .check(normal_outcome(), &expected)
        .await;
    }
}

#[tokio::test]
async fn interruption_preserves_the_recorded_prefix_and_marks_only_unfinished_prose() {
    use forge_provider_api::MessageOutcome::{Completed, Interrupted};
    use forge_provider_api::turn::TurnOutcome;
    let prefix = ("first\n\nstill first", Completed);
    for (reply, wire_tail, expected) in [
        (
            Some("second"),
            "\n\nsecond",
            vec![prefix, ("second", Interrupted)],
        ),
        (
            None,
            "\n\n継続\n\n…",
            vec![prefix, ("継続\n\n…", Interrupted)],
        ),
        (
            None,
            "\nsecond",
            vec![("first\n\nstill first\nsecond", Interrupted)],
        ),
    ] {
        TranscriptReplay {
            message_id: None,
            reply,
            wire_tail,
            trailing_thought: false,
        }
        .check(TurnOutcome::Interrupted, &expected)
        .await;
    }
}

#[tokio::test]
async fn interruption_after_a_recorded_reply_keeps_it_complete_even_with_a_trailing_thought() {
    for trailing_thought in [false, true] {
        TranscriptReplay {
            message_id: None,
            reply: None,
            wire_tail: "",
            trailing_thought,
        }
        .check(
            forge_provider_api::turn::TurnOutcome::Interrupted,
            &[(
                "first\n\nstill first",
                forge_provider_api::MessageOutcome::Completed,
            )],
        )
        .await;
    }
}

#[tokio::test]
async fn native_permission_callback_receives_a_normalized_target_and_once_choice() {
    let (state, permission, _stream) = activate().await;
    session_update(
        &state,
        FixtureEvent::ToolCall(input(
            tool("edit-1", "edit", "Edit"),
            File {
                file_path: "src/main.rs",
            },
        )),
    )
    .await;
    let response = state
        .request(permission_frame("root", tool("edit-1", "", ""), OPTIONS))
        .await
        .unwrap();
    assert_eq!(selected(response).as_deref(), Some("allow"));
    let received_requests = permission.requests.lock().unwrap();
    assert_eq!(received_requests.len(), 1);
    assert!(
        matches!(received_requests[0].target_list.as_slice(), [forge_provider_api::permissions::PermissionTarget::Write { path }] if path == "src/main.rs")
    );
}

/// A failed command after reject_once was never executed. Keep its host reason.
#[tokio::test]
async fn antigravity_denial_keeps_the_host_reason() {
    use forge_provider_api::{FinishedItem, ItemEvent, ProviderEvent, ToolOutcome};

    let (state, permissions, mut stream) = activate().await;
    *permissions.rejection.lock().unwrap() = Some("Harness refused the command".into());
    session_update(
        &state,
        FixtureEvent::ToolCall(input(
            tool("command", "execute", "Run"),
            Command {
                command: "echo sample",
            },
        )),
    )
    .await;
    let response = state
        .request(permission_frame("root", tool("command", "", ""), OPTIONS))
        .await
        .unwrap();
    assert_eq!(selected(response).as_deref(), Some("deny"));
    session_update(
        &state,
        FixtureEvent::ToolCallUpdate(status("command", "failed")),
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item {
            event: ItemEvent::Completed(FinishedItem::CommandExecution(tool)), ..
        } if matches!(&tool.outcome, ToolOutcome::Denied { reason }
            if reason.as_str() == "Harness refused the command")
    )));
}

/// Forward an external MCP call to policy under the launched server's identity.
#[tokio::test]
async fn native_mcp_permission_resolves_the_launched_server() {
    let (state, permission, _stream) = activate().await;
    state
        .set_mcp_server_names(vec!["project_tools".into()])
        .unwrap();

    let response = state
        .request(permission_frame(
            "root",
            mcp_call("project_tools", "read_item"),
            OPTIONS,
        ))
        .await
        .unwrap();
    assert_eq!(selected(response).as_deref(), Some("allow"));
    let received_requests = permission.requests.lock().unwrap();
    assert_eq!(received_requests.len(), 1);
    assert_eq!(
        received_requests[0].target_list,
        vec![forge_provider_api::permissions::PermissionTarget::Mcp {
            target: "project_tools/read_item".into(),
        }]
    );
}

/// Allow delivery to the mounted host endpoint without asking its ACP policy callback again.
#[tokio::test]
async fn native_host_mcp_uses_http_permission_boundary() {
    let (state, permission, _stream) = activate().await;
    state
        .set_mcp_server_names(vec![crate::tools::permission::HOST_TOOL_SERVER.into()])
        .unwrap();
    for tool_call in [
        input(
            named("host-catalog", "ToolSearch"),
            Search {
                query: "select:mcp__forge-harness-control__harness_config",
            },
        ),
        named("host-call", "mcp_forge-harness-control_harness_config"),
        mcp_call(crate::tools::permission::HOST_TOOL_SERVER, "harness_config"),
    ] {
        let response = state
            .request(permission_frame("root", tool_call, OPTIONS))
            .await
            .unwrap();
        assert_eq!(selected(response).as_deref(), Some("allow"));
    }
    assert!(permission.requests.lock().unwrap().is_empty());
}

/// Reject native options before the host can record a durable decision.
#[tokio::test]
async fn native_permission_rejects_unusable_once_options_before_policy() {
    let (state, permission, _stream) = activate().await;
    for options in [
        vec![ALLOW],
        vec![
            Choice {
                option_id: None,
                ..ALLOW
            },
            DENY,
        ],
        vec![
            ALLOW,
            Choice {
                option_id: ALLOW.option_id,
                ..DENY
            },
        ],
        vec![
            ALLOW,
            Choice {
                option_id: Some("another"),
                ..ALLOW
            },
            DENY,
        ],
    ] {
        let response = state
            .request(permission_frame("root", read_tool(), &options))
            .await
            .unwrap();
        assert_eq!(selected(response), None);
    }
    assert!(permission.requests.lock().unwrap().is_empty());
}

/// Pass the command and shell from encoded native arguments to policy.
#[tokio::test]
async fn native_permission_preserves_encoded_command_and_reported_shell() {
    let (state, permission, _stream) = activate().await;
    let response = state
        .request(permission_frame(
            "root",
            input(
                tool("fixture-command", "execute", "Run"),
                serde_json::to_string(&ShellCommand {
                    cmd: "Get-Date",
                    shell: "pwsh",
                })
                .unwrap(),
            ),
            OPTIONS,
        ))
        .await
        .unwrap();
    assert_eq!(selected(response).as_deref(), Some("allow"));
    assert_eq!(
        permission.requests.lock().unwrap()[0].target_list,
        vec![forge_provider_api::permissions::PermissionTarget::Command {
            command: "Get-Date".into(),
            shell: Some(forge_shell::shell::CommandShell::PowerShell),
        }]
    );
}

/// Keep child messages and tools on the announced turn without sharing root authority.
#[tokio::test]
async fn native_child_records_only_linked_activity() {
    use forge_provider_api::{
        AgentEvent, AgentLifecycleEvent, AgentOutcome, FinishedItem, ItemEvent, ProviderEvent,
    };
    let (state, permission, mut stream) = activate().await;
    let directory = tempfile::tempdir().unwrap();
    state.enable_child_events(directory.path());
    let spawn = || FixtureEvent::SubagentSpawned {
        subagent_session_id: "orchard",
    };
    session_update(
        &state,
        FixtureEvent::SubagentSpawned {
            subagent_session_id: "root",
        },
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Provider { event: forge_provider_api::ProviderConnectionEvent::Warning(warning) }
            if warning.message.as_str().contains("Main as its own child")
    )));
    session_update(&state, spawn()).await;
    let address = state.address("orchard").await.unwrap();
    assert_ne!(
        address.thread_id,
        state.address("root").await.unwrap().thread_id
    );
    assert_eq!(
        selected(child_fixture_permission(&state, "orchard").await),
        None
    );
    assert!(permission.requests.lock().unwrap().is_empty());
    send_child_update(&state, "orchard", FixtureEvent::ToolCall(read_tool())).await;
    send_child_update(
        &state,
        "orchard",
        FixtureEvent::ToolCallUpdate(status("fixture-read", "completed")),
    )
    .await;
    send_child_update(
        &state,
        "orchard",
        FixtureEvent::AgentMessageChunk {
            content: "ripe".into(),
        },
    )
    .await;
    session_update(
        &state,
        FixtureEvent::SubagentStateUpdate {
            subagent_session_id: "orchard",
            state: "completed",
        },
    )
    .await;
    let events = drain(&mut stream);
    assert!(
        events
            .iter()
            .any(|event| matches!(event, ProviderEvent::Item {
        thread_id, event: ItemEvent::Completed(FinishedItem::ToolCall(_)), ..
    } if *thread_id == address.thread_id))
    );
    assert!(
        events
            .iter()
            .any(|event| matches!(event, ProviderEvent::Item {
        thread_id, event: ItemEvent::Completed(FinishedItem::AgentMessage(reply)), ..
    } if *thread_id == address.thread_id && reply.text.as_str() == "ripe"))
    );
    assert!(matches!(
        events.last(),
        Some(ProviderEvent::Agent {
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished {
                    outcome: AgentOutcome::Completed,
                    ..
                }
            },
            ..
        })
    ));
    assert!(events.iter().all(|event| !matches!(event,
        ProviderEvent::Item { thread_id, .. } if *thread_id != address.thread_id
    )));
    session_update(&state, spawn()).await;
    send_child_update(
        &state,
        "orchard",
        FixtureEvent::AgentMessageChunk {
            content: "late".into(),
        },
    )
    .await;
    assert!(drain(&mut stream).is_empty());
}

/// Recover only a newly linked answer, leaving old logs and streamed replies alone.
#[tokio::test]
async fn native_child_recovers_missing_answer_from_new_log() {
    use forge_provider_api::MessageOutcome::Completed;
    let directory = tempfile::tempdir().unwrap();
    std::fs::create_dir(directory.path().join("antigravity-cli")).unwrap();
    let (state, _, mut stream) = activate().await;
    state.enable_child_events(directory.path());
    for (id, existing, streamed) in [
        ("71dcc5c5-f347-492a-b383-74251c18b313", false, false),
        ("22fbc3aa-5c09-4cf8-b9d8-693e1cc74bed", true, false),
        ("cd8b750b-e206-40ae-9311-e749f9ac5bc0", false, true),
    ] {
        let path = crate::events::transcript::path(directory.path(), id).unwrap();
        let write = || {
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            let prompt = transcript_line("USER_INPUT", "Find a fruit");
            let reply = transcript_line("PLANNER_RESPONSE", "pear");
            std::fs::write(&path, format!("{prompt}\n{reply}\n")).unwrap();
        };
        if existing {
            write()
        }
        session_update(
            &state,
            FixtureEvent::SubagentSpawned {
                subagent_session_id: id,
            },
        )
        .await;
        if !existing {
            write()
        }
        if streamed {
            send_child_update(
                &state,
                id,
                FixtureEvent::AgentMessageChunk {
                    content: "plum".into(),
                },
            )
            .await;
        }
        session_update(
            &state,
            FixtureEvent::SubagentStateUpdate {
                subagent_session_id: id,
                state: "completed",
            },
        )
        .await;
        let expected = if existing {
            vec![]
        } else {
            vec![(if streamed { "plum" } else { "pear" }, Completed)]
        };
        assert_reply_sequence(&drain(&mut stream), &expected);
    }
}

/// The tool boundary establishes that the earlier prose was commentary.
#[tokio::test]
async fn native_child_recovers_final_reply_after_tool_commentary() {
    use forge_provider_api::MessageOutcome::Completed;
    let directory = tempfile::tempdir().unwrap();
    std::fs::create_dir(directory.path().join("antigravity-cli")).unwrap();
    let (state, _, mut stream) = activate().await;
    state.enable_child_events(directory.path());
    let id = "d6e5ad7b-56ac-4c4b-bb28-0439102b73df";
    session_update(
        &state,
        FixtureEvent::SubagentSpawned {
            subagent_session_id: id,
        },
    )
    .await;
    let commentary = FixtureEvent::AgentMessageChunk {
        content: "Checking".into(),
    };
    send_child_update(&state, id, commentary).await;
    send_child_update(&state, id, FixtureEvent::ToolCall(read_tool())).await;
    let completed = FixtureEvent::ToolCallUpdate(status("fixture-read", "completed"));
    send_child_update(&state, id, completed).await;
    let path = crate::events::transcript::path(directory.path(), id).unwrap();
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    let prompt = transcript_line("USER_INPUT", "Find a fruit");
    let reply = transcript_line("PLANNER_RESPONSE", "apple");
    std::fs::write(path, format!("{prompt}\n{reply}\n")).unwrap();
    let end = FixtureEvent::SubagentStateUpdate {
        subagent_session_id: id,
        state: "completed",
    };
    session_update(&state, end).await;
    assert_reply_sequence(
        &drain(&mut stream),
        &[("Checking", Completed), ("apple", Completed)],
    );
}

/// Reject both unregistered and announced child traffic without negotiation.
#[tokio::test]
async fn native_child_work_preserves_root_authority() {
    let (state, permission, mut stream) = activate().await;
    send_child_update(
        &state,
        "unregistered-child",
        FixtureEvent::ToolCall(read_tool()),
    )
    .await;
    assert_eq!(
        selected(child_fixture_permission(&state, "unregistered-child").await),
        None
    );
    assert!(!state.execution_started().await);
    assert!(drain(&mut stream).is_empty());
    assert!(permission.requests.lock().unwrap().is_empty());

    send_child_update(
        &state,
        "root",
        FixtureEvent::SubagentSpawned {
            subagent_session_id: "child",
        },
    )
    .await;
    assert!(state.address("child").await.is_none());
    send_child_update(&state, "child", FixtureEvent::ToolCall(read_tool())).await;
    send_child_update(
        &state,
        "root",
        FixtureEvent::SubagentStateUpdate {
            subagent_session_id: "child",
            state: "completed",
        },
    )
    .await;
    assert!(state.address("child").await.is_none());
    send_child_update(
        &state,
        "child",
        FixtureEvent::ToolCallUpdate(status("fixture-read", "completed")),
    )
    .await;
    assert_eq!(
        selected(child_fixture_permission(&state, "child").await),
        None
    );
    assert!(!state.execution_started().await);
    assert!(drain(&mut stream).is_empty());
    assert!(permission.requests.lock().unwrap().is_empty());

    assert_eq!(
        selected(child_fixture_permission(&state, "root").await).as_deref(),
        Some("allow")
    );
    assert_eq!(permission.requests.lock().unwrap().len(), 1);
}

/// Deliver a session update with the native envelope's original session identity.
async fn send_child_update(state: &AcpCallbacks, session: &str, update: impl Serialize) {
    state
        .notification(
            "session/update",
            &serde_json::to_value(Notification {
                session_id: session,
                update,
            })
            .unwrap(),
        )
        .await
        .unwrap();
}

/// Request a read with valid ACP options so session ownership determines whether it reaches policy.
async fn child_fixture_permission(state: &AcpCallbacks, session: &str) -> ClientReply {
    state
        .request(permission_frame(session, read_tool(), OPTIONS))
        .await
        .unwrap()
}
