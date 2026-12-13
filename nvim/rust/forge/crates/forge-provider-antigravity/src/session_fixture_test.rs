use super::{AcpHandler, AcpKind, session::AcpSessionState};
use async_trait::async_trait;
use forge_provider_api::events;
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, ProviderPermissions};
use forge_provider_api::{InvocationScope, ProviderError};
use serde_json::json;
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct FixturePermissions {
    observed: Mutex<Vec<PermissionRequest>>,
    rejection: Mutex<Option<String>>,
}

#[async_trait]
impl ProviderPermissions for FixturePermissions {
    async fn authorize(
        &self,
        _: &InvocationScope,
        request: PermissionRequest,
    ) -> PermissionResponse {
        self.observed.lock().unwrap().push(request);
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

async fn activate(
    kind: AcpKind,
) -> (
    Arc<AcpSessionState>,
    Arc<FixturePermissions>,
    events::ProviderEventStream,
) {
    let state = Arc::new(AcpSessionState::new_native(kind, String::new()));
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

fn drain(stream: &mut events::ProviderEventStream) -> Vec<forge_provider_api::ProviderEvent> {
    std::iter::from_fn(|| stream.try_next().transpose())
        .map(|event| event.map(|event| event.event))
        .collect::<Result<Vec<_>, _>>()
        .unwrap()
}

/// Deliver one update on the active fixture session.
async fn session_update(state: &AcpSessionState, update: serde_json::Value) {
    state
        .notification(
            "session/update",
            json!({"sessionId":"root","update":update}),
        )
        .await
        .unwrap();
}

async fn message_chunk(state: &AcpSessionState, id: Option<&str>, text: &str) {
    let mut update = json!({
        "sessionUpdate":"agent_message_chunk","content":{"type":"text","text":text}
    });
    if let Some(id) = id {
        update["messageId"] = json!(id);
    }
    session_update(state, update).await;
}

fn normal_completion() -> forge_provider_api::turn::TurnOutcome {
    forge_provider_api::turn::TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
    }
}

/// Preserve the pending item through kind refinement, live output, and completion.
#[tokio::test]
async fn pending_tool_keeps_its_identity_through_execution() {
    use forge_provider_api::{
        ItemCompletion, ItemEvent, ItemStart, ProviderEvent, TextUpdate, ToolItemEvent,
        tool::ToolSemantics,
    };

    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    session_update(
        &state,
        json!({"sessionUpdate":"tool_call","toolCallId":"call","title":"Working"}),
    )
    .await;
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

    session_update(&state, json!({"sessionUpdate":"tool_call_update","toolCallId":"call","kind":"execute","rawInput":{"command":"Get-Location"},"status":"in_progress","rawOutput":"working"})).await;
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
        json!({"sessionUpdate":"tool_call_update","toolCallId":"call","status":"completed"}),
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item { item_id, event: ItemEvent::Completed(ItemCompletion::ToolCall(_)), .. }
        if item_id == item)));
}

/// Native name and locations refine the existing descriptor and raw arguments retain their shape.
#[tokio::test]
async fn tool_metadata_refinement_preserves_location_and_native_arguments() {
    use forge_provider_api::{ItemEvent, ProviderEvent, ToolItemEvent, tool::ToolSemantics};

    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    session_update(&state, json!({"sessionUpdate":"tool_call","toolCallId":"call","kind":"read","title":"Reading configuration","rawInput":"false"})).await;
    session_update(&state, json!({"sessionUpdate":"tool_call_update","toolCallId":"call","name":"read_file","locations":[{"path":"D:/config/README.md"}]})).await;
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

    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    session_update(&state, json!({"sessionUpdate":"tool_call","toolCallId":"call","kind":"edit","title":"Edit","status":"in_progress",
        "content":[{"type":"diff","path":"D:/config/new.txt","newText":"new\n"},{"type":"content","content":{"type":"text","text":"working"}}]})).await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Changes(changes) }, .. }
        if changes.files().iter().any(|change| change.kind == ProviderChangeKind::Add && change.path == "D:/config/new.txt"))));

    session_update(&state, json!({"sessionUpdate":"tool_call_update","toolCallId":"call","status":"completed","content":[]})).await;
    let events = drain(&mut stream);
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Replace(output)) }, .. } if output.is_empty())));
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Changes(changes) }, .. } if changes.is_empty())));
}

/// An identical terminal frame is a no-op even when its result contains output.
#[tokio::test]
async fn tool_terminal_replay_does_not_publish_output_twice() {
    let (state, permission, mut stream) = activate(AcpKind::Antigravity).await;
    session_update(
        &state,
        json!({"sessionUpdate":"tool_call","toolCallId":"call","kind":"other","title":"Tool"}),
    )
    .await;
    let completed = json!({"sessionUpdate":"tool_call_update","toolCallId":"call","status":"completed","rawOutput":"result"});
    session_update(&state, completed.clone()).await;
    assert!(!drain(&mut stream).is_empty());
    session_update(&state, completed.clone()).await;
    assert!(drain(&mut stream).is_empty());
    state.finish(normal_completion()).await.unwrap();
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

#[tokio::test]
async fn native_message_and_tool_updates_publish_normalized_addresses_and_outcomes() {
    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    message_chunk(&state, None, "wire answer").await;
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call","toolCallId":"edit-1","kind":"edit","title":"Edit file",
            "content":[{"type":"diff","path":"src/main.rs","oldText":"old\n","newText":"new\n"}]
        }),
    )
    .await;
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call_update","toolCallId":"edit-1","status":"completed"
        }),
    )
    .await;
    state.finish(normal_completion()).await.unwrap();

    let events = drain(&mut stream);
    assert!(!events.iter().any(|event| matches!(
        event,
        forge_provider_api::ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(_),
            ..
        }
    )));

    assert!(events.iter().any(|event| matches!(event,
        forge_provider_api::ProviderEvent::Item { event: forge_provider_api::ItemEvent::Completed(forge_provider_api::ItemCompletion::AgentMessage(forge_provider_api::MessageCompletion { text, .. })), .. }
            if text.as_str() == "wire answer")));
    assert!(events.iter().any(|event| matches!(event,
        forge_provider_api::ProviderEvent::Item { event: forge_provider_api::ItemEvent::Tool { event: forge_provider_api::ToolItemEvent::Changes(changes) }, .. }
            if changes.files().iter().any(|change| change.path == "src/main.rs"))));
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
                forge_provider_api::ItemCompletion::AgentMessage(completion),
            ) => {
                if let Some((_, text, _)) = message_list
                    .iter_mut()
                    .find(|(message_id, ..)| message_id == item_id)
                {
                    text.clone_from(&completion.text);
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
    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    message_chunk(&state, None, "progress").await;
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call","toolCallId":"abandoned","kind":"search","title":"grep"
        }),
    )
    .await;
    message_chunk(&state, None, "final answer").await;
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call_update","toolCallId":"abandoned","status":"failed"
        }),
    )
    .await;
    state.finish(normal_completion()).await.unwrap();

    assert_eq!(
        message_classifications(&drain(&mut stream)),
        vec![
            ("progress".to_owned(), vec![COMMENTARY]),
            ("final answer".to_owned(), vec![RESPONSE]),
        ]
    );
}

/// An interrupted turn settles its pending prose as a completed turn does.
///
/// Harness hides an interrupted response and keeps other prose, so prose left unclassified at
/// an interruption stayed in the transcript while other providers' interrupted replies left it.
#[tokio::test]
async fn interrupted_turn_classifies_its_last_prose_as_the_response() {
    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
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
        forge_provider_api::ProviderEvent::Item { event: forge_provider_api::ItemEvent::Completed(forge_provider_api::ItemCompletion::AgentMessage(forge_provider_api::MessageCompletion { text, outcome })), .. }
            if text.as_str() == "partial answer" && *outcome == forge_provider_api::MessageOutcome::Interrupted)));
}

#[tokio::test]
async fn native_message_ids_split_adjacent_prose_into_separate_messages() {
    let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
    for (native_message_id, text) in [
        (Some("msg-1"), "first "),
        (Some("msg-1"), "message"),
        (Some("msg-2"), "second message"),
        (None, " without"),
        (None, " an id"),
    ] {
        message_chunk(&state, native_message_id, text).await;
    }
    state.finish(normal_completion()).await.unwrap();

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
        let (state, _, mut stream) = activate(AcpKind::Antigravity).await;
        let directory = tempfile::tempdir().unwrap();
        let session_id = "35b67ea7-0c3f-4fcb-b3c0-8932fa0a064e";
        let logs = directory
            .path()
            .join("antigravity-cli/brain")
            .join(session_id)
            .join(".system_generated/logs");
        std::fs::create_dir_all(&logs).unwrap();
        let path = super::transcript::path(directory.path(), session_id).unwrap();
        let history = super::transcript::TranscriptCursor::capture(&path)
            .await
            .unwrap();
        let mut rows = vec![
            json!({"type":"USER_INPUT","status":"DONE","content":"original prompt"}),
            json!({"type":"PLANNER_RESPONSE","status":"DONE","thinking":"considering",
                "tool_calls":[{"name":"read_file","args":{"path":"example.txt"}}]}),
            json!({"type":"PLANNER_RESPONSE","status":"DONE","content":"first\n\nstill first"}),
            json!({"type":"USER_INPUT","status":"DONE","content":"steer"}),
            json!({"type":"SYSTEM_MESSAGE","status":"DONE","content":"runtime metadata"}),
        ];
        if let Some(reply) = self.reply {
            rows.push(json!({"type":"PLANNER_RESPONSE","status":"DONE","content":reply}));
        }
        if self.trailing_thought {
            rows.push(json!({"type":"PLANNER_RESPONSE","status":"DONE","thinking":"thinking"}));
        }
        if matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted) {
            rows.push(json!({"type":"ERROR_MESSAGE","status":"DONE","content":"stopped"}));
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
            session_update(&state, json!({
                "sessionUpdate":"agent_thought_chunk","content":{"type":"text","text":"thinking"}
            })).await;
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
                        forge_provider_api::ItemCompletion::AgentMessage(message),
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
    for &(index, completed_id, completion) in completed.iter().skip(1) {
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
        assert_eq!(start.text, completion.text);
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
        .check(normal_completion(), &expected)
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
    let (state, permission, _stream) = activate(AcpKind::Antigravity).await;
    state
        .notification(
            "session/update",
            json!({"sessionId":"root","update":{
                "sessionUpdate":"tool_call","toolCallId":"edit-1","kind":"edit","title":"Edit",
                "rawInput":{"file_path":"src/main.rs"}
            }}),
        )
        .await
        .unwrap();
    let response = state.request("session/request_permission", json!({
        "sessionId":"root",
        "toolCall":{"toolCallId":"edit-1"},
        "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
    })).await.unwrap();
    assert_eq!(response["outcome"]["optionId"], "allow");
    let observed = permission.observed.lock().unwrap();
    assert_eq!(observed.len(), 1);
    assert!(
        matches!(observed[0].target_list.as_slice(), [forge_provider_api::permissions::PermissionTarget::Write { path }] if path == "src/main.rs")
    );
}

/// A failed command after reject_once was never executed. Keep its host reason.
#[tokio::test]
async fn antigravity_denial_keeps_the_host_reason() {
    use forge_provider_api::{ItemCompletion, ItemEvent, ProviderEvent, ToolOutcome};

    let (state, permissions, mut stream) = activate(AcpKind::Antigravity).await;
    *permissions.rejection.lock().unwrap() = Some("Harness refused the command".into());
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call","toolCallId":"command","kind":"execute",
            "title":"Run","rawInput":{"command":"echo sample"}
        }),
    )
    .await;
    let response = state.request("session/request_permission", json!({
        "sessionId":"root","toolCall":{"toolCallId":"command"},
        "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
    })).await.unwrap();
    assert_eq!(response["outcome"]["optionId"], "deny");
    session_update(
        &state,
        json!({
            "sessionUpdate":"tool_call_update","toolCallId":"command","status":"failed"
        }),
    )
    .await;
    assert!(drain(&mut stream).iter().any(|event| matches!(event,
        ProviderEvent::Item {
            event: ItemEvent::Completed(ItemCompletion::CommandExecution(tool)), ..
        } if matches!(&tool.outcome, ToolOutcome::Denied { reason }
            if reason.as_str() == "Harness refused the command")
    )));
}

/// Catalog entries that were never launched cannot make a valid MCP tool name ambiguous.
#[tokio::test]
async fn native_mcp_permission_ignores_disabled_catalog_servers() {
    let (state, permission, _stream) = activate(AcpKind::Antigravity).await;
    state
        .set_mcp_server_names(vec!["project_tools".into()])
        .unwrap();
    state
        .update_catalog(json!({"mcpResources":[
            {"name":"project_tools","state":"requested"},
            {"name":"project_tools","state":"disabled"},
            {"name":"project","state":"disabled"}
        ]}))
        .await;

    let response = state
        .request(
            "session/request_permission",
            json!({
                "sessionId":"root",
                "toolCall":{
                    "toolCallId":"fixture-call",
                    "name":"call_mcp_tool",
                    "kind":"execute",
                    "rawInput":{"ServerName":"project_tools","ToolName":"read_item","Arguments":{}}
                },
                "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
            }),
        )
        .await
        .unwrap();
    assert_eq!(response["outcome"]["optionId"], "allow");
    let observed = permission.observed.lock().unwrap();
    assert_eq!(observed.len(), 1);
    assert_eq!(
        observed[0].target_list,
        vec![forge_provider_api::permissions::PermissionTarget::Mcp {
            target: "project_tools/read_item".into(),
        }]
    );
}

/// Allow delivery to the mounted host endpoint without asking its ACP policy callback again.
#[tokio::test]
async fn native_host_mcp_uses_http_permission_boundary() {
    let (state, permission, _stream) = activate(AcpKind::Antigravity).await;
    state
        .set_mcp_server_names(vec![super::permission::HOST_TOOL_SERVER.into()])
        .unwrap();
    for tool_call in [
        json!({"toolCallId":"host-catalog", "name":"ToolSearch", "rawInput":{
            "query":"select:mcp__forge-harness-control__harness_config"
        }}),
        json!({"toolCallId":"host-call","name":"mcp_forge-harness-control_harness_config"}),
        json!({
            "toolCallId":"host-wrapped",
            "name":"call_mcp_tool",
            "kind":"execute",
            "title":"MCP Tool harness_config",
            "rawInput":{"ServerName":"forge-harness-control","ToolName":"harness_config","Arguments":{}}
        }),
    ] {
        let response = state
            .request(
                "session/request_permission",
                json!({
                    "sessionId":"root",
                    "toolCall":tool_call,
                    "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
                }),
            )
            .await
            .unwrap();
        assert_eq!(response["outcome"]["optionId"], "allow");
    }
    assert!(permission.observed.lock().unwrap().is_empty());
}

/// Reject native options before the host can record a durable decision.
#[tokio::test]
async fn native_permission_rejects_unusable_once_options_before_policy() {
    let (state, permission, _stream) = activate(AcpKind::Antigravity).await;
    for options in [
        json!([{"kind":"allow_once","optionId":"allow"}]),
        json!([{"kind":"allow_once"},{"kind":"reject_once","optionId":"deny"}]),
        json!([{"kind":"allow_once","optionId":"shared"},{"kind":"reject_once","optionId":"shared"}]),
        json!([{"kind":"allow_once","optionId":"allow"},
               {"kind":"allow_once","optionId":"also-allow"},
               {"kind":"reject_once","optionId":"deny"}]),
    ] {
        let response = state
            .request(
                "session/request_permission",
                json!({
                    "sessionId":"root",
                    "toolCall":{"toolCallId":"fixture","kind":"read","rawInput":{"path":"fixture.txt"}},
                    "options":options
                }),
            )
            .await
            .unwrap();
        assert_eq!(response["outcome"]["outcome"], "cancelled");
    }
    assert!(permission.observed.lock().unwrap().is_empty());
}

/// Pass the command and shell from encoded native arguments to policy.
#[tokio::test]
async fn native_permission_preserves_encoded_command_and_reported_shell() {
    let (state, permission, _stream) = activate(AcpKind::Antigravity).await;
    let response = state
        .request(
            "session/request_permission",
            json!({
                "sessionId":"root",
                "toolCall":{
                    "toolCallId":"fixture-command",
                    "name":"run_command",
                    "kind":"execute",
                    "rawInput":json!({"cmd":"Get-Date","shell":"pwsh"}).to_string()
                },
                "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
            }),
        )
        .await
        .unwrap();
    assert_eq!(response["outcome"]["optionId"], "allow");
    assert_eq!(
        permission.observed.lock().unwrap()[0].target_list,
        vec![forge_provider_api::permissions::PermissionTarget::Command {
            command: "Get-Date".into(),
            shell: Some(forge_shell::shell::CommandShell::PowerShell),
        }]
    );
}

/// Reject both unregistered and announced child traffic without revoking root authority.
#[tokio::test]
async fn native_child_work_preserves_root_authority() {
    let (state, permission, mut stream) = activate(AcpKind::Antigravity).await;
    send_child_update(
        &state,
        "unregistered-child",
        json!({"sessionUpdate":"tool_call","toolCallId":"fixture-read","title":"Read","kind":"read"}),
    )
    .await;
    assert_eq!(
        child_fixture_permission(&state, "unregistered-child").await["outcome"]["outcome"],
        "cancelled"
    );
    assert!(!state.execution_started().await);
    assert!(drain(&mut stream).is_empty());
    assert!(permission.observed.lock().unwrap().is_empty());

    send_child_update(
        &state,
        "root",
        json!({"sessionUpdate":"subagent_spawned","subagentSessionId":"child"}),
    )
    .await;
    assert!(state.address("child").await.is_none());
    send_child_update(
        &state,
        "child",
        json!({"sessionUpdate":"tool_call","toolCallId":"fixture-read","title":"Child read","kind":"read"}),
    )
    .await;
    send_child_update(
        &state,
        "root",
        json!({"sessionUpdate":"subagent_state_update","subagentSessionId":"child","state":"completed"}),
    )
    .await;
    assert!(state.address("child").await.is_none());
    send_child_update(
        &state,
        "child",
        json!({"sessionUpdate":"tool_call_update","toolCallId":"fixture-read","status":"completed"}),
    )
    .await;
    assert_eq!(
        child_fixture_permission(&state, "child").await["outcome"]["outcome"],
        "cancelled"
    );
    assert!(!state.execution_started().await);
    assert!(drain(&mut stream).is_empty());
    assert!(permission.observed.lock().unwrap().is_empty());

    assert_eq!(
        child_fixture_permission(&state, "root").await["outcome"]["optionId"],
        "allow"
    );
    assert_eq!(permission.observed.lock().unwrap().len(), 1);
}

/// Deliver a session update with the native envelope's original session identity.
async fn send_child_update(state: &AcpSessionState, session: &str, update: serde_json::Value) {
    state
        .notification(
            "session/update",
            json!({"sessionId":session,"update":update}),
        )
        .await
        .unwrap();
}

/// Request a read with valid ACP options so session ownership determines whether it reaches policy.
async fn child_fixture_permission(state: &AcpSessionState, session: &str) -> serde_json::Value {
    state
        .request(
            "session/request_permission",
            json!({
                "sessionId":session,
                "toolCall":{"toolCallId":"fixture-read","kind":"read","rawInput":{"path":"fixture.txt"}},
                "options":[{"kind":"allow_once","optionId":"allow"},{"kind":"reject_once","optionId":"deny"}]
            }),
        )
        .await
        .unwrap()
}
