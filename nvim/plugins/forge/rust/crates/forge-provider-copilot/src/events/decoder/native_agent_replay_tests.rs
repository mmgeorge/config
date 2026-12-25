use super::*;
use forge_provider_api::{BindingId, InvocationScope, ToolOutcome, ToolSnapshot};

const CALL: &str = "call_search";

/// Accept native call binding without a host callback.
struct AcceptingCallbacks(Option<forge_provider_api::ProviderEventSink>);

#[async_trait::async_trait]
impl crate::provider::callbacks::NativeCallbackRouter for AcceptingCallbacks {
    async fn start_child(
        &self,
        scope: &InvocationScope,
        actor: &str,
        data: &copilot_sdk::session_events::SubagentStartedData,
        at: i64,
    ) -> Result<Option<forge_provider_runtime::agent::AgentPublisher>, ProviderError> {
        let Some(sink) = &self.0 else { return Ok(None) };
        forge_provider_runtime::agent::AgentPublisher::start(
            sink,
            scope,
            forge_provider_api::AgentId::new(actor).unwrap(),
            forge_provider_api::AgentDescription {
                model: None,
                reasoning_effort: None,
                definition: forge_provider_api::AgentProfile::Known(data.agent_name.clone()),
                nickname: None,
                parent_agent_id: None,
                delegation: None,
                thread_id: None,
                task: None,
            },
            at,
        ).await.map(Some)
    }
    async fn call_native(
        &self,
        _: &str,
        _: forge_provider_api::host_tools::ToolCall,
    ) -> Result<forge_provider_api::host_tools::ToolReply, ProviderError> {
        Ok(forge_provider_api::host_tools::ToolReply::succeeded(
            String::new(),
        ))
    }
    async fn authorize_native(
        &self,
        _: &str,
        _: forge_provider_api::permissions::PermissionRequest,
    ) -> forge_provider_api::permissions::PermissionResponse {
        forge_provider_api::permissions::PermissionResponse::Cancelled
    }
    async fn before_tool_native(
        &self,
        _: crate::provider::callbacks::NativeToolIdentity<'_>,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn bind_native_call(
        &self,
        _: &str,
        _: &InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn release_native_call(&self, _: &str) {}
}

/// Build one native envelope with the identity, ancestry, and child scope Copilot records.
fn native(
    id: &str,
    parent: &str,
    kind: &str,
    agent: Option<&str>,
    data: impl serde::Serialize,
) -> SessionEvent {
    crate::test_peer::event(
        id,
        Some(parent),
        agent,
        kind,
        "2026-11-19T16:54:46.860Z",
        data,
    )
}

#[tokio::test]
async fn capture_failure_preserves_output_and_explains_missing_errors()
-> crate::failure::Result<()> {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("session"),
        "exchange",
    );
    let (owner, mut stream) =
        forge_provider_api::events::channel(BindingId::new("binding")?, scope.clone());
    let writer = owner.activity_writer();
    let mut decoder = CopilotEventDecoder::new(scope, "native".try_into()?, ".".into());
    let cause = "file/query.rs: declaration overview failed";
    let start = native(
        "start",
        "input",
        "assistant.turn_start",
        None,
        crate::test_peer::turn("0"),
    );
    decoder.decode(&start, &writer).await?;
    for (call, body, message, expected) in [
        ("error-only", None, Some(cause), cause.to_owned()),
        (
            "both",
            Some("partial report"),
            Some(cause),
            format!("partial report\n{cause}"),
        ),
        ("duplicate", Some(cause), Some(cause), cause.to_owned()),
        ("no-reason", None, None, String::new()),
    ] {
        let request = crate::fixture::tool(
            call,
            "plan_capture_file",
            Some(crate::fixture::path("file/query.rs")),
        );
        let (tools, context) = decoder.tools_for_source("native");
        tools.request(&context, request, &writer).await?;
        let event = native(
            call,
            "start",
            "tool.execution_complete",
            None,
            crate::fixture::failed(call, "execution", message, Some(body)),
        );
        decoder.decode(&event, &writer).await?;
        let mut text = String::new();
        let mut failure = None;
        while let Some(update) = stream.try_next()? {
            let forge_provider_api::ProviderEvent::Item { event, .. } = update.event else {
                continue;
            };
            match event {
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(update),
                } => match update {
                    TextUpdate::Replace(body) => text = body,
                    TextUpdate::Append(body) => text.push_str(&body),
                },
                ItemEvent::Completed(FinishedItem::ToolCall(ToolSnapshot {
                    outcome: ToolOutcome::Failed { diagnostic },
                    ..
                })) => failure = Some(diagnostic),
                _ => {}
            }
        }
        assert_eq!(text, expected, "{call}");
        let diagnostic = failure.expect("the tool must remain failed");
        assert_eq!(
            diagnostic
                .message
                .as_str()
                .contains("without an error message"),
            message.is_none(),
            "{call}",
        );
    }
    Ok(())
}

#[tokio::test]
async fn descriptor_updates_publish_normalized_arguments_once() -> crate::failure::Result<()> {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("session"),
        "exchange",
    );
    let (owner, mut stream) =
        forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
    let writer = owner.activity_writer();
    let mut decoder = CopilotEventDecoder::new(scope, "native".try_into()?, ".".into());
    let start = native(
        "root-start",
        "input",
        "assistant.turn_start",
        None,
        crate::test_peer::turn("0"),
    );
    decoder.decode(&start, &writer).await?;
    while stream.try_next()?.is_some() {}

    let request = crate::fixture::tool(CALL, "custom_tool", None::<()>);
    let (tools, context) = decoder.tools_for_source("native");
    tools.request(&context, request, &writer).await?;
    let started = stream.try_next()?.expect("tool start");
    let forge_provider_api::ProviderEvent::Item {
        item_id,
        event: ItemEvent::Started(ItemStart::ToolCall(before)),
        ..
    } = started.event
    else {
        panic!("expected tool start");
    };
    assert!(before.arguments.value().is_null());

    let request = || {
        crate::fixture::tool(
            CALL,
            "custom_tool",
            Some(serde_json::to_string(&crate::fixture::query("new")).unwrap()),
        )
    };
    let (tools, context) = decoder.tools_for_source("native");
    tools.request(&context, request(), &writer).await?;
    let updated = stream.try_next()?.expect("descriptor update");
    let forge_provider_api::ProviderEvent::Item {
        item_id: updated_item,
        event:
            ItemEvent::Tool {
                event: ToolItemEvent::DescriptorUpdated(descriptor),
            },
        ..
    } = updated.event
    else {
        panic!("expected descriptor update");
    };
    assert_eq!(updated_item, item_id);
    assert_eq!(
        descriptor.arguments.value(),
        &crate::test_peer::encode(crate::fixture::query("new"))
    );
    let (tools, context) = decoder.tools_for_source("native");
    tools.request(&context, request(), &writer).await?;
    assert!(stream.try_next()?.is_none());
    Ok(())
}

/// Preserve provider warning text and classify the final non-phased message in place.
#[tokio::test]
async fn warning_does_not_hide_unphased_answer() -> crate::failure::Result<()> {
    let scope = InvocationScope::new(forge_provider_api::testing::root_thread("loaf"), "order");
    let (owner, mut stream) =
        forge_provider_api::events::channel(BindingId::new("counter")?, scope.clone());
    let writer = owner.activity_writer();
    let mut decoder = CopilotEventDecoder::new(scope, "bakery".try_into()?, ".".into());
    for event in [
        native("open", "input", "assistant.turn_start", None, crate::test_peer::turn("0")),
        native("notice", "open", "session.warning", None,
            copilot_sdk::session_events::SessionWarningData {
                message: "Ovens warming".into(), warning_type: "fixture".into(),
                ..Default::default()
            }),
        native("answer", "notice", "assistant.message", None,
            crate::fixture::assistant("reply", "Bread is ready", &[])),
        native("done", "answer", "assistant.turn_end", None, crate::test_peer::turn("0")),
    ] {
        decoder.decode(&event, &writer).await?;
    }
    decoder.finish_success(&writer).await?;
    let mut warnings = Vec::new();
    let mut messages = Vec::new();
    let mut answers = Vec::new();
    while let Some(envelope) = stream.try_next()? {
        match envelope.event {
            forge_provider_api::ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } => warnings.push(warning.message.as_str().to_owned()),
            forge_provider_api::ProviderEvent::Item {
                item_id, event: ItemEvent::Started(ItemStart::AgentMessage(_)), ..
            } => messages.push(item_id),
            forge_provider_api::ProviderEvent::Item {
                item_id, event: ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(AgentMessageRole::Response)),
                }, ..
            } => answers.push(item_id),
            _ => {}
        }
    }
    assert_eq!(warnings, ["Ovens warming"]);
    assert_eq!(messages.len(), 1);
    assert_eq!(answers, messages);
    Ok(())
}

/// Interleave a parent tool with a search agent's own turn and context event.
fn search_subagent() -> Vec<SessionEvent> {
    use crate::{fixture, test_peer::turn};
    use copilot_sdk::session_events::{SessionUsageInfoData, SubagentCompletedData};
    let child = Some(CALL);
    vec![
        native(
            "root-start",
            "input",
            "assistant.turn_start",
            None,
            turn("0"),
        ),
        native(
            "root-request",
            "root-start",
            "assistant.message",
            None,
            fixture::assistant(
                "root-message",
                "",
                &[("view", "call_view"), ("search_code_subagent", CALL)],
            ),
        ),
        native(
            "view-start",
            "root-request",
            "tool.execution_start",
            None,
            fixture::started("call_view", "view", Some(fixture::path("src/a.ts"))),
        ),
        native(
            "search-start",
            "view-start",
            "tool.execution_start",
            None,
            fixture::started(
                CALL,
                "search_code_subagent",
                Some(fixture::query("placeholder")),
            ),
        ),
        native(
            "started",
            "search-start",
            "subagent.started",
            child,
            fixture::agent_start(CALL),
        ),
        native(
            "view-done",
            "started",
            "tool.execution_complete",
            None,
            fixture::completed("call_view", true),
        ),
        native(
            "child-prompt",
            "view-done",
            "user.message",
            child,
            fixture::user("Find placeholder code."),
        ),
        native(
            "child-start",
            "child-prompt",
            "assistant.turn_start",
            child,
            turn("0"),
        ),
        native(
            "child-context",
            "child-start",
            "session.usage_info",
            child,
            SessionUsageInfoData {
                current_tokens: 4096,
                token_limit: 128000,
                ..Default::default()
            },
        ),
        native(
            "child-request",
            "child-context",
            "assistant.message",
            child,
            fixture::assistant("child-message", "", &[("grep", "call_grep")]),
        ),
        native(
            "grep-start",
            "child-request",
            "tool.execution_start",
            child,
            fixture::started("call_grep", "grep", None::<()>),
        ),
        native(
            "grep-done",
            "grep-start",
            "tool.execution_complete",
            child,
            fixture::completed("call_grep", true),
        ),
        native(
            "child-answer",
            "grep-done",
            "assistant.message",
            child,
            fixture::assistant("child-answer", "Placeholder findings.", &[]),
        ),
        native(
            "child-end",
            "child-answer",
            "assistant.turn_end",
            child,
            turn("0"),
        ),
        native(
            "completed",
            "child-end",
            "subagent.completed",
            child,
            SubagentCompletedData {
                tool_call_id: CALL.into(),
                agent_name: "search".into(),
                agent_display_name: "Search".into(),
                ..Default::default()
            },
        ),
        native(
            "search-done",
            "completed",
            "tool.execution_complete",
            None,
            fixture::completed(CALL, true),
        ),
    ]
}

/// Replay native envelopes through the decoder and collect emitted events.
async fn replay(
    events: impl IntoIterator<Item = SessionEvent>,
) -> crate::failure::Result<Vec<forge_provider_api::ProviderEvent>> {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("session"),
        "exchange",
    );
    let (owner, mut stream) =
        forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
    let writer = owner.activity_writer();
    let mut decoder = CopilotEventDecoder::new(scope, "native".try_into().unwrap(), ".".into())
        .with_callbacks(std::sync::Arc::new(AcceptingCallbacks(None)));
    for event in events {
        decoder
            .decode(&event, &writer)
            .await
            .map_err(|error| {
                crate::CopilotError::Rejected(format!(
                    "{} was refused: {error}",
                    event.event_type
                ))
            })?;
    }
    let mut published = Vec::new();
    while let Some(envelope) = stream.try_next()? {
        published.push(envelope.event);
    }
    Ok(published)
}

/// The public turn API cannot identify the retired decoder that claims an SDK event.
/// Replaying the launch after collection must not open a second child transcript.
#[tokio::test]
async fn retained_child_recovers_task_linked_events_once() -> crate::failure::Result<()> {
    use copilot_sdk::session_events::{
        AssistantTurnStartData, SubagentCompletedData, SubagentStartedData,
    };
    let scope = InvocationScope::new(forge_provider_api::testing::root_thread("pier"), "survey");
    let child = scope.thread_id.child(&forge_provider_api::AgentId::new("gauge").unwrap()).unwrap();
    let (owner, mut stream) =
        forge_provider_api::events::channel(BindingId::new("harbour")?, scope.clone());
    let writer = owner.activity_writer();
    let mut decoder = CopilotEventDecoder::new(scope, "buoy".try_into()?, ".".into())
        .with_callbacks(Arc::new(AcceptingCallbacks(Some(owner))));
    let launch = native("launch", "request", "subagent.started", Some("gauge"),
        SubagentStartedData {
            tool_call_id: CALL.into(),
            agent_name: "tides".into(),
            interaction_id: Some("reading".into()),
            ..Default::default()
        });
    for event in [
        native("open", "input", "assistant.turn_start", None, crate::test_peer::turn("0")),
        native("request", "open", "tool.execution_start", None,
            crate::fixture::started(CALL, "task", None::<()>)),
        launch.clone(),
    ] {
        decoder.decode(&event, &writer).await?;
    }
    let turn = |actor, call: &str| native("measure", "launch", "assistant.turn_start", actor,
        AssistantTurnStartData {
            parent_tool_call_id: Some(call.into()),
            turn_id: "0".into(),
            ..Default::default()
        });
    let terminal = |interaction: &str| native("done", "reply", "subagent.completed", None,
        SubagentCompletedData {
            tool_call_id: CALL.into(),
            interaction_id: Some(interaction.into()),
            agent_name: "tides".into(),
            ..Default::default()
        });
    assert!(!decoder.owns_event(&turn(Some("gauge"), "unrelated")));
    assert!(!decoder.owns_event(&turn(Some("other"), CALL)));
    assert!(!decoder.owns_event(&terminal("unrelated")));
    for event in [
        turn(None, CALL),
        native("fragment", "measure", "assistant.message_delta", Some("gauge"),
            copilot_sdk::session_events::AssistantMessageDeltaData {
                message_id: "reading".into(),
                delta_content: "High".into(),
                ..Default::default()
            }),
    ] {
        assert!(decoder.owns_event(&event));
        decoder.decode(&event, &writer).await?;
    }
    let page = |events: Vec<SessionEvent>, more| copilot_sdk::types::EventsReadResultWithMetadata {
        cursor: "older".into(),
        cursor_status: copilot_sdk::rpc::EventsCursorStatus::Ok,
        events: events.into_iter().map(|event| copilot_sdk::types::SessionEventWithMetadata {
            event, checkpoint: None,
        }).collect(),
        has_more: more,
    };
    let mut end = terminal("reading");
    end.agent_id = Some("gauge".into());
    let reply = |actor, text: &str| native("reply", "measure", "assistant.message", Some(actor),
        crate::fixture::assistant("reading", text, &[]));
    let retained = decoder.children.get_mut("gauge").unwrap();
    // Without the launch boundary even an identical message ID is insufficient.
    retained.recover_messages("gauge", "done", |_| async {
        Some(page(vec![reply("gauge", "Unrelated"), end.clone()], false))
    }).await?;
    let (launch_ref, end_ref) = (&launch, &end);
    retained.recover_messages("gauge", "done", |request: copilot_sdk::rpc::EventLogReadRequest| async move {
        assert_eq!(request.agent_ids.unwrap(), ["gauge"]);
        assert_eq!(request.direction, Some(copilot_sdk::rpc::EventsReadDirection::Backward));
        assert_eq!(request.include_ephemeral, Some(false));
        Some(if request.cursor.is_none() {
            page(vec![reply("other", "Wrong tide"), reply("gauge", "High tide"), end_ref.clone()], true)
        } else {
            assert_eq!(request.cursor.as_deref(), Some("older"));
            page(vec![launch_ref.clone()], false)
        })
    }).await?;
    let mut missing = launch.clone();
    missing.id.clear();
    decoder.decode(&missing, &writer).await?;
    for event in [terminal("reading"), launch, terminal("reading"), terminal("changed")] {
        assert!(decoder.owns_event(&event));
        decoder.decode(&event, &writer).await?;
    }
    let mut replies = Vec::new();
    let mut lifecycle = 0;
    let mut warnings = Vec::new();
    while let Some(envelope) = stream.try_next()? {
        match envelope.event {
            forge_provider_api::ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning), ..
            } => warnings.push(warning.message.as_str().to_owned()),
            forge_provider_api::ProviderEvent::Item {
                thread_id, event: ItemEvent::Completed(FinishedItem::AgentMessage(message)), ..
            } => {
                assert_eq!(thread_id, child);
                replies.push(message.text.to_string());
            }
            forge_provider_api::ProviderEvent::Agent { .. } => lifecycle += 1,
            _ => {}
        }
    }
    assert_eq!(replies, ["High tide"]);
    assert!(warnings.iter().any(|text| text.contains("omitted the child lifecycle event ID")));
    assert!(warnings.iter().any(|text| text.contains("replay changed a child lifecycle event")));
    assert_eq!(lifecycle, 2);
    Ok(())
}

#[tokio::test]
async fn native_child_events_do_not_enter_the_root_stream() -> crate::failure::Result<()> {
    let published = replay(search_subagent()).await?;
    assert!(
        !published
            .iter()
            .any(|event| matches!(event, forge_provider_api::ProviderEvent::Agent { .. }))
    );
    assert!(
        published
            .iter()
            .any(|event| matches!(event, forge_provider_api::ProviderEvent::Item { .. }))
    );
    assert!(!published.iter().any(|event| matches!(
        event,
        forge_provider_api::ProviderEvent::Thread {
            event: forge_provider_api::ThreadEvent::ContextUsage(_),
            ..
        }
    )));
    Ok(())
}

/// The session's compaction monitor is the only publisher of root-thread compaction.
///
/// An idle `/compact` reached both the monitor and the decoder that a finished turn leaves
/// retained. The monitor published the attempt under its host identity and the decoder
/// published it again under the native event identity, so the transcript drew two
/// `Context compacted` rows for one compaction.
#[tokio::test]
async fn root_compaction_notifications_are_left_to_the_compaction_monitor()
-> crate::failure::Result<()> {
    let published = replay([
        native(
            "compaction-start",
            "idle",
            "session.compaction_start",
            None,
            crate::test_peer::compaction_start(),
        ),
        native(
            "compaction-complete",
            "compaction-start",
            "session.compaction_complete",
            None,
            crate::test_peer::compaction_complete(),
        ),
    ])
    .await?;
    let compactions = published
        .iter()
        .filter(|event| {
            matches!(
                event,
                forge_provider_api::ProviderEvent::Thread {
                    event: ThreadEvent::CompactionUpdated { .. },
                    ..
                }
            )
        })
        .count();
    assert_eq!(compactions, 0, "{published:?}");
    Ok(())
}
