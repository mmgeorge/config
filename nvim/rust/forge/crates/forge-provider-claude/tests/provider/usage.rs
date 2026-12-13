use super::*;

/// Collect the token usage the adapter reported for a turn.
fn reported_usage(
    events: &[forge_provider_api::ProviderEvent],
) -> Vec<forge_provider_api::usage::TokenUsage> {
    events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Usage(report),
                ..
            } => report.usage().clone(),
            _ => None,
        })
        .collect()
}

/// Run one turn whose streamed API messages are `frames`, interrupt it, and answer the
/// interrupt with `result`, returning the turn's events.
async fn interrupted_turn_events(
    frames: Vec<Value>,
    result: Value,
) -> Vec<forge_provider_api::ProviderEvent> {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        let frames = frames.clone();
        let result = result.clone();
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                let mut reply = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                reply.extend(frames.clone());
                return Some(reply);
            }
            if frame["request"]["subtype"] == "interrupt" {
                return Some(vec![
                    success(frame["request_id"].clone(), json!({})),
                    result.clone(),
                ]);
            }
            None
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    interrupt(&provider, &binding, scope).await;
    let (events, _) = until_completed(&mut opened.events).await;
    provider.shutdown(operation_context()).await.unwrap();
    events
}

/// Build the stream events that start one API message's text, with optional reported usage.
fn started_text_message(message_id: &str, usage: Option<Value>) -> Vec<Value> {
    let mut message = json!({"id": message_id, "type": "message", "role": "assistant",
        "content": []});
    if let Some(usage) = usage {
        message["usage"] = usage;
    }
    vec![
        stream_event(json!({"type": "message_start", "message": message})),
        stream_event(json!({"type": "content_block_start", "index": 0,
            "content_block": {"type": "text", "text": ""}})),
        stream_event(json!({"type": "content_block_delta", "index": 0,
            "delta": {"type": "text_delta", "text": "partial"}})),
    ]
}

fn start_usage() -> Value {
    json!({"input_tokens": 4, "cache_creation_input_tokens": 245,
            "cache_read_input_tokens": 42640,
            "cache_creation": {"ephemeral_5m_input_tokens": 0, "ephemeral_1h_input_tokens": 245},
            "output_tokens": 5, "service_tier": "standard", "inference_geo": "global",
            "speed": "standard"})
}

fn stream_event(event: Value) -> Value {
    json!({"type": "stream_event", "event": event, "parent_tool_use_id": null,
            "uuid": uuid::Uuid::new_v4().to_string()})
}

fn aborted(terminal_reason: &str, usage: Option<Value>) -> Value {
    let mut result = json!({"type": "result", "subtype": "error_during_execution",
            "is_error": true, "duration_ms": 12000, "num_turns": 1,
            "terminal_reason": terminal_reason, "uuid": uuid::Uuid::new_v4().to_string()});
    if let Some(usage) = usage {
        result["usage"] = usage;
    }
    result
}

/// Replay the thinking and text frames of a single API message. Both carry its initial usage.
fn streamed_answer(stop_reason: Value, usage: Option<Value>) -> Vec<Value> {
    let assistant = |block: Value, stop_reason: Value, usage: Option<Value>| {
        let mut message = json!({"model": "claude-haiku-5-5",
            "id": "msg_011ChCnyRjSJUDQ3HntynsZt", "type": "message", "role": "assistant",
            "content": [block], "stop_reason": stop_reason, "stop_sequence": null,
            "stop_details": null, "container": null, "context_management": null});
        if let Some(usage) = usage {
            message["usage"] = usage;
        }
        json!({"type": "assistant", "parent_tool_use_id": null,
            "uuid": uuid::Uuid::new_v4().to_string(), "message": message})
    };

    let mut start = json!({"id": "msg_011ChCnyRjSJUDQ3HntynsZt", "type": "message",
            "role": "assistant", "content": [], "model": "claude-haiku-5-5"});
    if let Some(usage) = &usage {
        start["usage"] = usage.clone();
    }
    vec![
        stream_event(json!({"type": "message_start", "message": start})),
        stream_event(json!({"type": "content_block_start", "index": 0,
                "content_block": {"type": "thinking", "thinking": ""}})),
        stream_event(json!({"type": "content_block_delta", "index": 0,
                "delta": {"type": "thinking_delta", "thinking": "Drafting the answer."}})),
        assistant(
            json!({"type": "thinking", "thinking": "Drafting the answer.", "signature": ""}),
            Value::Null,
            usage.clone(),
        ),
        stream_event(json!({"type": "content_block_stop", "index": 0})),
        stream_event(json!({"type": "content_block_start", "index": 1,
                "content_block": {"type": "text", "text": ""}})),
        stream_event(json!({"type": "content_block_delta", "index": 1,
                "delta": {"type": "text_delta", "text": "A skip list is a set of sorted lists"}})),
        assistant(
            json!({"type": "text", "text": "A skip list is a set of sorted lists"}),
            stop_reason,
            usage,
        ),
    ]
}

fn expected_usage(output: Option<u64>) -> [forge_provider_api::usage::TokenUsage; 1] {
    [forge_provider_api::usage::TokenUsage {
        input: Some(42889),
        cached_input: Some(42640),
        reasoning: None,
        output,
    }]
}

/// Assistant frames repeat the initial output count even when they carry a stop reason.
#[tokio::test]
async fn interrupted_long_answer_never_reports_its_start_count() {
    let zero = json!({"input_tokens":0,"cache_creation_input_tokens":0,"cache_read_input_tokens":0,"output_tokens":0});
    for usage in [zero, start_usage()] {
        for stop in [Value::Null, json!("end_turn")] {
            let frames = streamed_answer(stop, Some(start_usage()));
            let result = aborted("aborted_streaming", Some(usage.clone()));
            let events = interrupted_turn_events(frames, result).await;
            assert_eq!(reported_usage(&events), expected_usage(None));
        }
    }
}

#[tokio::test]
async fn interrupted_result_without_usage_reports_the_streamed_message_usage() {
    let mut frames = started_text_message("msg-1", Some(start_usage()));
    frames.push(stream_event(
        json!({"type":"message_delta", "delta":{"stop_reason":"end_turn"},
        "usage":{"output_tokens":412}}),
    ));
    let events = interrupted_turn_events(frames, aborted("aborted_streaming", None)).await;
    assert_eq!(reported_usage(&events), expected_usage(Some(412)));
}

#[tokio::test]
async fn abandoned_stream_closing_delta_does_not_finalize_output() {
    let mut frames = streamed_answer(Value::Null, Some(start_usage()));
    frames.push(stream_event(json!({"type":"content_block_stop","index":1})));
    frames.push(stream_event(
        json!({"type":"message_delta", "delta":{"stop_reason":null},
        "usage":start_usage()}),
    ));
    frames.push(stream_event(json!({"type":"message_stop"})));
    let events =
        interrupted_turn_events(frames, aborted("aborted_streaming", Some(start_usage()))).await;
    assert_eq!(reported_usage(&events), expected_usage(None));
}

#[tokio::test]
async fn missing_message_usage_never_confirms_an_aborted_results_output() {
    let frames = streamed_answer(Value::Null, None);
    let events =
        interrupted_turn_events(frames, aborted("aborted_streaming", Some(start_usage()))).await;
    assert_eq!(reported_usage(&events), expected_usage(None));
    let empty = started_text_message("msg-1", None);
    let events = interrupted_turn_events(empty, aborted("aborted_streaming", None)).await;
    assert!(reported_usage(&events).is_empty());
}

/// Run one turn whose peer streams `frames` and ends it with `result` on its own, returning the
/// turn's events. No interrupt marks the turn, as when the CLI ends it for a reason the adapter
/// did not request or does not recognize.
async fn ended_turn_events(
    frames: Vec<Value>,
    result: Value,
) -> Vec<forge_provider_api::ProviderEvent> {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        let frames = frames.clone();
        let result = result.clone();
        Box::new(move |frame| {
            let uuid = user_uuid(frame)?;
            let mut reply = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            reply.extend(frames.clone());
            if result["is_error"] == false {
                reply.push(lifecycle(&uuid, "completed"));
            }
            reply.push(result.clone());
            Some(reply)
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    start_prompt(&provider, &binding, "turn-1").await;
    let (events, _) = until_completed(&mut opened.events).await;
    provider.shutdown(operation_context()).await.unwrap();
    events
}

#[tokio::test]
async fn unrecognized_abort_does_not_confirm_streaming_output() {
    let frames = streamed_answer(Value::Null, Some(start_usage()));
    let events = ended_turn_events(frames, aborted("aborted_by_user", Some(start_usage()))).await;
    assert_eq!(reported_usage(&events), expected_usage(None));
}

/// A reply whose API message ended the model's turn is the response before the result arrives.
///
/// The CLI sends its `result` only after post-turn work such as instruction hooks and context
/// accounting, and the reply stayed unclassified, inside the exchange's live activity, until
/// then. The `message_delta` that stops the message with `end_turn` already proves it is the
/// reply, so the adapter classifies it there.
#[tokio::test(start_paused = true)]
async fn end_turn_classifies_the_reply_before_the_result() {
    use forge_provider_api::message::{
        AgentMessageRole, ItemEvent, MessageClassification, MessageItemEvent,
    };
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![first_reply]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    let classified = tokio::time::timeout(std::time::Duration::from_secs(60), async {
        loop {
            let envelope = opened.events.recv().await.unwrap().unwrap();
            if let forge_provider_api::ProviderEvent::Item {
                event:
                    ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(role)),
                    },
                ..
            } = envelope.event
            {
                return role;
            }
        }
    })
    .await
    .expect("the reply stayed unclassified until the result");
    assert_eq!(classified, AgentMessageRole::Response);
    interrupt(&provider, &binding, scope).await;
    until_completed(&mut opened.events).await;
    provider.shutdown(operation_context()).await.unwrap();
}

/// A completed turn reports the result's usage once, not again from its message frames.
#[tokio::test]
async fn completed_result_reports_only_its_own_usage() {
    let events = ended_turn_events(text_message("msg-1", &["done"]), result_success()).await;
    assert_eq!(
        reported_usage(&events),
        [forge_provider_api::usage::TokenUsage {
            input: Some(1),
            cached_input: None,
            reasoning: None,
            output: Some(2),
        }]
    );
}
