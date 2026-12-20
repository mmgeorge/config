use super::*;
use peer::{Block, Delta, Event, Message, Stop, Usage};

fn stream_event(event: Event) -> Reply {
    peer::stream_event(event, None)
}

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
    frames: Vec<Reply>,
    result: Reply,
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
            if frame.request.subtype == "interrupt" {
                return Some(vec![
                    success(frame.request_id.clone(), ControlResult::Acknowledged {}),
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
fn started_text_message(message_id: &str, usage: Option<Usage>) -> Vec<Reply> {
    let mut message = Message::start(message_id, usage);
    message.model = None;
    vec![
        stream_event(Event::MessageStart { message }),
        stream_event(Event::ContentBlockStart {
            index: 0,
            content_block: Block::Text {
                text: String::new(),
            },
        }),
        stream_event(Event::ContentBlockDelta {
            index: 0,
            delta: Delta::Text {
                text: "partial".into(),
            },
        }),
    ]
}

fn start_usage() -> Usage {
    Usage {
        input_tokens: Some(4),
        cache_creation_input_tokens: Some(245),
        cache_read_input_tokens: Some(42640),
        output_tokens: 5,
    }
}

fn aborted(terminal_reason: &'static str, usage: Option<Usage>) -> Reply {
    let mut reply = result_interrupted();
    let result = reply.turn_result();
    result.duration_ms = Some(12000);
    result.terminal_reason = Some(terminal_reason);
    result.usage = usage;
    reply
}

/// Replay the thinking and text frames of a single API message. Both carry its initial usage.
fn streamed_answer(stop_reason: Option<&'static str>, usage: Option<Usage>) -> Vec<Reply> {
    let start = Message::start("msg_011ChCnyRjSJUDQ3HntynsZt", usage);
    let assistant = |block, stop_reason| {
        let mut message = start.clone();
        message.stop_reason = Some(stop_reason);
        message.assistant(block)
    };
    let thinking = "Drafting the answer.";
    let text = "A skip list is a set of sorted lists";
    vec![
        stream_event(Event::MessageStart {
            message: start.clone(),
        }),
        stream_event(Event::ContentBlockStart {
            index: 0,
            content_block: Block::Thinking {
                thinking: "",
                signature: None,
            },
        }),
        stream_event(Event::ContentBlockDelta {
            index: 0,
            delta: Delta::Thinking { thinking },
        }),
        assistant(
            Block::Thinking {
                thinking,
                signature: Some(""),
            },
            None,
        ),
        stream_event(Event::ContentBlockStop { index: 0 }),
        stream_event(Event::ContentBlockStart {
            index: 1,
            content_block: Block::Text {
                text: String::new(),
            },
        }),
        stream_event(Event::ContentBlockDelta {
            index: 1,
            delta: Delta::Text { text: text.into() },
        }),
        assistant(Block::Text { text: text.into() }, stop_reason),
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
    let zero = Usage {
        input_tokens: Some(0),
        cache_creation_input_tokens: Some(0),
        cache_read_input_tokens: Some(0),
        output_tokens: 0,
    };
    for usage in [zero, start_usage()] {
        for stop in [None, Some("end_turn")] {
            let frames = streamed_answer(stop, Some(start_usage()));
            let result = aborted("aborted_streaming", Some(usage));
            let events = interrupted_turn_events(frames, result).await;
            assert_eq!(reported_usage(&events), expected_usage(None));
        }
    }
}

#[tokio::test]
async fn interrupted_result_without_usage_reports_the_streamed_message_usage() {
    let mut frames = started_text_message("msg-1", Some(start_usage()));
    frames.push(stream_event(Event::MessageDelta {
        delta: Stop {
            stop_reason: Some("end_turn"),
        },
        usage: Usage {
            output_tokens: 412,
            ..Usage::default()
        },
    }));
    let events = interrupted_turn_events(frames, aborted("aborted_streaming", None)).await;
    assert_eq!(reported_usage(&events), expected_usage(Some(412)));
}

#[tokio::test]
async fn abandoned_stream_closing_delta_does_not_finalize_output() {
    let mut frames = streamed_answer(None, Some(start_usage()));
    frames.push(stream_event(Event::ContentBlockStop { index: 1 }));
    frames.push(stream_event(Event::MessageDelta {
        delta: Stop { stop_reason: None },
        usage: start_usage(),
    }));
    frames.push(stream_event(Event::MessageStop));
    let events =
        interrupted_turn_events(frames, aborted("aborted_streaming", Some(start_usage()))).await;
    assert_eq!(reported_usage(&events), expected_usage(None));
}

#[tokio::test]
async fn missing_message_usage_never_confirms_an_aborted_results_output() {
    let frames = streamed_answer(None, None);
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
    frames: Vec<Reply>,
    result: Reply,
) -> Vec<forge_provider_api::ProviderEvent> {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        let frames = frames.clone();
        let result = result.clone();
        Box::new(move |frame| {
            let uuid = user_uuid(frame)?;
            let mut reply = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            reply.extend(frames.clone());
            if matches!(&result, Reply::Result(result) if !result.is_error) {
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
    let frames = streamed_answer(None, Some(start_usage()));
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
