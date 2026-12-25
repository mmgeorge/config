use forge_provider_api::events::{
    EventSendError, ProviderEventSink, ProviderEventStream, channel,
};
use forge_provider_api::{AdapterActivity, TurnAddress, TurnEvent};
use forge_provider_api::{BindingId, BoundProviderEvent, InvocationScope, ProviderEvent};
use std::time::{Duration, Instant};

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    EventSend(#[from] EventSendError),
    #[error(transparent)]
    Provider(#[from] forge_provider_api::ProviderError),
    #[error(transparent)]
    TurnResult(#[from] forge_provider_api::TurnResultError),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("expected a collected terminal result")]
    MissingTurnResult,
}

/// Older notices have no severity and must remain warnings.
#[test]
fn legacy_provider_notice_defaults_to_warning() -> Result<(), TestError> {
    let warning: forge_provider_api::ProviderWarning = serde_json::from_str(
        r#"{"scope":{"kind":"provider"},"kind":{"kind":"unsupported_native_event"},"message":"Unknown update"}"#,
    )?;
    assert_eq!(warning.severity, forge_provider_api::ProviderNoticeSeverity::Warning);
    let saved = serde_json::to_string(&warning)?;
    let decoded: forge_provider_api::ProviderWarning = serde_json::from_str(&saved)?;
    assert_eq!(decoded.severity, warning.severity);
    Ok(())
}

/// Preserve status text and the explicit clear in the internally tagged turn format.
#[test]
fn turn_status_round_trip_preserves_clear() -> Result<(), TestError> {
    let (_, _, address) = fixture();
    for message in [Some(forge_provider_api::SanitizedMessage::new("Waiting").unwrap()), None] {
        let event = ProviderEvent::from(AdapterActivity::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: forge_provider_api::TurnMetadataEvent::Status(message.clone()),
        });
        assert_eq!(forge_provider_api::events::event_kind(&event), "turn.status");
        let saved = serde_json::to_string(&event)?;
        assert!(matches!(
            serde_json::from_str::<ProviderEvent>(&saved)?,
            ProviderEvent::Turn { event: TurnEvent::Status(value), .. } if value == message
        ));
    }
    Ok(())
}

/// Preserve the sender's turn separately from the addressed agent.
#[test]
fn agent_interaction_round_trip_keeps_the_sending_turn() -> Result<(), TestError> {
    use forge_provider_api::{AgentEvent, AgentId, AgentInteraction, SanitizedMessage};
    let (_, _, address) = fixture();
    let interaction = AgentInteraction {
        thread_id: address.thread_id,
        turn_id: address.turn_id,
        sender_label: None,
        target_label: Some("Surveyor".into()),
        summary: SanitizedMessage::new("Interacted with Surveyor").unwrap(),
        detail: Some("Check the creek".into()),
    };
    let event = ProviderEvent::Agent {
        agent_id: AgentId::new("surveyor").unwrap(),
        event: AgentEvent::Interaction(interaction.clone()),
    };
    assert_eq!(forge_provider_api::events::event_kind(&event), "agent.interaction");
    let saved = serde_json::to_string(&event)?;
    assert!(matches!(
        serde_json::from_str::<ProviderEvent>(&saved)?,
        ProviderEvent::Agent { event: AgentEvent::Interaction(value), .. } if value == interaction
    ));
    Ok(())
}

/// Replaying partial compaction evidence fills nested counters without rewriting earlier observations.
#[test]
fn compaction_replay_preserves_confirmed_metrics() {
    use forge_provider_api::compaction::{CompactionContext, CompactionResult, CompactionUsage};
    let mut first = CompactionResult::default();
    let context = first.context_window.get_or_insert_default();
    context.current_tokens = Some(12);
    let usage = first.compaction_tokens_used.get_or_insert_default();
    usage.input = Some(500);

    let mut replay = CompactionResult::default();
    let context = replay.context_window.get_or_insert_default();
    context.current_tokens = Some(99);
    context.token_limit = Some(1000);
    let usage = replay.compaction_tokens_used.get_or_insert_default();
    usage.input = Some(100);
    usage.output = Some(7);
    first.retain_missing(replay);
    let CompactionContext {
        current_tokens,
        token_limit,
        ..
    } = first.context_window.unwrap();
    let CompactionUsage { input, output, .. } = first.compaction_tokens_used.unwrap();
    assert_eq!((current_tokens, token_limit), (Some(12), Some(1000)));
    assert_eq!((input, output), (Some(500), Some(7)));
}

/// Reject a wrong turn or thread without claiming the admitted publisher.
#[test]
fn mismatched_turn_addresses_leave_the_admitted_turn_available() -> Result<(), TestError> {
    let (sink, _stream, address) = fixture();
    let wrong_thread = TurnAddress {
        thread_id: forge_provider_api::testing::root_thread("neighbor"),
        ..address.clone()
    };
    let wrong_turn = TurnAddress {
        turn_id: forge_provider_api::TurnId::new("other-turn").unwrap(),
        ..address.clone()
    };
    for attempt in [wrong_thread, wrong_turn] {
        assert!(matches!(
            sink.turn_publisher(attempt),
            Err(error) if error.primary_failure().is_some_and(
                |failure| failure.kind() == forge_provider_api::ProviderErrorKind::WrongInvocation
            )
        ));
    }
    sink.turn_publisher(address)?;
    Ok(())
}

/// Create one exact host registration before native dispatch.
fn fixture() -> (ProviderEventSink, ProviderEventStream, TurnAddress) {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("owner"),
        "exchange",
    );
    let address = TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope: scope.clone(),
    };
    let binding = BindingId::new("binding").unwrap();
    let (sink, stream) = channel(binding, scope);
    (sink, stream, address)
}

/// Keep native start evidence even when the host cannot receive the start event.
#[tokio::test]
async fn native_start_is_recorded_when_event_stream_is_closed() -> Result<(), TestError> {
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };

    let (sink, stream, address) = fixture();
    let recorded = Arc::new(AtomicBool::new(false));
    let callback = Arc::clone(&recorded);
    let start = sink
        .turn_publisher(address)?
        .start_handle()
        .on_start_recorded(move || callback.store(true, Ordering::Release));
    drop(stream);

    assert!(start.publish_started(1).await.is_err());
    assert!(recorded.load(Ordering::Acquire));
    assert!(!start.is_started());
    Ok(())
}

/// Preserve each live explanation on its own event while keeping saved data facts-only.
#[tokio::test]
async fn provider_error_message_survives_only_in_live_events() -> Result<(), TestError> {
    let (sink, mut stream, address) = fixture();
    let publisher = sink.turn_publisher(address.clone())?;
    publisher.start_handle().publish_started(1).await?;
    let _started = stream.recv().await?.unwrap();
    let error = native_failure();
    let writer = sink.activity_writer();
    writer.send(AdapterActivity::Thread {
        thread_id: address.thread_id.clone(),
        event: forge_provider_api::ThreadEvent::Error {
            error,
            message: Some("thread marker".into()),
        },
    })?;
    writer
        .send_wait(AdapterActivity::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: forge_provider_api::TurnMetadataEvent::Error {
                error,
                message: Some("turn marker".into()),
            },
        })
        .await?;
    let thread = stream.recv().await?.unwrap();
    let turn = stream.recv().await?.unwrap();
    for event in [&thread, &turn] {
        assert!(!serde_json::to_string(event)?.contains("marker"));
    }
    assert!(matches!(thread.event, ProviderEvent::Thread {
        event: forge_provider_api::ThreadEvent::Error { message: Some(message), .. }, ..
    } if message == "thread marker"));
    assert!(matches!(turn.event, ProviderEvent::Turn {
        event: TurnEvent::Error { message: Some(message), .. }, ..
    } if message == "turn marker"));

    Ok(())
}

fn native_failure() -> forge_provider_api::ProviderOperationError {
    forge_provider_api::ProviderOperationError::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderErrorKind::Unknown,
    )
}

fn failed_turn() -> Result<forge_provider_api::TurnResult, TestError> {
    use forge_provider_api::turn::{RetryDecision, TurnOutcome};
    let error = native_failure();
    let result = forge_provider_api::TurnResult::new(
        TurnOutcome::Failed {
            error,
            retry: RetryDecision::Allowed { retry_after: None },
        },
        2,
        None,
        vec![],
        vec![],
        None,
    )?;
    Ok(result)
}

#[test]
fn retry_display_prefers_the_native_message_over_the_fallback() -> Result<(), TestError> {
    use forge_provider_api::retry::{RetryCategory, RetryableError};
    let (_, _, address) = fixture();
    let result = failed_turn()?;
    let category = RetryCategory::TemporaryTransport;
    let fallback = RetryableError::new(address.clone(), &result, category)?;
    assert_eq!(
        fallback.to_string(),
        "provider failure is retryable (TemporaryTransport)"
    );
    let message = "  terminal Ω\nsecond line  ";
    let live = result.with_failure_message(Some(message.into()));
    let retry = RetryableError::new(address, &live, category)?;
    assert_eq!(retry.to_string(), message);
    Ok(())
}

#[tokio::test]
async fn saved_result_retains_failure_category_without_live_detail() -> Result<(), TestError> {
    let message = "  terminal Ω\nsecond line  ";
    let live = failed_turn()?.with_failure_message(Some(message.into()));
    let error = native_failure();
    let completed = deliver_result(live).await?;
    let retained = completed.without_input_coverage();
    let failure = retained.result().failure_error().unwrap();
    assert_eq!(failure.message(), Some(message));
    assert_eq!(failure.primary_failure(), Some(&error));
    let bytes = serde_json::to_vec(&completed)?;
    assert!(!String::from_utf8_lossy(&bytes).contains("terminal Ω"));
    let saved: forge_provider_api::CompletedTurn = serde_json::from_slice(&bytes)?;
    assert_eq!(saved.result().failure_message(), None);
    assert_eq!(
        saved.result().failure_error().unwrap().primary_failure(),
        Some(&error)
    );
    Ok(())
}

/// Ignore explanations without a failed outcome or meaningful text.
#[test]
fn provider_error_message_requires_failed_outcome_and_nonblank_text() {
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
    for outcome in [
        TurnOutcome::Completed {
            stop_reason: TurnEndReason::Normal,
        },
        TurnOutcome::Interrupted,
        TurnOutcome::uncertain_failure(),
    ] {
        let result =
            forge_provider_api::TurnResult::new(outcome, 1, None, vec![], vec![], None).unwrap();
        for message in [None, Some(""), Some(" \n "), Some("explanation")] {
            let live = result
                .clone()
                .with_failure_message(message.map(str::to_owned));
            let failed = matches!(outcome, TurnOutcome::Failed { .. });
            assert_eq!(live.failure_error().is_some(), failed);
            let expected = if failed && message == Some("explanation") {
                Some("explanation")
            } else {
                None
            };
            assert_eq!(live.failure_message(), expected);
        }
    }
}

async fn deliver_result(
    result: forge_provider_api::TurnResult,
) -> Result<forge_provider_api::CompletedTurn, TestError> {
    let (sink, mut stream, address) = fixture();
    let publisher = sink.turn_publisher(address)?;
    publisher.start_handle().publish_started(1).await?;
    publisher.completed(result, 3).await?;
    assert!(matches!(
        stream.recv().await?.unwrap().event,
        ProviderEvent::Turn {
            event: TurnEvent::Started(_),
            ..
        }
    ));
    let ProviderEvent::Turn {
        event: TurnEvent::Completed(completed),
        ..
    } = stream.recv().await?.unwrap().event
    else {
        return Err(TestError::MissingTurnResult);
    };
    Ok(completed)
}

#[tokio::test]
async fn turn_result_keeps_native_wait_intervals() -> Result<(), TestError> {
    let finish = Instant::now();
    let waits = vec![(finish - Duration::from_millis(250), finish)];
    let result = forge_provider_api::TurnResult::new(
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        2,
        None,
        vec![],
        vec![],
        None,
    )?
    .with_native_tool_waits(Some(waits.clone()));
    let completed = deliver_result(result).await?;
    assert_eq!(
        completed.result().native_tool_waits(),
        Some(waits.as_slice())
    );
    let stored: forge_provider_api::CompletedTurn =
        serde_json::from_slice(&serde_json::to_vec(&completed)?)?;
    assert_eq!(stored, completed);
    assert_eq!(stored.result().native_tool_waits(), None);
    Ok(())
}

/// Identical start and completion replays are acknowledged once; changed replays still fail.
#[tokio::test]
async fn identical_item_replay_is_acknowledged_without_republication() {
    let (sink, mut stream, address) = fixture();
    let item = |event| AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: forge_provider_api::ItemId::new("replayed").unwrap(),
        event,
    };
    let start = || {
        forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::Reasoning(
            forge_provider_api::ReasoningStart {
                text: "partial".into(),
                kind: forge_provider_api::ReasoningKind::Full,
            },
        ))
    };
    let finish = |text: &str| {
        forge_provider_api::ItemEvent::Completed(forge_provider_api::FinishedItem::Reasoning(
            forge_provider_api::MessageSnapshot {
                text: text.to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        ))
    };
    let writer = sink.activity_writer();
    for event in [start(), start(), finish("final"), finish("final")] {
        writer.send_wait(item(event)).await.unwrap();
    }
    assert_eq!(sink.identical_replay_count(), 2);
    assert_eq!(sink.watermark().get(), 2);
    assert!(matches!(
        stream.recv().await.unwrap().unwrap().event,
        ProviderEvent::Item {
            event: forge_provider_api::ItemEvent::Started(_),
            ..
        }
    ));
    assert!(matches!(
        stream.recv().await.unwrap().unwrap().event,
        ProviderEvent::Item {
            event: forge_provider_api::ItemEvent::Completed(_),
            ..
        }
    ));
    assert!(writer.send_wait(item(finish("changed"))).await.is_err());
}

/// The first delta of a burst leaves at once; later deltas merge for the rest of the window.
#[tokio::test(start_paused = true)]
async fn output_deltas_emit_on_the_leading_edge_and_merge_within_a_window() {
    let (sink, mut stream, address) = fixture();
    let item = |event| AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: forge_provider_api::ItemId::new("streamed").unwrap(),
        event,
    };
    let delta = |text: &str| forge_provider_api::ItemEvent::Message {
        event: forge_provider_api::MessageItemEvent::Delta(text.into()),
    };
    let delta_text = |event: BoundProviderEvent| match event.event {
        ProviderEvent::Item {
            event:
                forge_provider_api::ItemEvent::Message {
                    event: forge_provider_api::MessageItemEvent::Delta(text),
                },
            ..
        } => text,
        other => panic!("expected an output delta, received {other:?}"),
    };
    let writer = sink.activity_writer();
    writer
        .send_wait(item(forge_provider_api::ItemEvent::Started(
            forge_provider_api::ItemStart::Reasoning(forge_provider_api::ReasoningStart {
                text: String::new(),
                kind: forge_provider_api::ReasoningKind::Full,
            }),
        )))
        .await
        .unwrap();
    stream.recv().await.unwrap().unwrap();

    let started = tokio::time::Instant::now();
    writer.send_wait(item(delta("first"))).await.unwrap();
    assert_eq!(delta_text(stream.recv().await.unwrap().unwrap()), "first");
    assert_eq!(started.elapsed(), Duration::ZERO);

    // Deltas that follow inside the window wait for its end and leave as one event.
    writer.send_wait(item(delta("second "))).await.unwrap();
    writer.send_wait(item(delta("third"))).await.unwrap();
    let merged = stream.recv().await.unwrap().unwrap();
    assert_eq!(
        merged.event.output_delta_bytes(),
        Some("second third".len())
    );
    assert_eq!(delta_text(merged), "second third");
    let window = started.elapsed();
    assert!(!window.is_zero());

    // After an idle window the next delta is a new leading edge.
    tokio::time::advance(window).await;
    let resumed = tokio::time::Instant::now();
    writer.send_wait(item(delta("fourth"))).await.unwrap();
    assert_eq!(delta_text(stream.recv().await.unwrap().unwrap()), "fourth");
    assert_eq!(resumed.elapsed(), Duration::ZERO);
}

/// Drain accepted output before exposing the first retained stream failure.
#[tokio::test]
async fn unavailable_preserves_accepted_output_and_first_failure() {
    let (sink, mut stream, address) = fixture();
    let publisher = sink.turn_publisher(address).unwrap();
    publisher.start_handle().publish_started(1).await.unwrap();
    sink.fail(EventSendError::Execution(
        forge_provider_api::ExecutionError::EventStreamClosed,
    ));
    publisher
        .unavailable(
            forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Runtime,
            ),
            None,
        )
        .await;
    assert!(matches!(
        stream.recv().await.unwrap().unwrap().event,
        ProviderEvent::Turn {
            event: TurnEvent::Started(_),
            ..
        }
    ));
    let Err(EventSendError::Execution(failure)) = stream.recv().await else {
        panic!("the retained stream failure was not delivered");
    };
    assert_eq!(
        failure.kind(),
        forge_provider_api::ExecutionErrorKind::EventStreamClosed
    );
}

/// Preserve the transport source while keeping its diagnostic and debug forms safe.
#[test]
fn event_transport_error_retains_source_without_rendering_it() {
    use std::error::Error;

    let error = EventSendError::transport(std::io::Error::other("private transport detail"));
    assert_eq!(error.to_string(), "invalid provider event transport data");
    assert!(!format!("{error:?}").contains("private transport detail"));
    assert!(
        error
            .source()
            .unwrap()
            .downcast_ref::<std::io::Error>()
            .is_some()
    );
}
