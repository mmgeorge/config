use forge_exchange::error::Result;
use forge_exchange::turn::{MessageState, Turn, TurnOutcome};
use forge_provider_api::TurnAddress;
use forge_provider_api::{
    AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent, ItemId,
    ItemStart, MessageClassification, MessageCompletion, MessageItemEvent, MessageOutcome,
    ToolCompletion, ToolDescriptor, ToolOutcome, TurnUsageReport,
};
use forge_thread_identity::ScopeOwner;

fn streaming_turn() -> Result<Turn> {
    let mut turn = Turn::new("receipt".into(), address(), 10);
    for (id, text) in [("earlier", "discussion"), ("last", "answer")] {
        turn.record_item_message(&ItemId::new(id)?, &message(text, None), Vec::new(), 0)?;
    }
    Ok(turn)
}

fn native_completion() -> Result<forge_provider_api::CompletedTurn> {
    let final_report_id = forge_provider_api::identity::UsageReportId::new("terminal")?;
    let result = forge_provider_api::TurnResult::new(
        normal(),
        20,
        None,
        vec![],
        vec![TurnUsageReport::accounting(
            final_report_id,
            20,
            None,
            Some(8),
        )?],
        None,
    )?;
    Ok(forge_provider_runtime::test_fixtures::completed_turn(
        address().scope,
        result,
    )?)
}

#[test]
fn native_completion_receipt_names_the_original_streams_and_final_reports() -> Result<()> {
    let mut turn = streaming_turn()?;
    let completed = native_completion()?;
    let final_report_id = forge_provider_api::identity::UsageReportId::new("terminal")?;
    let receipt = turn
        .prepare_completion(&completed)?
        .expect("first native result");
    assert!(turn.can_apply_completion(&receipt));
    assert_eq!(
        receipt
            .changed_usage_reports()
            .map(|(report, _)| report.report_id())
            .collect::<Vec<_>>(),
        [&final_report_id]
    );
    assert!(turn.completed().is_none());
    assert_eq!(
        receipt.streaming_message_ids().collect::<Vec<_>>(),
        turn.streaming_message_ids().collect::<Vec<_>>()
    );
    turn.apply_completion(&receipt);
    assert_eq!(
        turn.messages()[0].role(),
        Some(AgentMessageRole::Commentary)
    );
    assert_eq!(turn.messages()[1].role(), Some(AgentMessageRole::Response));
    assert!(
        turn.messages()
            .iter()
            .all(|message| message.state() == MessageState::Completed)
    );
    assert_eq!(turn.duration_ms(), Some(8));
    assert!(turn.prepare_completion(&completed)?.is_none());

    Ok(())
}

#[test]
fn a_changed_classification_invalidates_the_prepared_completion() -> Result<()> {
    let mut stale = streaming_turn()?;
    let receipt = stale.prepare_completion(&native_completion()?)?.unwrap();
    stale.record_item_message(
        &ItemId::new("last")?,
        &ItemEvent::Message {
            event: MessageItemEvent::Classified(MessageClassification::Known(
                AgentMessageRole::Commentary,
            )),
        },
        Vec::new(),
        0,
    )?;
    assert!(!stale.can_apply_completion(&receipt));
    Ok(())
}

#[test]
fn metadata_only_completion_matches_the_full_turn_without_copying_prose() -> Result<()> {
    let mut turn = streaming_turn()?;
    let mut projected = streaming_turn()?;
    let completed = native_completion()?;
    let receipt = turn
        .prepare_completion(&completed)?
        .expect("first native result");
    let mut metadata = turn.messages().to_vec();
    let bytes: Vec<_> = metadata
        .iter_mut()
        .map(|message| {
            let bytes = message.text().len();
            message.text.clear();
            bytes
        })
        .collect();
    let mut header = Turn::new(turn.id().to_owned(), turn.provider().clone(), 10);
    let sparse = header
        .prepare_completion_with_streaming(&completed, metadata.iter().zip(bytes).rev())?
        .expect("streaming metadata is sufficient for native completion");
    turn.apply_completion(&receipt);
    assert!(projected.can_apply_completion(&sparse));
    projected.apply_completion(&sparse);
    header.apply_completion_header(&sparse);
    assert_eq!(header.state(), turn.state());
    assert_eq!(header.completed(), turn.completed());
    for (edit, message) in sparse.streaming_messages().zip(&mut metadata) {
        edit.apply_to(message);
    }
    assert!(metadata.iter().all(|message| {
        message.state() == MessageState::Completed && message.text().is_empty()
    }));
    assert_eq!(metadata[1].role(), Some(AgentMessageRole::Response));
    assert_eq!(projected.completed(), turn.completed());
    assert_eq!(projected.state(), turn.state());
    assert_eq!(projected.duration_ms(), turn.duration_ms());
    assert_eq!(projected.messages().len(), turn.messages().len());
    for (actual, expected) in projected.messages().iter().zip(turn.messages()) {
        assert_eq!(actual.content, expected.content);
        assert_eq!(actual.state(), expected.state());
        assert_eq!(actual.text(), expected.text());
        assert_eq!(actual.pending_check_results, expected.pending_check_results);
    }
    Ok(())
}

#[test]
fn native_completion_supersedes_local_settlement_once() -> Result<()> {
    let completed = native_completion()?;
    let mut late = Turn::new("late".into(), address(), 10);
    late.finish(normal(), 15)?;
    let receipt = late
        .prepare_completion(&completed)?
        .expect("first native result after settlement");
    assert_eq!(receipt.previous_completed_at_ms, Some(15));
    late.apply_completion(&receipt);
    assert_eq!(late.completed_at_ms(), Some(20));
    assert!(late.prepare_completion(&completed)?.is_none());
    Ok(())
}

/// Keep a readable preview through empty starts and whitespace-only deltas.
#[test]
fn reasoning_preview_keeps_latest_nonempty_summary() -> Result<()> {
    let mut turn = Turn::new("preview".into(), address(), 0);
    let first = ItemId::new("first")?;
    let second = ItemId::new("second")?;
    let summary = |text: &str| {
        ItemEvent::Started(ItemStart::Reasoning(forge_provider_api::ReasoningStart {
            text: text.into(),
            kind: forge_provider_api::ReasoningKind::Summary,
        }))
    };
    assert_eq!(turn.latest_reasoning_summary(), None);
    turn.record_item_message(&first, &summary("Existing thought"), Vec::new(), 0)?;
    turn.record_item_message(&second, &summary(""), Vec::new(), 0)?;
    assert_eq!(turn.latest_reasoning_summary(), Some("Existing thought"));
    turn.record_item_message(&second, &delta(" \n\t"), Vec::new(), 0)?;
    assert_eq!(turn.latest_reasoning_summary(), Some("Existing thought"));
    turn.record_item_message(&second, &delta("Next thought"), Vec::new(), 0)?;
    assert_eq!(turn.latest_reasoning_summary(), Some(" \n\tNext thought"));
    Ok(())
}

/// Allocate normalized host identities before each native fixture begins.
use forge_exchange::turn::test_support::{ObserveEvent as _, TestTurn};
/// Admit one native tool without claiming execution has started.
fn tool_start() -> ItemEvent {
    ItemEvent::Started(ItemStart::ToolCall(ToolDescriptor {
        name: "fixture".into(),
        title: "Fixture".into(),
        semantics: Default::default(),
        arguments: InspectableArguments::empty(),
    }))
}
/// Freeze one native tool's exact outcome without changing reported timing.
fn tool_end(outcome: ToolOutcome) -> ItemEvent {
    ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    }))
}
#[test]
fn tool_outcome_correction_preserves_completion_time() -> Result<()> {
    let mut turn = TestTurn::new("local".into(), address(), 10);
    turn.record_tool("survey", &tool_start(), 11)?;
    turn.record_tool("survey", &tool_end(ToolOutcome::Succeeded), 12)?;
    let correction = ItemEvent::Tool {
        event: forge_provider_api::ToolItemEvent::OutcomeUnconfirmed,
    };
    turn.record_tool("survey", &correction, 13)?;
    turn.finish(TurnOutcome::Unknown, 20)?;
    assert!(turn.requires_explicit_continuation());

    let exchange = turn.into_exchange();
    let item = forge_provider_api::ItemId::new("survey")?;
    let tool = exchange.tool("local", &item).expect("survey");
    assert_eq!(tool.state(), forge_exchange::turn::ToolState::Unknown);
    assert_eq!(tool.completed_at_ms, Some(12));
    Ok(())
}

#[test]
fn completed_turn_rejects_late_content_and_freezes_completion() -> Result<()> {
    let mut turn = TestTurn::new("local".into(), address(), 10);
    turn.record_tool("tool", &tool_start(), 11)?;
    let completed = tool_end(ToolOutcome::Succeeded);
    turn.record_tool("tool", &completed, 12)?;
    turn.record_tool("tool", &completed, 12)?;
    turn.finish(normal(), 20)?;
    turn.record_usage(
        TurnUsageReport::accounting(
            forge_provider_api::identity::UsageReportId::new("late-accounting")?,
            21,
            Some(forge_provider_api::usage::TokenUsage {
                input: None,
                cached_input: None,
                reasoning: None,
                output: Some(128),
            }),
            Some(8),
        )?,
        21,
    )?;
    assert_eq!(turn.usage().unwrap().output, Some(128));
    assert_eq!(turn.duration_ms(), Some(8));
    turn.finish(normal(), 90)?;
    assert_eq!(turn.completed_at_ms(), Some(20));
    assert!(
        turn.finish(
            TurnOutcome::Failed {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Unknown
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed
            },
            90
        )
        .is_err()
    );
    let original = turn.provider().clone();
    let mut exchange = turn.into_exchange();
    let before = exchange.clone();
    let late = forge_exchange::turn::test_support::item_event(&original, "late", tool_start());
    assert!(!exchange.observe_event(&late, 100)?);
    assert_eq!(exchange, before);
    Ok(())
}

fn address() -> TurnAddress {
    let scope = forge_provider_api::InvocationScope {
        thread_id: forge_provider_api::ThreadId::from(forge_thread_identity::ThreadOwner::root(
            "session",
        )),
        exchange_id: "exchange".into(),
        turn_id: forge_provider_api::TurnId::new("invocation").unwrap(),
    };
    TurnAddress {
        thread_id: scope.owner().thread_id(),
        turn_id: scope.turn_id().unwrap(),
        scope,
    }
}
/// Create assistant prose with independently observed classification.
fn message(text: &str, role: Option<AgentMessageRole>) -> ItemEvent {
    ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
        text: text.to_owned().into(),
        classification: role.map_or(
            MessageClassification::Unclassified,
            MessageClassification::Known,
        ),
    }))
}
/// Freeze assistant prose using its native final snapshot.
fn message_end(text: &str) -> ItemEvent {
    ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
        text: text.to_owned().into(),
        outcome: MessageOutcome::Completed,
    }))
}
/// Append content without reopening a native item.
fn delta(text: &str) -> ItemEvent {
    ItemEvent::Message {
        event: MessageItemEvent::Delta(text.into()),
    }
}
/// Select a normal native end without implying that a Harness goal succeeded.
fn normal() -> TurnOutcome {
    TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
    }
}

#[test]
fn message_replays_are_idempotent_and_invalid_updates_preserve_the_record() -> Result<()> {
    let mut turn = Turn::new("local".into(), address(), 0);
    let id = ItemId::new("message")?;
    assert!(
        turn.record_item_message(&id, &delta("orphan"), Vec::new(), 0)
            .is_err()
    );
    assert!(turn.messages().is_empty());
    let started = message("first", None);
    assert!(turn.record_item_message(&id, &started, Vec::new(), 0)?);
    assert_eq!(turn.messages()[0].id(), "local:message:1");
    turn.record_item_message(&id, &delta(" second"), Vec::new(), 0)?;
    assert!(!turn.record_item_message(&id, &started, Vec::new(), 0)?);
    assert_eq!(turn.messages()[0].text(), "first second");
    turn.record_item_message(
        &id,
        &ItemEvent::Message {
            event: MessageItemEvent::Classified(MessageClassification::Known(
                AgentMessageRole::Commentary,
            )),
        },
        Vec::new(),
        0,
    )?;
    let completed = message_end("authoritative");
    turn.record_item_message(&id, &completed, Vec::new(), 0)?;
    turn.record_item_message(&id, &completed, Vec::new(), 0)?;
    let before = turn.clone();
    assert!(!turn.record_item_message(&id, &started, Vec::new(), 0)?);
    let conflicting_start = message("different start", None);
    let error = turn
        .record_item_message(&id, &conflicting_start, Vec::new(), 0)
        .unwrap_err();
    assert!(matches!(
        error,
        forge_provider_api::ProviderError::Failure { failure, .. }
            if failure.operation() == forge_provider_api::ProviderOperation::TurnStart
                && failure.kind() == forge_provider_api::ProviderFailureKind::Protocol
    ));
    assert!(
        turn.record_item_message(&id, &message_end("contradictory"), Vec::new(), 0)
            .is_err()
    );
    assert_eq!(turn.messages().len(), before.messages().len());
    assert_eq!(turn.messages()[0].state(), before.messages()[0].state());
    assert_eq!(turn.messages()[0].text(), before.messages()[0].text());
    assert_eq!(
        turn.messages()[0].classification(),
        MessageClassification::Known(AgentMessageRole::Commentary)
    );
    Ok(())
}

/// Settling a turn assigns the roles a late-classifying adapter never reported.
///
/// The last prose still streaming without a role becomes the response and earlier ones
/// commentary, which is the rule those adapters apply at their own turn end. Roles the
/// adapter did report, and prose it completed, keep what the adapter said.
#[test]
fn settlement_classifies_prose_left_streaming_without_a_role() -> Result<()> {
    let mut turn = Turn::new("local".into(), address(), 0);
    let mut event = |id: &str, event: &ItemEvent| -> Result<()> {
        turn.record_item_message(&ItemId::new(id)?, event, Vec::new(), 0)?;
        Ok(())
    };
    event("completed", &message("completed without a role", None))?;
    event("completed", &message_end("completed without a role"))?;
    event(
        "known",
        &message("known commentary", Some(AgentMessageRole::Commentary)),
    )?;
    event("earlier", &message("earlier pending prose", None))?;
    event("last", &message("partial reply", None))?;
    turn.finish(TurnOutcome::Interrupted, 5)?;
    let settled = turn
        .messages()
        .iter()
        .map(|message| (message.text(), message.role(), message.state()))
        .collect::<Vec<_>>();
    assert_eq!(
        settled,
        [
            ("completed without a role", None, MessageState::Completed),
            (
                "known commentary",
                Some(AgentMessageRole::Commentary),
                MessageState::Interrupted
            ),
            (
                "earlier pending prose",
                Some(AgentMessageRole::Commentary),
                MessageState::Interrupted
            ),
            (
                "partial reply",
                Some(AgentMessageRole::Response),
                MessageState::Interrupted
            ),
        ],
    );
    // The adapter's own late report of the same role is a replay, not a conflict.
    turn.record_item_message(
        &ItemId::new("last")?,
        &ItemEvent::Message {
            event: MessageItemEvent::Classified(MessageClassification::Known(
                AgentMessageRole::Response,
            )),
        },
        Vec::new(),
        0,
    )?;
    assert_eq!(turn.messages()[3].role(), Some(AgentMessageRole::Response));
    Ok(())
}
