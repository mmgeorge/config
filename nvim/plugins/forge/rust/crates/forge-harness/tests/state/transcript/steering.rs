use forge_buffer::width::WidthProfile;
use forge_exchange::{
    ExchangeClock, ExchangeOutcome, InputIntent, change::ProviderChangeIndex,
    turn::test_support::ObserveEvent,
};
use forge_transcript::action::TranscriptAction;
use forge_transcript::render::{EntrySource, render};

#[test]
fn steering_keeps_both_messages_on_the_same_provider_turn() {
    use forge_exchange::turn::MessageDisplay;
    let (exchange, _) = steered_turn();
    assert_eq!(exchange.turn.len(), 1);
    let messages = exchange.turn[0].messages();
    assert_eq!(messages.len(), 2);
    for (message, id, text, display) in [
        (
            &messages[0],
            "message-one",
            "Before steering",
            MessageDisplay::Commentary,
        ),
        (
            &messages[1],
            "message-two",
            "After steering",
            MessageDisplay::Response,
        ),
    ] {
        assert_eq!(
            message.provider_id(),
            &forge_provider_api::ItemId::new(id).unwrap()
        );
        assert_eq!(message.text(), text);
        assert_eq!(message.display(), display);
    }
}

#[test]
fn edits_after_steering_keep_their_original_attribution_and_navigation() {
    use forge_provider_api::{
        InspectableArguments, FinishedItem, ItemEvent, ItemStart, ToolSnapshot, ToolDescriptor,
        ToolItemEvent,
    };
    let (mut exchange, address) = steered_turn();
    let path = format!(
        "D:/editor/state/v{}/plan-workspaces/session/plan/files/src/edit.rs",
        forge_harness::history::state::VERSION
    );
    forge_exchange::turn::test_support::tool(
        &mut exchange,
        &address,
        "change",
        ItemStart::FileChange(ToolDescriptor {
            name: "edit".into(),
            title: "edit".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::empty(),
        }),
        [
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Changes(forge_provider_api::ProviderChangeSet::from(vec![
                    forge_provider_api::ProviderFileChange {
                        path: path.clone(),
                        move_path: None,
                        kind: forge_provider_api::ProviderChangeKind::Update,
                        diff: "@@ -10,2 +20,2 @@ fn test\n-old\n+new\n context\n".into(),
                    },
                    forge_provider_api::ProviderFileChange {
                        path: "gone".into(),
                        move_path: None,
                        kind: forge_provider_api::ProviderChangeKind::Delete,
                        diff: "@@ -1 +0,0 @@\n-gone\n".into(),
                    },
                ])),
            },
            ItemEvent::Completed(FinishedItem::FileChange(ToolSnapshot {
                outcome: forge_provider_api::ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        ],
        12,
    )
    .unwrap();
    let mut changes = ProviderChangeIndex::default();
    changes.record(&exchange);
    assert!(
        changes.paths().contains(path.as_str()),
        "attribution depended on presentation segments"
    );
    assert_eq!(exchange.tools_for_turn(exchange.turn[0].id()).count(), 1);
    let indent = assert_edit_navigation(&exchange, &path);
    let narrow = render(
        EntrySource::standalone(&exchange),
        &WidthProfile {
            columns: indent + 28,
            ..Default::default()
        },
        12,
        false,
        &Default::default(),
        &Default::default(),
        &mut Default::default(),
    )
    .unwrap();
    assert!(
        narrow
            .entry
            .block
            .iter()
            .any(|block| { block.text.row(0) == Some("Modified …/src/edit.rs +1 -1") })
    );
}

#[test]
fn completed_turn_rejects_late_tools_and_cannot_be_reused() {
    use forge_exchange::turn::test_support::{item_event, turn_event};
    use forge_exchange::turn::{TurnOutcome, TurnState};
    use forge_provider_api::{ItemEvent, ToolItemEvent, TurnEvent};
    let (mut exchange, address) = started_turn();
    let first_id = exchange.turn[0].id().to_owned();
    let result = forge_provider_api::TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        20,
        None,
        vec![],
        vec![],
        None,
    )
    .unwrap();
    let completed =
        forge_provider_runtime::test_fixtures::completed_turn(address.scope.clone(), result)
            .unwrap();
    let event = turn_event(&address, TurnEvent::Completed(completed));
    assert!(exchange.observe_event(&event, 20).unwrap());
    let event = item_event(
        &address,
        "late",
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
    );
    assert!(!exchange.observe_event(&event, 30).unwrap());
    assert_eq!(
        exchange.turn[0].state(),
        TurnState::Finished {
            outcome: TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal
            }
        }
    );
    assert!(exchange.start_turn(address, 40).is_err());
    exchange
        .start_turn(
            forge_exchange::turn::test_support::address(&exchange, "second"),
            50,
        )
        .unwrap();
    assert_eq!(exchange.turn.len(), 2);
    assert_ne!(exchange.turn[1].id(), first_id);
    assert!(exchange.finish(ExchangeOutcome::Complete, 60).is_err());
    exchange.finish(ExchangeOutcome::Cancelled, 60).unwrap();
    assert_eq!(
        exchange.turn[1].state(),
        TurnState::Finished {
            outcome: TurnOutcome::Interrupted
        }
    );
}

fn started_turn() -> (forge_exchange::Exchange, forge_provider_api::TurnAddress) {
    use forge_exchange::turn::test_support::turn_event;
    use forge_provider_api::TurnEvent;
    let mut exchange = forge_exchange::test_support::running_exchange("interaction-one");
    exchange.created_at_ms = 1;
    exchange.clock = ExchangeClock::Paused { elapsed_ms: 0 };
    let address = forge_exchange::turn::test_support::address(&exchange, "first");
    let event = turn_event(
        &address,
        TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(10)),
    );
    assert!(exchange.observe_event(&event, 10).unwrap());
    (exchange, address)
}

fn steered_turn() -> (forge_exchange::Exchange, forge_provider_api::TurnAddress) {
    use forge_provider_api::AgentMessageRole;
    let (mut exchange, address) = started_turn();
    let event = forge_exchange::turn::test_support::message(
        &address,
        "message-one",
        Some(AgentMessageRole::Commentary),
        "Before steering",
    );
    assert!(exchange.observe_event(&event, 10).unwrap());
    exchange
        .append_input(
            InputIntent::user_text("include enterprise URLs".into()),
            "include enterprise URLs".into(),
            11,
        )
        .unwrap();
    let event = forge_exchange::turn::test_support::message(
        &address,
        "message-two",
        Some(AgentMessageRole::Response),
        "After steering",
    );
    assert!(exchange.observe_event(&event, 11).unwrap());
    (exchange, address)
}

/// Session-relative labels must retain their original jump targets.
fn assert_edit_navigation(exchange: &forge_exchange::Exchange, original: &str) -> usize {
    use super::render_exchange_at;
    let tree = render_exchange_at(exchange, 12).unwrap();
    let file = tree
        .entry
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("Modified <session>/files/src/edit.rs +1 -1"))
        .expect("session edit label");
    assert!(file.metadata.fold[0].expand_children);
    let indent = file.metadata.layout.as_ref().unwrap().indent;
    let body = tree
        .entry
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("old"))
        .expect("edit hunk");
    assert_eq!(body.text.wire_rows(), ["old", "new", "context"]);
    assert_eq!(indent, body.metadata.layout.as_ref().unwrap().indent);
    let gutter: String = body.metadata.gutter[1]
        .chunk
        .iter()
        .map(|chunk| chunk.text.as_str())
        .collect();
    assert!(gutter.contains("20") && gutter.contains('+'));
    assert!(tree.action.values().any(
        |action| matches!(action, TranscriptAction::File { path, line: 20, .. } if path == original)
    ));
    assert!(
        !tree
            .action
            .values()
            .any(|action| matches!(action, TranscriptAction::File { path, .. } if path == "gone"))
    );
    indent
}
