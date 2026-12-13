use forge_exchange::{
    ExchangeClock, ExchangeOutcome, InputIntent, change::ProviderChangeIndex,
    turn::test_support::ObserveEvent,
};

#[test]
fn provider_turn_identity_survives_steering_and_rejects_late_tools() {
    use forge_exchange::turn::test_support::{item_event, turn_event};
    use forge_exchange::turn::{TurnOutcome, TurnState};
    use forge_provider_api::{
        AgentMessageRole, InspectableArguments, ItemCompletion, ItemEvent, ItemStart,
        ToolCompletion, ToolDescriptor, ToolItemEvent, TurnEvent,
    };
    let mut exchange = forge_exchange::test_support::running_exchange("interaction-one");
    exchange.created_at_ms = 1;
    exchange.clock = ExchangeClock::Paused { elapsed_ms: 0 };
    let address = forge_exchange::turn::test_support::address(&exchange, "first");
    let mut event = turn_event(
        &address.clone(),
        TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(10)),
    );
    assert!(exchange.observe_event(&event, 10).unwrap());
    event = forge_exchange::turn::test_support::message(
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
    event = forge_exchange::turn::test_support::message(
        &address,
        "message-two",
        Some(AgentMessageRole::Response),
        "After steering",
    );
    assert!(exchange.observe_event(&event, 11).unwrap());
    assert_eq!(exchange.turn[0].messages().len(), 2);
    assert_eq!(
        exchange.turn[0].messages()[0].provider_id(),
        &forge_provider_api::ItemId::new("message-one").unwrap()
    );
    assert_eq!(
        exchange.turn[0].messages()[0].delivery(),
        forge_exchange::turn::MessageDelivery::Commentary
    );
    assert_eq!(exchange.turn[0].messages()[1].text(), "After steering");
    assert_eq!(
        exchange.turn[0].messages()[1].provider_id(),
        &forge_provider_api::ItemId::new("message-two").unwrap()
    );
    assert_eq!(
        exchange.turn[0].messages()[1].delivery(),
        forge_exchange::turn::MessageDelivery::Final
    );
    assert_eq!(exchange.turn.len(), 1);
    let first_id = exchange.turn[0].id().to_owned();
    let path = format!(
        "D:/editor/state/v{}/plan-workspaces/session/plan/files/src/edit.rs",
        forge_harness::storage::state::VERSION
    );
    forge_exchange::turn::test_support::tool(
        &mut exchange,
        &address,
        "change",
        ItemStart::FileChange(ToolDescriptor {
            name: "edit".into(),
            title: "edit".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(serde_json::json!({})),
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
            ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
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
    assert_edit_navigation(&exchange, &path);
    let result = forge_provider_api::TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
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
    event = turn_event(&address, TurnEvent::Completed(completed));
    assert!(exchange.observe_event(&event, 20).unwrap());
    event = item_event(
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
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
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

/// Session-relative labels must retain their original jump targets across storage.
fn assert_edit_navigation(exchange: &forge_exchange::Exchange, original: &str) {
    use super::{TranscriptAction, project_exchange_at};
    let saved = serde_json::from_value(serde_json::to_value(exchange).unwrap()).unwrap();
    for exchange in [exchange, &saved] {
        let tree = project_exchange_at(exchange, 12).unwrap();
        let file = tree
            .entry
            .block
            .iter()
            .find(|block| block.text.row(0) == Some("Modified <session>/files/src/edit.rs +1 -1"))
            .expect("session edit label");
        assert!(file.metadata.fold[0].expand_children);
        let body = tree
            .entry
            .block
            .iter()
            .find(|block| block.text.row(0) == Some("old"))
            .expect("edit hunk");
        assert_eq!(body.text.wire_rows(), ["old", "new", "context"]);
        let gutter: String = body.metadata.gutter[1]
            .chunk
            .iter()
            .map(|chunk| chunk.text.as_str())
            .collect();
        assert!(gutter.contains("20") && gutter.contains('+'));
        assert!(tree.action.values().any(|action| matches!(action, TranscriptAction::File { path, line: 20, .. } if path == original)));
        assert!(
            !tree.action.values().any(
                |action| matches!(action, TranscriptAction::File { path, .. } if path == "gone")
            )
        );
    }
}
