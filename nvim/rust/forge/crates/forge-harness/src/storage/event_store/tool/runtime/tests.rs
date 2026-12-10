use forge_provider_api::{
    InspectableArguments, ItemCompletion, ItemId, ItemStart, ProviderEvent, TextUpdate,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent,
    turn::{TurnCompletionReason, TurnStarted},
};

use crate::{
    provider::ProviderInput,
    session::SessionStore,
    storage::{
        event_store::{admission, admitted_input::AdmittedTurnInput},
        test::session as fixture_session,
    },
    turn::{ToolState, TurnOutcome, test_support},
};

use super::*;

#[test]
fn ordinary_tool_writes_keep_the_original_group_after_turn_settlement() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&fixture_session("session", "/workspace"))?;
    store.lock_session("session", "owner")?;
    let mut exchange = crate::storage::test::running_exchange("exchange");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let mut address = test_support::address(&exchange, "native-turn");
    let transaction = store.connection_mut().transaction()?;
    let turn_id = admission::allocate_turn(
        &transaction,
        &exchange.id.as_str().into(),
        "mock",
        None,
        9,
        &AdmittedTurnInput::new(ProviderInput::from_user_text(&exchange.prompt)),
    )?;
    transaction.commit()?;
    address.scope.turn_id = turn_id.clone();
    address.turn_id = turn_id;
    let call = ToolAddress {
        turn: address.clone(),
        item_id: ItemId::new("command")?,
    };
    let owner = turn_owner("session", &call)?;
    let scope = address.scope.clone().into();
    let start = exchange
        .observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            },
            10,
            Vec::new(),
        )?
        .turn_start
        .context("missing initial start")?;
    assert!(store.save_native_turn_start(&exchange, &start, &[])?);
    let event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: call.item_id.clone(),
        event,
    };
    let admission = exchange
        .observe_provider_evidence(
            &scope,
            &event(ItemEvent::Started(ItemStart::CommandExecution(
                ToolDescriptor {
                    name: "exec".into(),
                    title: "original".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                },
            ))),
            11,
            Vec::new(),
        )?
        .tool_lifecycle
        .context("missing tool admission")?;
    assert!(store.save_addressed_item_admission(&exchange, None, Some(&admission))?);
    let id = call.item_id.as_str();
    let tool = ToolOwner {
        turn: owner,
        item_id: id,
    };
    let original: i64 = store.connection().query_row(
        "SELECT id FROM tool_call WHERE item_id = ?1",
        [id],
        |row| row.get(0),
    )?;
    for (observation, now) in [
        (ToolItemEvent::ExecutionStarted, 12),
        (ToolItemEvent::Backgrounded, 13),
    ] {
        let update = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Tool { event: observation }),
                now,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("missing tool activity")?;
        store.save_tool_lifecycle(&exchange, &update)?;
    }
    exchange.observe_provider_evidence(
        &scope,
        &event(ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("λ".into())),
        }),
        15,
        Vec::new(),
    )?;
    let transaction = store.connection_mut().transaction()?;
    let finish = super::super::super::turn::TurnFinish {
        outcome: TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        checkpoint_id: None,
        observed_duration_ms: None,
        reported_duration_ms: None,
        cause: None,
    };
    assert!(super::super::super::turn::record::settle(
        &transaction,
        owner,
        16,
        Some(&super::super::super::turn::fixture::collected(&finish, 16)?),
        &finish,
    )?);
    let exchange_id = row_id(&exchange.id)?;
    let outcome = crate::exchange::ExchangeOutcome::Complete;
    transaction.execute(
        "UPDATE exchange SET state = 3, closed_at_ms = 17, observed_elapsed_ms = 7 WHERE id = ?1",
        [exchange_id],
    )?;
    let mut summary = super::super::super::exchange_summary::record::CompletedExchangeSummary::new(
        exchange_id,
        outcome,
    );
    summary.tool_count = 1;
    summary.write_row(&transaction)?;
    transaction.commit()?;
    let saved_summary = |store: &SqliteStore| -> Result<(i64, u64, u64)> {
        Ok(store.connection().query_row(
            "SELECT exchange.closed_at_ms, exchange_summary.tool_count, exchange_summary.tool_success_count
             FROM exchange_summary JOIN exchange ON exchange.id = exchange_summary.exchange_id
             WHERE exchange_summary.exchange_id = ?1",
            [&exchange.id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?)
    };
    let first_summary = saved_summary(&store)?;
    assert_eq!(first_summary, (17, 1, 0));
    assert!(matches!(
        store.update_settled_tool(
            "session",
            call.clone(),
            &ItemEvent::Tool {
                event: ToolItemEvent::TitleChanged("late heading".into())
            },
            18,
        )?,
        SettledToolUpdate::Updated { .. }
    ));
    assert_eq!(saved_summary(&store)?, first_summary);
    let completion = ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: Some("late raw tool output".into()),
        changes: Default::default(),
    }));
    assert!(matches!(
        store.update_settled_tool("session", call.clone(), &completion, 25)?,
        SettledToolUpdate::Updated { .. }
    ));
    let refreshed = saved_summary(&store)?;
    assert_eq!(refreshed, (17, 1, 1));
    assert!(matches!(
        store.update_settled_tool("session", call.clone(), &completion, 26)?,
        SettledToolUpdate::Ignored
    ));
    assert_eq!(saved_summary(&store)?, refreshed);
    let opening_id: i64 = store.connection().query_row(
        "SELECT id FROM tool_call WHERE item_id = ?1",
        [id],
        |row| row.get(0),
    )?;
    assert_eq!(opening_id, original);
    assert_eq!(
        find_snapshot(store.connection(), tool, &call, true)?
            .context("saved tool")?
            .tool
            .title,
        "late heading"
    );
    assert_eq!(
        find_snapshot(store.connection(), tool, &call, true)?
            .context("saved tool")?
            .tool
            .state(),
        ToolState::Completed
    );
    assert!(
        find_snapshot(store.connection(), tool, &call, true)?
            .context("saved tool")?
            .tool
            .output
            .is_empty()
    );
    Ok(())
}
