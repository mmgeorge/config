use forge_provider_api::{
    InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent,
    turn::{TurnCompletionReason, TurnStarted},
};

use crate::session::turn_fixtures as test_support;
use crate::{
    history::{
        event_store::{admission, admitted_input::AdmittedTurnInput},
        test::session as fixture_session,
    },
    session::ExchangeOutcome,
};
use forge_exchange::turn::{ToolState, TurnOutcome};

use super::*;

#[test]
fn batched_settlement_writes_staged_tools_once_without_mid_exchange_commits() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&fixture_session("session", "/workspace"))?;
    store.lock_session("session", "owner")?;
    let mut exchange = crate::history::test::running_exchange("exchange");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let mut address = test_support::address(&exchange, "native-turn");
    let transaction = store.connection_mut().transaction()?;
    let turn_id = admission::allocate_turn(
        &transaction,
        &exchange.id.as_str().into(),
        "mock",
        None,
        9,
        &AdmittedTurnInput::default(),
    )?;
    transaction.commit()?;
    address.scope.turn_id = turn_id.clone();
    address.turn_id = turn_id;
    let call = ToolAddress {
        turn: address.clone(),
        item_id: ItemId::new("command")?,
    };
    let scope = address.scope.clone().into();
    let start = crate::session::fixture::start(
        &mut exchange,
        &scope,
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(10)),
        },
    )?
    .context("missing initial start")?;
    assert!(
        store
            .stage_root_native_turn_start(&mut exchange, &start, &[], None, None)?
            .0
    );
    let event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: call.item_id.clone(),
        event,
    };
    for (observation, now) in [
        (
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "original".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            })),
            11,
        ),
        (
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            12,
        ),
        (
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
            },
            13,
        ),
        (
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
            14,
        ),
    ] {
        let change =
            exchange.observe_provider_evidence(&scope, &event(observation), now, Vec::new())?;
        if let crate::session::ExchangeChange::Tool(edit) = change {
            store.stage_tool_in_memory(&exchange, &edit, None)?;
        }
    }
    // Zero tool rows exist in SQLite before settlement.
    let tool_count_before: i64 = store.connection().query_row(
        "SELECT count(*) FROM tool_call WHERE exchange_id = ?1",
        [&exchange.id],
        |row| row.get(0),
    )?;
    assert_eq!(tool_count_before, 0);

    let result = forge_provider_api::TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        16,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 16)?
        .context("terminal turn")?;
    store.stage_terminal_turn_in_memory(&exchange, &terminal, &[], None)?;
    exchange.apply_terminal_turn(&terminal);
    exchange.finish(ExchangeOutcome::Complete, 17)?;
    store.save_event_exchange_close(&exchange)?;

    let reopened = store
        .load_exchange(&exchange.id)?
        .context("settled exchange")?;
    let (_, tool, _) = reopened
        .tool_history_record(&call)
        .context("persisted tool")?;
    assert_eq!(tool.title, "original");
    assert_eq!(tool.state(), ToolState::Completed);
    Ok(())
}
