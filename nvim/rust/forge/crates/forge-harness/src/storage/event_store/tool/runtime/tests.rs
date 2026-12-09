use forge_provider_api::{
    InspectableArguments, ItemCompletion, ItemId, ItemStart, ProviderEvent, TextUpdate,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent,
    turn::{TurnCompletionReason, TurnStarted},
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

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
fn ordinary_tool_writes_keep_the_original_group_and_stream_after_turn_settlement() -> Result<()> {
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
    let original_turn = exchange
        .turn_by_address(&address)
        .context("missing live tool turn")?
        .id()
        .to_owned();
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
    let update = exchange
        .observe_provider_evidence(
            &scope,
            &event(ItemEvent::Tool {
                event: ToolItemEvent::TitleChanged("renamed".into()),
            }),
            14,
            Vec::new(),
        )?
        .tool_metadata
        .context("missing metadata change")?;
    store.save_tool_metadata(&exchange, &update, None)?;
    assert!(store.save_tool_metadata(&exchange, &update, None).is_err());
    let append = exchange
        .observe_provider_evidence(
            &scope,
            &event(ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("λ".into())),
            }),
            15,
            Vec::new(),
        )?
        .tool_output
        .context("missing output append")?;
    let connection = store.connection_mut();
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let transaction = connection.transaction()?;
    SqliteStore::event_append_tool(&transaction, &exchange.session_id, &append)?;
    SqliteStore::event_append_tool(&transaction, &exchange.session_id, &append)?;
    transaction.commit()?;
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let page = store.tool_output_page(&exchange.id, &original_turn, "command", 0, 1)?;
    assert_eq!(page.output, "λ");
    assert_eq!(page.total_chars, 1);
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
    let SettledToolAppend::Appended {
        exchange_id,
        output,
    } = store.append_settled_tool_output("session", call.clone(), "🙂")?
    else {
        bail!("late background append was not accepted");
    };
    assert_eq!(exchange_id, exchange.id);
    assert_eq!(output.offset, "λ".len());
    assert_eq!(output.turn_id, original_turn);
    assert_eq!(saved_summary(&store)?, first_summary);
    let (bytes, length) = store.tool_output_bytes(&exchange.id, &original_turn, "command", 1, 2)?;
    assert_eq!(bytes, "λ🙂".as_bytes()[1..3]);
    assert_eq!(length, u64::try_from("λ🙂".len())?);
    let completion = ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: None,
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
    assert!(
        store
            .append_settled_tool_output("session", call.clone(), "obsolete")
            .is_err()
    );
    let opening_id: i64 = store.connection().query_row(
        "SELECT id FROM tool_call WHERE item_id = ?1",
        [id],
        |row| row.get(0),
    )?;
    assert_eq!(opening_id, original);
    assert_eq!(
        snapshot(store.connection(), tool, &call)?.tool.title,
        "late heading"
    );
    assert_eq!(
        snapshot(store.connection(), tool, &call)?.tool.state(),
        ToolState::Completed
    );
    Ok(())
}
