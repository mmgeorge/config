use forge_provider_api::{
    InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent, TurnResult,
    turn::{TurnCompletionReason, TurnStarted},
};

use crate::session::turn_fixtures as test_support;
use crate::{
    error::{Context, Result},
    history::{
        SqliteStore,
        test::{allocate_fixture_turn, session as fixture_session},
    },
    session::ExchangeOutcome,
};
use forge_exchange::turn::{ToolAddress, ToolState, TurnOutcome};

#[test]
fn batched_settlement_keeps_live_items_out_of_sqlite_and_rolls_back_together() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&fixture_session("session", "/workspace"))?;
    store.lock_session("session", "owner")?;
    let mut exchange = crate::history::test::running_exchange("exchange");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = allocate_fixture_turn(&store, &exchange, 9)?;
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
    apply_message(
        &mut exchange,
        test_support::message(&address, "comment", None, "Checking"),
        11,
    )?;
    for (observation, now) in [
        (
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "original".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            })),
            12,
        ),
        (
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            13,
        ),
        (
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
            },
            14,
        ),
        (
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
            15,
        ),
    ] {
        exchange.observe_provider_evidence(&scope, &event(observation), now, Vec::new())?;
    }
    apply_message(
        &mut exchange,
        test_support::message_completed(&address, "comment", "Checking"),
        16,
    )?;
    apply_message(
        &mut exchange,
        test_support::message(
            &address,
            "reply",
            Some(forge_provider_api::AgentMessageRole::Response),
            "Done",
        ),
        17,
    )?;
    apply_message(
        &mut exchange,
        test_support::message_completed(&address, "reply", "Done"),
        18,
    )?;
    assert_eq!(table_counts(&store, &exchange.id)?, (0, 0, 0));

    let result = forge_provider_api::TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        19,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 19)?
        .context("terminal turn")?;
    store.stage_terminal_turn_in_memory(&exchange, &terminal, &[], None)?;
    exchange.apply_terminal_turn(&terminal);
    exchange.finish(ExchangeOutcome::Complete, 20)?;
    // Open the writer against the production schema before injecting the failing trigger.
    store.writer()?;
    store.connection().execute_batch(
        "CREATE TRIGGER reject_tool BEFORE INSERT ON tool_call
         BEGIN SELECT RAISE(ABORT, 'settlement tool refused'); END;",
    )?;
    let error = store.save_event_exchange_close(&exchange).unwrap_err();
    assert!(
        crate::history::distinct_cause_message(&error).contains("settlement tool refused"),
        "{error:?}"
    );
    assert_eq!(table_counts(&store, &exchange.id)?, (0, 0, 0));
    store
        .connection()
        .execute_batch("DROP TRIGGER reject_tool")?;
    store.save_event_exchange_close(&exchange)?;
    assert_eq!(table_counts(&store, &exchange.id)?, (1, 2, 1));

    let reopened = store
        .load_exchange(&exchange.id)?
        .context("settled exchange")?;
    let (_, tool, _) = reopened
        .tool_history_record(&call)
        .context("persisted tool")?;
    assert_eq!(tool.title, "original");
    assert_eq!(tool.state(), ToolState::Completed);
    let turn = &reopened.turn[0];
    assert!(matches!(
        turn.items(),
        [
            forge_exchange::turn::TurnItem::Message { .. },
            forge_exchange::turn::TurnItem::Tool { .. },
            forge_exchange::turn::TurnItem::Message { .. },
        ]
    ));
    assert_eq!(turn.messages()[0].text(), "Checking");
    assert_eq!(turn.messages()[1].text(), "Done");
    Ok(())
}

fn table_counts(store: &SqliteStore, exchange_id: &str) -> Result<(i64, i64, i64)> {
    Ok(store.connection().query_row(
        "SELECT (SELECT count(*) FROM turn WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL),
                (SELECT count(*) FROM exchange_text WHERE exchange_id = ?1),
                (SELECT count(*) FROM tool_call WHERE exchange_id = ?1)",
        [exchange_id],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?)
}

fn apply_message(
    exchange: &mut forge_exchange::Exchange,
    observation: crate::session::provider::HarnessEvent,
    at: i64,
) -> Result<()> {
    let crate::session::provider::HarnessEvent::Native { scope, event, .. } = observation else {
        unreachable!("fixture message is native");
    };
    exchange.observe_provider_evidence(&scope, &event, at, Vec::new())?;
    Ok(())
}

#[test]
fn settlement_retains_overlapping_approval_resolutions() -> Result<()> {
    use crate::session::provider::{
        ApprovalRequestId, ApprovalScope, PermissionApprovalEvent, PermissionApprovalRequest,
        PermissionApprovalResolution,
    };
    use std::collections::BTreeSet;

    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&fixture_session("session", "D:/work"))?;
    let mut exchange = crate::history::test::running_exchange("approval-wait");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = allocate_fixture_turn(&store, &exchange, 29)?;
    let owner = crate::session::provider::EventScope::from(address.scope.clone());
    let scope = ApprovalScope::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
    };
    exchange.observe_provider_evidence(
        &owner,
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(30)),
        },
        30,
        Vec::new(),
    )?;

    let requested = |id: &str| -> Result<_> {
        Ok(PermissionApprovalEvent::Requested(
            PermissionApprovalRequest {
                request_id: ApprovalRequestId::new(id)?,
                scope: scope.clone(),
                reason: None,
                targets: Vec::new(),
                deadline: None,
            },
        ))
    };
    let resolved = |id: &str, resolved_at_ms| -> Result<_> {
        Ok(PermissionApprovalEvent::Resolved(
            PermissionApprovalResolution {
                request_id: ApprovalRequestId::new(id)?,
                scope: scope.clone(),
                targets: Vec::new(),
                resolved_at_ms,
            },
        ))
    };
    let apply = |exchange: &mut forge_exchange::Exchange, event: &PermissionApprovalEvent, at| {
        exchange
            .commit_approval_observation(&owner, event, at, |_, _| Ok::<_, crate::HarnessError>(()))
    };
    assert!(apply(&mut exchange, &requested("first")?, 40)?.is_some());
    assert!(exchange.execution_started_at_ms().is_none());
    let question = BTreeSet::from(["question".to_owned()]);
    assert!(
        exchange.commit_question_waits(
            &question,
            41,
            |_, _, _, _| Ok::<_, crate::HarnessError>(())
        )?
    );
    assert!(apply(&mut exchange, &requested("second")?, 42)?.is_some());
    assert!(apply(&mut exchange, &resolved("first", 43)?, 43)?.is_some());
    assert!(exchange.metrics.awaiting_approval());
    assert!(exchange.metrics.awaiting_answer());
    assert!(exchange.execution_started_at_ms().is_none());

    let resolution = resolved("second", 44)?;
    assert!(apply(&mut exchange, &resolution, 44)?.is_some());
    assert!(!exchange.metrics.awaiting_approval());
    assert!(exchange.metrics.awaiting_answer());
    assert!(exchange.execution_started_at_ms().is_none());
    assert!(apply(&mut exchange, &resolution, 45)?.is_none());
    assert!(
        exchange.commit_question_waits(&BTreeSet::new(), 50, |_, _, _, _| Ok::<
            _,
            crate::HarnessError,
        >(()),)?
    );
    assert_eq!(exchange.execution_started_at_ms(), Some(50));
    assert!(!exchange.metrics.awaiting_user());
    assert_eq!(
        exchange.approval_resolution[0].request_id().as_str(),
        "first"
    );
    assert_eq!(
        exchange.approval_resolution[1].request_id().as_str(),
        "second"
    );
    let result = TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        51,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 51)?
        .context("turn remained open")?;
    exchange.apply_terminal_turn(&terminal);
    exchange.finish(ExchangeOutcome::Complete, 52)?;
    store.save_event_exchange_close(&exchange)?;
    let saved = store
        .load_exchange(&exchange.id)?
        .context("saved approval owner")?;
    assert_eq!(saved.approval_resolution.len(), 2);
    for (event, (id, at)) in saved
        .approval_resolution
        .iter()
        .zip([("first", 43), ("second", 44)])
    {
        let PermissionApprovalEvent::Resolved(resolution) = event else {
            crate::error::bail!("saved approval was not resolved")
        };
        assert_eq!(resolution.request_id.as_str(), id);
        assert_eq!(resolution.resolved_at_ms, at);
        assert!(resolution.targets.is_empty());
        assert!(
            matches!(&resolution.scope, ApprovalScope::Turn{thread_id,turn_id}
            if thread_id == &address.thread_id && turn_id == &address.turn_id)
        );
    }
    Ok(())
}
