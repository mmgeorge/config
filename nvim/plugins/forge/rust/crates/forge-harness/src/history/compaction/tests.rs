use super::*;
use crate::error::Context;
use crate::session::TerminalCompactionPolicy;
use crate::session::provider::CompactionState;
use forge_exchange::CompactionPredecessor;

fn indexed_compaction_turn(
    store: &mut HistoryStore,
    session_id: &str,
    exchange_id: &str,
    ordinal: u64,
    at: i64,
) -> Result<(Exchange, TurnAddress)> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let mut exchange = super::super::test::running_exchange(exchange_id);
    exchange.session_id = session_id.into();
    exchange.agent_id = forge_thread_identity::primary_agent_id(session_id);
    exchange.ordinal = ordinal;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = crate::history::test::next_indexed_turn_address(store, &exchange)?;
    super::super::test::seed_turn_request(store, &address.scope, at - 1)?;
    let started = crate::session::fixture::start(
        &mut exchange,
        &address.scope.clone().into(),
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(at)),
        },
    )?
    .context("missing native start")?;
    assert!(
        store
            .stage_root_native_turn_start(&mut exchange, &started, &[], None, None)?
            .0
    );
    Ok((exchange, address))
}

fn close_indexed_compaction_turn(
    store: &mut HistoryStore,
    exchange: &mut Exchange,
    address: &TurnAddress,
    policy: TerminalCompactionPolicy,
) -> Result<()> {
    let result = forge_provider_api::TurnResult::new(
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        47,
        None,
        vec![],
        vec![],
        None,
    )?;
    let receipt =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn_with_compactions(address, &receipt, 47, policy)?
        .context("missing terminal evidence")?;
    exchange.apply_terminal_turn(&terminal);
    exchange.finish(crate::session::ExchangeOutcome::Complete, 48)?;
    store.save_exchange_close(exchange, &[])
}

#[test]
fn late_compaction_appends_to_its_admitted_turn_atomically() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = &mut HistoryStore::open(root.path())?;
    let session = "session";
    store.save_session(&super::super::test::session(session, "D:/work"))?;
    let (mut original, address) = indexed_compaction_turn(store, session, "original", 1, 40)?;
    let prior = Compaction {
        state: CompactionState::Completed,
        completed_at_ms: Some(46),
        ..running_compaction(&address, "prior", 45)
    };
    save_active_compaction(store, &mut original, &address, &prior, 46)?;
    let prior_node = original
        .source_node(0)
        .context("missing original compaction")?
        .id()
        .to_owned();
    close_indexed_compaction_turn(
        store,
        &mut original,
        &address,
        TerminalCompactionPolicy::UnconfirmThread { failed_at_ms: 47 },
    )?;
    let (current, current_address) = indexed_compaction_turn(store, session, "current", 2, 49)?;
    let late = Compaction {
        id: "late".into(),
        started_at_ms: None,
        completed_at_ms: None,
        ..prior
    };
    let mut unknown = address.clone();
    unknown.scope.turn_id = forge_provider_api::TurnId::new("99")?;
    unknown.turn_id.clone_from(&unknown.scope.turn_id);
    assert!(
        store
            .admit_late_exchange_compaction(&original.session_id, &unknown, &late, 54)?
            .is_none()
    );
    let mut wrong_native_turn = address.clone();
    wrong_native_turn.turn_id = forge_provider_api::TurnId::new("unrecognized")?;
    assert!(
        store
            .admit_late_exchange_compaction(session, &wrong_native_turn, &late, 50)?
            .is_none()
    );

    store.connection().execute_batch(
        "CREATE TEMP TRIGGER forbid_late_compaction_header_rewrite BEFORE UPDATE ON exchange
         BEGIN SELECT RAISE(ABORT,'late compaction rewrote its exchange header'); END;
         CREATE TEMP TRIGGER forbid_late_compaction_event BEFORE INSERT ON compaction
         WHEN NEW.provider_operation_id = 'late'
         BEGIN SELECT RAISE(ABORT,'late compaction append refused'); END;",
    )?;
    let error = store
        .admit_late_exchange_compaction(session, &address, &late, 50)
        .expect_err("the refused event must abort admission");
    assert!(
        format!("{error:#}")
            .contains("late compaction append refused")
    );
    let restored = store
        .load_exchange(&original.id)?
        .context("missing original exchange")?;
    assert_eq!(restored.source_node_count(), 1);
    assert_eq!(
        restored.source_node(0).context("missing prior row")?.id(),
        prior_node
    );
    store
        .connection()
        .execute_batch("DROP TRIGGER forbid_late_compaction_event")?;

    let first = store
        .admit_late_exchange_compaction(session, &address, &late, 50)?
        .context("missing admitted late compaction")?;
    assert!(matches!(
        &first.predecessor,
        CompactionPredecessor::DetachedOpening
    ));
    let repeat = store
        .admit_late_exchange_compaction(session, &address, &late, 50)?
        .context("missing replayed late compaction")?;
    assert_eq!(repeat.node.id(), first.node.id());
    assert!(matches!(
        &repeat.predecessor,
        CompactionPredecessor::Existing(_)
    ));
    assert!(
        store
            .admit_late_exchange_compaction(session, &current_address, &late, 50)?
            .is_none()
    );
    let restored = store
        .load_exchange(&original.id)?
        .context("missing original exchange")?;
    assert_eq!(restored.state(), original.state());
    assert_eq!(restored.completed_at_ms(), original.completed_at_ms());
    assert_eq!(restored.source_node_count(), 2);
    assert_eq!(
        restored.source_node(0).context("missing prior row")?.id(),
        prior_node
    );
    assert_eq!(
        restored
            .compactions()
            .last()
            .context("missing late compaction")?
            .completed_at_ms,
        Some(50)
    );
    assert!(
        store
            .load_exchange(&current.id)?
            .context("missing current exchange")?
            .compactions()
            .next()
            .is_none()
    );
    Ok(())
}

fn running_compaction(address: &TurnAddress, id: &str, at: i64) -> Compaction {
    Compaction {
        id: id.into(),
        thread_id: address.thread_id.as_str().into(),
        state: CompactionState::Running,
        manual: false,
        started_at_ms: Some(at),
        completed_at_ms: None,
        result: Default::default(),
    }
}

fn save_active_compaction(
    store: &mut HistoryStore,
    exchange: &mut Exchange,
    address: &TurnAddress,
    compaction: &Compaction,
    at: i64,
) -> Result<()> {
    let edit = store.retain_active_exchange_compaction(
        &exchange.session_id,
        exchange,
        compaction,
        at,
        Some(address),
    )?;
    assert!(exchange.update_compaction(&edit.node).is_some());
    Ok(())
}
