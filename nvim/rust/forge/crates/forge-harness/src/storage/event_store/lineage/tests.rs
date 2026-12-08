use anyhow::Result;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, params};

use super::super::exchange::{ExchangeOwner, Opening, OpeningInput};
use super::{
    ForkSelection, VisibleRange, latest_fork_selection, settled_turn_at, turn_finish,
    visible_ranges,
};
use crate::exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use crate::storage::event_store::{schema, turn};

#[test]
fn nested_forks_can_pin_an_inherited_event_from_a_tombstoned_source() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    exchange(&transaction, "root", "1")?;
    request(&transaction, "root", "1", "1")?;
    let finish = finish(&transaction, "root", "1", "1")?;
    session(&transaction, "child", Some("root"), Some(1))?;
    session(&transaction, "grandchild", Some("child"), Some(1))?;
    exchange(&transaction, "root", "3")?;
    transaction.execute(
        "UPDATE session SET deleted = 1 WHERE id IN ('root', 'child')",
        [],
    )?;

    assert_eq!(
        visible_ranges(&transaction, "grandchild")?,
        [
            VisibleRange {
                session_id: "grandchild".into(),
                through_event_id: i64::MAX
            },
            VisibleRange {
                session_id: "child".into(),
                through_event_id: finish
            },
            VisibleRange {
                session_id: "root".into(),
                through_event_id: finish
            },
        ],
    );
    let ForkSelection::Settled(selected) = latest_fork_selection(&transaction, "grandchild")?
    else {
        panic!("the inherited finish should remain visible");
    };
    assert_eq!(selected.event_id, finish);
    assert_eq!(
        settled_turn_at(&transaction, "grandchild", "1", "1")?
            .unwrap()
            .event_id,
        finish
    );
    assert!(settled_turn_at(&transaction, "grandchild", "3", "1").is_err());
    assert_eq!(turn_finish(&transaction, "1")?.unwrap().event_id, finish);

    let ForkSelection::Settled(selected) = latest_fork_selection(&transaction, "child")? else {
        panic!("the finish at the child's inclusive cutoff should be visible");
    };
    assert_eq!(selected.event_id, finish);
    assert_eq!(selected.details.unwrap().outcome, TurnOutcome::Interrupted);
    Ok(())
}

#[test]
fn newest_exchange_opening_and_latest_settled_turn_are_independent() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    assert_eq!(
        latest_fork_selection(&transaction, "root")?,
        ForkSelection::NoProviderWork
    );
    exchange(&transaction, "root", "1")?;
    request(&transaction, "root", "1", "1")?;
    finish(&transaction, "root", "1", "1")?;
    exchange(&transaction, "root", "2")?;
    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('root', 1, 'check_finished', 0)",
        [],
    )?;
    assert_eq!(
        latest_fork_selection(&transaction, "root")?,
        ForkSelection::ExchangeWithoutTurn("2".into()),
    );
    request(&transaction, "root", "2", "4")?;
    let settled_event_id = finish(&transaction, "root", "2", "4")?;
    let pending_event_id = request(&transaction, "root", "2", "5")?;

    let ForkSelection::Pending(selected) = latest_fork_selection(&transaction, "root")? else {
        panic!("the newest request should be pending");
    };
    assert_eq!(selected.event_id, pending_event_id);
    let settled = settled_turn_at(&transaction, "root", "2", "4")?.unwrap();
    assert_eq!(settled.event_id, settled_event_id);
    assert_eq!(settled.turn_id, "4");
    assert_eq!(settled.details.unwrap().checkpoint_id, None);
    Ok(())
}

#[test]
fn forks_keep_the_disposition_visible_before_source_rollback() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    exchange(&transaction, "root", "1")?;
    request(&transaction, "root", "1", "1")?;
    let earlier_finish = finish(&transaction, "root", "1", "1")?;
    exchange(&transaction, "root", "2")?;
    request(&transaction, "root", "2", "3")?;
    let latest_finish = finish(&transaction, "root", "2", "3")?;
    let latest = ExchangeOwner {
        session_id: "root",
        exchange_id: "2",
    };
    latest.close(
        &transaction,
        4,
        ExchangeOutcome::Interrupted,
        None,
        Default::default(),
    )?;
    session(&transaction, "child", Some("root"), Some(3))?;
    let retired = latest.record_rollback(&transaction, 5, HistoryDisposition::RolledBack)?;
    assert_eq!(
        latest.record_rollback(&transaction, 6, HistoryDisposition::RolledBack)?,
        retired
    );
    assert_eq!(
        latest.disposition(&transaction, latest_finish)?,
        HistoryDisposition::Current
    );
    assert_eq!(
        latest.disposition(&transaction, retired)?,
        HistoryDisposition::RolledBack
    );

    let ForkSelection::Settled(source) = latest_fork_selection(&transaction, "root")? else {
        panic!("previous current history should remain forkable");
    };
    assert_eq!(source.event_id, earlier_finish);
    let child = settled_turn_at(&transaction, "child", "2", "3")?.unwrap();
    assert_eq!(child.event_id, latest_finish);
    assert!(settled_turn_at(&transaction, "root", "2", "3").is_err());
    Ok(())
}

#[test]
fn retraction_hides_the_opening_until_an_earlier_fork_cutoff() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    exchange(&transaction, "root", "1")?;
    request(&transaction, "root", "1", "1")?;
    let earlier_finish = finish(&transaction, "root", "1", "1")?;
    exchange(&transaction, "root", "2")?;
    request(&transaction, "root", "2", "3")?;
    let latest_finish = finish(&transaction, "root", "2", "3")?;
    session(&transaction, "child", Some("root"), Some(3))?;

    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('root', 2, 'exchange_retracted', 2)",
        [],
    )?;
    for (session, expected_finish) in [("root", earlier_finish), ("child", latest_finish)] {
        let ForkSelection::Settled(finish) = latest_fork_selection(&transaction, session)? else {
            panic!("expected a visible settled turn for {session}");
        };
        assert_eq!(finish.event_id, expected_finish);
    }
    assert!(settled_turn_at(&transaction, "root", "2", "3").is_err());
    assert_eq!(
        settled_turn_at(&transaction, "child", "2", "3")?
            .unwrap()
            .event_id,
        latest_finish
    );
    assert_eq!(
        turn_finish(&transaction, "3")?.unwrap().event_id,
        latest_finish
    );
    Ok(())
}

#[test]
fn lineage_rejects_cutoffs_outside_the_immediate_parents_view() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    session(&transaction, "other", None, None)?;
    exchange(&transaction, "root", "1")?;
    request(&transaction, "root", "1", "1")?;
    finish(&transaction, "root", "1", "1")?;
    exchange(&transaction, "root", "3")?;
    request(&transaction, "root", "3", "4")?;
    finish(&transaction, "root", "3", "4")?;
    exchange(&transaction, "other", "4")?;
    request(&transaction, "other", "4", "5")?;
    finish(&transaction, "other", "4", "5")?;
    session(&transaction, "child", Some("root"), Some(1))?;
    session(&transaction, "preparing", Some("root"), None)?;

    assert_eq!(visible_ranges(&transaction, "preparing")?.len(), 1);
    for (id, parent, cutoff) in [
        ("too-late", Some("child"), 4),
        ("4", Some("child"), 5),
        ("unpinned", Some("preparing"), 1),
    ] {
        session(&transaction, id, parent, Some(cutoff))?;
        assert!(visible_ranges(&transaction, id).is_err(), "{id}");
    }
    assert!(visible_ranges(&transaction, "missing").is_err());
    Ok(())
}

#[test]
fn lineage_rejects_a_cycle_across_unpinned_edges() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    session(&transaction, "child", Some("root"), None)?;
    transaction.execute(
        "UPDATE session SET parent_id = 'child', session_type = 5 WHERE id = 'root'",
        [],
    )?;
    transaction.execute(
        "INSERT INTO fork (session_id, state) VALUES ('root', 0)",
        [],
    )?;
    let error = visible_ranges(&transaction, "child").unwrap_err();
    assert!(error.to_string().contains("fork lineage cycle"));
    Ok(())
}

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize_current(&mut connection)?;
    Ok(connection)
}

fn session(
    connection: &Connection,
    id: &str,
    parent_id: Option<&str>,
    cutoff: Option<i64>,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                         deleted, created_at_ms, updated_at_ms)
         VALUES (?1, 'workspace', ?1, ?2, ?3, 'codex', '{}', 0, 0, 0)",
        params![id, if parent_id.is_some() { 5 } else { 0 }, parent_id],
    )?;
    if parent_id.is_some() {
        connection.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES (?1, 0, ?2)",
            params![id, cutoff],
        )?;
    }
    Ok(())
}

fn exchange(connection: &Connection, session_id: &str, exchange_id: &str) -> Result<i64> {
    connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id) VALUES (?1, ?2, 1, 0, 0, 1)",
        params![exchange_id, session_id],
    )?;
    let details = serde_json::to_string(&Opening {
        ordinal: exchange_id.parse()?,
        state: ExchangeState::Running,
        prompt_id: None,
        approval_mode: None,
        access_label: None,
        input: OpeningInput::UserText,
    })?;
    let event_id: i64 = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, 'exchange_opened', 0, ?3) RETURNING event_id",
        params![session_id, exchange_id, details],
        |row| row.get(0),
    )?;
    connection.execute(
        "UPDATE exchange SET opening_source_event_id = ?1 WHERE id = ?2",
        params![event_id, exchange_id],
    )?;
    Ok(event_id)
}

fn request(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
) -> Result<i64> {
    connection.execute(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (?1, ?2, 'codex', 0, 0)",
        params![turn_id, exchange_id],
    )?;
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
         VALUES (?1, ?2, ?3, 'turn_requested', 0) RETURNING event_id",
        params![session_id, exchange_id, turn_id],
        |row| row.get(0),
    )?)
}

fn finish(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
) -> Result<i64> {
    turn::TurnOwner {
        session_id,
        exchange_id,
        turn_id,
    }
    .finish(
        connection,
        1,
        &turn::TurnFinish {
            outcome: TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: Some(turn::InterruptionCause::OwnerLost),
        },
    )
}
