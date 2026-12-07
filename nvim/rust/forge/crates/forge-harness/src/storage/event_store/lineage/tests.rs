use anyhow::Result;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, params};

use super::super::exchange::ExchangeOwner;
use super::{
    ForkSelection, VisibleRange, latest_fork_selection, settled_turn_at, turn_finish,
    visible_ranges,
};
use crate::exchange::{ExchangeOutcome, HistoryDisposition};
use crate::storage::event_store::{schema, turn};

#[test]
fn nested_forks_can_pin_an_inherited_event_from_a_tombstoned_source() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    exchange(&transaction, "root", "first")?;
    let request = request(&transaction, "root", "first", "turn")?;
    let finish = finish(&transaction, "root", "first", "turn")?;
    session(&transaction, "child", Some("root"), Some(finish))?;
    session(&transaction, "grandchild", Some("child"), Some(request))?;
    exchange(&transaction, "root", "later")?;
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
                through_event_id: request
            },
            VisibleRange {
                session_id: "root".into(),
                through_event_id: request
            },
        ],
    );
    let ForkSelection::Pending(selected) = latest_fork_selection(&transaction, "grandchild")?
    else {
        panic!("the inherited request should remain pending in the clipped view");
    };
    assert_eq!(selected.turn_id, "turn");
    assert_eq!(settled_turn_at(&transaction, "grandchild", "first")?, None);
    assert!(settled_turn_at(&transaction, "grandchild", "later").is_err());
    assert_eq!(turn_finish(&transaction, "turn")?.unwrap().event_id, finish);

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
    exchange(&transaction, "root", "first")?;
    request(&transaction, "root", "first", "first-turn")?;
    finish(&transaction, "root", "first", "first-turn")?;
    exchange(&transaction, "root", "second")?;
    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('root', 'first', 'check_finished', 0)",
        [],
    )?;
    assert_eq!(
        latest_fork_selection(&transaction, "root")?,
        ForkSelection::ExchangeWithoutTurn("second".into()),
    );
    request(&transaction, "root", "second", "settled")?;
    let settled_event_id = finish(&transaction, "root", "second", "settled")?;
    let pending_event_id = request(&transaction, "root", "second", "pending")?;

    let ForkSelection::Pending(selected) = latest_fork_selection(&transaction, "root")? else {
        panic!("the newest request should be pending");
    };
    assert_eq!(selected.event_id, pending_event_id);
    let settled = settled_turn_at(&transaction, "root", "second")?.unwrap();
    assert_eq!(settled.event_id, settled_event_id);
    assert_eq!(settled.turn_id, "settled");
    assert_eq!(settled.details.unwrap().checkpoint_id, None);
    Ok(())
}

#[test]
fn forks_keep_the_disposition_visible_before_source_rollback() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    exchange(&transaction, "root", "earlier")?;
    request(&transaction, "root", "earlier", "earlier-turn")?;
    let earlier_finish = finish(&transaction, "root", "earlier", "earlier-turn")?;
    exchange(&transaction, "root", "latest")?;
    request(&transaction, "root", "latest", "latest-turn")?;
    let latest_finish = finish(&transaction, "root", "latest", "latest-turn")?;
    let latest = ExchangeOwner {
        session_id: "root",
        exchange_id: "latest",
    };
    latest.close(
        &transaction,
        4,
        ExchangeOutcome::Interrupted,
        None,
        Default::default(),
    )?;
    session(&transaction, "child", Some("root"), Some(latest_finish))?;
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
    let child = settled_turn_at(&transaction, "child", "latest")?.unwrap();
    assert_eq!(child.event_id, latest_finish);
    assert!(settled_turn_at(&transaction, "root", "latest").is_err());
    Ok(())
}

#[test]
fn retraction_hides_the_opening_until_an_earlier_fork_cutoff() -> Result<()> {
    use super::super::transcript::{self, Cursor, SessionEntry};

    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    let earlier = exchange(&transaction, "root", "earlier")?;
    request(&transaction, "root", "earlier", "earlier-turn")?;
    let earlier_finish = finish(&transaction, "root", "earlier", "earlier-turn")?;
    let latest = exchange(&transaction, "root", "latest")?;
    let item = transaction.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('root', 'latest', 'steering_confirmed', 0) RETURNING event_id",
        [],
        |row| row.get(0),
    )?;
    request(&transaction, "root", "latest", "latest-turn")?;
    let latest_finish = finish(&transaction, "root", "latest", "latest-turn")?;
    session(&transaction, "child", Some("root"), Some(latest_finish))?;

    let cursor = transcript::session_page(&transaction, "root", None, 1)?.next;
    assert_eq!(
        cursor,
        Some(Cursor::WithinExchange {
            opening_event_id: latest,
            position: super::super::transcript::ExchangeCursor { before: None },
        }),
    );
    let retracted = transaction.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES ('root', 'latest', 'exchange_retracted', 2) RETURNING event_id",
        [],
        |row| row.get(0),
    )?;
    for (session, expected_finish) in [("root", earlier_finish), ("child", latest_finish)] {
        let ForkSelection::Settled(finish) = latest_fork_selection(&transaction, session)? else {
            panic!("expected a visible settled turn for {session}");
        };
        assert_eq!(finish.event_id, expected_finish);
    }
    assert!(settled_turn_at(&transaction, "root", "latest").is_err());
    assert_eq!(
        settled_turn_at(&transaction, "child", "latest")?
            .unwrap()
            .event_id,
        latest_finish
    );
    assert_eq!(
        turn_finish(&transaction, "latest-turn")?.unwrap().event_id,
        latest_finish
    );

    let roots = transcript::openings(&transaction, "root", Some(retracted), 10)?;
    assert_eq!(
        roots
            .entries
            .iter()
            .map(|opening| opening.event_id)
            .collect::<Vec<_>>(),
        [earlier]
    );
    assert!(transcript::entry(&transaction, "root", latest)?.is_none());
    assert!(transcript::entry(&transaction, "root", item)?.is_none());
    assert_eq!(
        transcript::entry(&transaction, "child", item)?
            .unwrap()
            .introduction
            .event_id,
        item
    );
    assert!(transcript::exchange_page(&transaction, "root", latest, None, 10).is_err());
    assert_eq!(
        transcript::exchange_page(&transaction, "child", latest, None, 10)?
            .display
            .entries[0]
            .introduction
            .event_id,
        item,
    );
    let older = transcript::session_page(&transaction, "root", cursor, 1)?;
    let [SessionEntry::Exchange { root, .. }] = older.entries.as_slice() else {
        panic!("a stale cursor should advance to the preceding visible exchange");
    };
    assert_eq!(root.event.event_id, earlier);
    Ok(())
}

#[test]
fn lineage_rejects_cutoffs_outside_the_immediate_parents_view() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    session(&transaction, "root", None, None)?;
    session(&transaction, "other", None, None)?;
    let first = exchange(&transaction, "root", "first")?;
    let later = exchange(&transaction, "root", "later")?;
    let unrelated = exchange(&transaction, "other", "unrelated")?;
    session(&transaction, "child", Some("root"), Some(first))?;
    session(&transaction, "preparing", Some("root"), None)?;

    assert_eq!(visible_ranges(&transaction, "preparing")?.len(), 1);
    for (id, parent, cutoff) in [
        ("too-late", Some("child"), later),
        ("unrelated", Some("child"), unrelated),
        ("unpinned", Some("preparing"), first),
        ("parentless", None, first),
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
        "UPDATE session SET parent_id = 'child' WHERE id = 'root'",
        [],
    )?;
    let error = visible_ranges(&transaction, "child").unwrap_err();
    assert!(error.to_string().contains("fork lineage cycle"));
    Ok(())
}

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    Ok(connection)
}

fn session(
    connection: &Connection,
    id: &str,
    parent_id: Option<&str>,
    cutoff: Option<i64>,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session (
             id, workspace_path, name, purpose, parent_id, fork_event_id, provider, settings,
             deleted, created_at_ms, updated_at_ms
         ) VALUES (?1, 'workspace', ?1, '{}', ?2, ?3, 'codex', '{}', 0, 0, 0)",
        params![id, parent_id, cutoff],
    )?;
    Ok(())
}

fn exchange(connection: &Connection, session_id: &str, exchange_id: &str) -> Result<i64> {
    connection.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES (?1, ?2, 'running')",
        params![exchange_id, session_id],
    )?;
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES (?1, ?2, 'exchange_opened', 0) RETURNING event_id",
        params![session_id, exchange_id],
        |row| row.get(0),
    )?)
}

fn request(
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
    .request(connection, 0)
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
