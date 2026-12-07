use anyhow::Result;
use rusqlite::{Connection, params};

use super::{
    Opening, PendingDelivery, RecipientDelivery, RecoveryBoundary, Route, Source, Transition,
    recover,
};
use crate::storage::event_store::schema;

#[test]
fn recovery_seeks_carried_deliveries_and_applies_later_settlement() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    exchange(&transaction, "child", "assignment")?;
    let settled = delivery("settled");
    let carried = delivery("carried");
    let settled_opening = settled.open(&transaction, 0, None, &opening("settled"), None)?;
    let carried_opening = carried.open(&transaction, 1, None, &opening("carried"), None)?;
    let attachment = carried.transition(
        &transaction,
        2,
        carried_opening,
        Transition::Attach("assignment"),
    )?;
    settled.transition(&transaction, 3, settled_opening, Transition::Retire)?;
    let close = close_event(&transaction, "child", "assignment")?;
    let pending = [PendingDelivery {
        delivery_id: "carried".into(),
        opening_event_id: carried_opening,
    }];
    let boundary = || RecoveryBoundary {
        event_id: close,
        pending: &pending,
    };

    let recovered = recover(&transaction, "child", Some(boundary()))?;
    assert_eq!(recovered[0].latest_event_id, attachment);
    assert_eq!(recovered[0].route, Route::Attached("assignment".into()));
    carried.transition(&transaction, 5, attachment, Transition::Acknowledge)?;
    delivery("new").open(&transaction, 6, None, &opening("new"), None)?;
    let recovered = recover(&transaction, "child", Some(boundary()))?;
    assert_eq!(recovered.len(), 1);
    assert_eq!(recovered[0].identity.delivery_id, "new");
    Ok(())
}

#[test]
fn idle_recipient_keeps_admission_order_and_sender_across_reattachment() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let first = delivery("first");
    let second = delivery("second");
    let first_opening = opening("first");
    let first_id = first.open(&transaction, 0, None, &first_opening, Some("body"))?;
    second.open(&transaction, 1, None, &opening("second"), None)?;
    assert!(
        recover(&transaction, "child", None)?
            .iter()
            .all(|delivery| delivery.route == Route::Inbox)
    );
    exchange(&transaction, "child", "first-assignment")?;
    exchange(&transaction, "child", "next-assignment")?;
    let attached = first.transition(
        &transaction,
        2,
        first_id,
        Transition::Attach("first-assignment"),
    )?;
    let returned = first.transition(&transaction, 3, attached, Transition::Return)?;
    assert_eq!(
        first.transition(&transaction, 3, attached, Transition::Return)?,
        returned
    );
    let reattached = first.transition(
        &transaction,
        4,
        returned,
        Transition::Attach("next-assignment"),
    )?;
    assert!(
        first
            .transition(&transaction, 5, attached, Transition::Return)
            .is_err()
    );
    assert_eq!(
        first.open(&transaction, 5, None, &first_opening, Some("body"))?,
        first_id
    );
    assert!(
        first
            .open(&transaction, 5, None, &opening("conflict"), Some("body"))
            .is_err()
    );

    let pending = recover(&transaction, "child", None)?;
    assert_eq!(pending.len(), 2);
    assert_eq!(pending[0].identity.opening_event_id, first_id);
    assert_eq!(pending[0].latest_event_id, reattached);
    assert_eq!(pending[0].route, Route::Attached("next-assignment".into()));
    assert_eq!(pending[0].opening, first_opening);
    assert_eq!(pending[0].stream_id.as_deref(), Some("body"));
    assert_eq!(pending[0].original_exchange_id, None);
    assert_eq!(pending[1].identity.delivery_id, "second");
    let returned = first.transition(&transaction, 6, reattached, Transition::Return)?;
    first.transition(&transaction, 7, returned, Transition::Retire)?;
    assert_eq!(recover(&transaction, "child", None)?.len(), 1);
    Ok(())
}

#[test]
fn recovery_ignores_inherited_delivery_events() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    exchange(&transaction, "child", "assignment")?;
    let opening_id = delivery("shared-id").open(
        &transaction,
        1,
        Some("assignment"),
        &opening("inherited"),
        None,
    )?;
    let close = close_event(&transaction, "child", "assignment")?;
    session(&transaction, "fork", Some("child"), Some(close))?;
    assert!(recover(&transaction, "fork", None)?.is_empty());
    let pending = [PendingDelivery {
        delivery_id: "shared-id".into(),
        opening_event_id: opening_id,
    }];
    assert!(
        recover(
            &transaction,
            "fork",
            Some(RecoveryBoundary {
                event_id: close,
                pending: &pending
            })
        )
        .is_err()
    );

    RecipientDelivery {
        session_id: "fork",
        delivery_id: "shared-id",
    }
    .open(&transaction, 3, None, &opening("local"), None)?;
    assert_eq!(
        recover(&transaction, "fork", None)?[0].opening.operation_id,
        "local"
    );
    let parent = recover(&transaction, "child", None)?;
    assert_eq!(parent[0].opening.operation_id, "inherited");
    assert_eq!(
        parent[0].original_exchange_id.as_deref(),
        Some("assignment")
    );
    Ok(())
}

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    session(&connection, "child", None, None)?;
    Ok(connection)
}

fn session(
    connection: &Connection,
    id: &str,
    parent: Option<&str>,
    cutoff: Option<i64>,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session (
             id, workspace_path, name, purpose, parent_id, fork_event_id, provider, settings,
             deleted, created_at_ms, updated_at_ms
         ) VALUES (?1, 'workspace', ?1, '{}', ?2, ?3, 'codex', '{}', 0, 0, 0)",
        params![id, parent, cutoff],
    )?;
    Ok(())
}

fn exchange(connection: &Connection, session_id: &str, exchange_id: &str) -> Result<()> {
    connection.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES (?1, ?2, 'running')",
        params![exchange_id, session_id],
    )?;
    Ok(())
}

fn close_event(connection: &Connection, session_id: &str, exchange_id: &str) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
         VALUES (?1, ?2, 'exchange_closed', 4) RETURNING event_id",
        params![session_id, exchange_id],
        |row| row.get(0),
    )?)
}

fn opening(operation_id: &str) -> Opening {
    Opening {
        operation_id: operation_id.into(),
        source: Source::ChildMessage {
            sender_session_id: "parent".into(),
        },
    }
}

fn delivery(delivery_id: &str) -> RecipientDelivery<'_> {
    RecipientDelivery {
        session_id: "child",
        delivery_id,
    }
}
