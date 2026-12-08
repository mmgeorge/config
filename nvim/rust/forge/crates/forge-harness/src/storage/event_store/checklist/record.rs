//! Persist immutable Checklist display versions independently of provider receipts.

use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{exchange::ChecklistSnapshot, provider::ChecklistStatus};

use super::super::state_code::StateCode;

/// Capture the displayed checklist at an exchange boundary.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct ChecklistDisplay {
    pub(in crate::storage::event_store) id: i64,
    pub(in crate::storage::event_store) name: Option<String>,
    pub(in crate::storage::event_store) items: Vec<ChecklistDisplayItem>,
}

/// Store the identity, title, and lifecycle of one displayed checklist item.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct ChecklistDisplayItem {
    pub(in crate::storage::event_store) id: String,
    pub(in crate::storage::event_store) title: String,
    pub(in crate::storage::event_store) state: ChecklistStatus,
}

/// Preserve an ordered version in the transaction that publishes its provider observation.
///
/// A repeated observation with identical display facts reuses the latest version for the exchange.
pub(in crate::storage::event_store) fn write(
    transaction: &Connection,
    exchange_id: i64,
    snapshot: &ChecklistSnapshot,
) -> Result<i64> {
    ensure!(
        !transaction.is_autocommit(),
        "checklist writes require an owner transaction"
    );
    let name = snapshot.heading_name();
    let items: Vec<_> = snapshot
        .current
        .iter()
        .chain(&snapshot.superseded)
        .map(|item| ChecklistDisplayItem {
            id: item.id.clone(),
            title: item.title.trim().to_owned(),
            state: item.status,
        })
        .collect();

    if let Some(id) = latest_id(transaction, exchange_id)?
        && let Some(latest) = read(transaction, exchange_id, id)?
        && latest.name.as_deref() == name
        && latest.items == items
    {
        return Ok(id);
    }

    let id = transaction.query_row(
        "INSERT INTO checklist (exchange_id, name) VALUES (?1, ?2) RETURNING id",
        params![exchange_id, name],
        |row| row.get(0),
    )?;
    let mut insert = transaction.prepare_cached(
        "INSERT INTO checklist_item (checklist_id, item_id, ordinal, title, state)
         VALUES (?1, ?2, ?3, ?4, ?5)",
    )?;
    for (ordinal, item) in items.iter().enumerate() {
        insert.execute(params![
            id,
            item.id,
            i64::try_from(ordinal)?,
            item.title,
            StateCode(item.state)
        ])?;
    }
    Ok(id)
}

/// Get the last saved Checklist version for a closing or forked exchange.
pub(in crate::storage::event_store) fn latest_id(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Option<i64>> {
    Ok(connection
        .query_row(
            "SELECT id FROM checklist WHERE exchange_id = ?1 ORDER BY id DESC LIMIT 1",
            [exchange_id],
            |row| row.get(0),
        )
        .optional()?)
}

/// Resolve the exact Checklist version selected by its owning exchange.
pub(in crate::storage::event_store) fn read(
    connection: &Connection,
    exchange_id: i64,
    checklist_id: i64,
) -> Result<Option<ChecklistDisplay>> {
    let Some(name) = connection
        .query_row(
            "SELECT name FROM checklist WHERE exchange_id = ?1 AND id = ?2",
            params![exchange_id, checklist_id],
            |row| row.get(0),
        )
        .optional()?
    else {
        return Ok(None);
    };
    let mut statement = connection.prepare_cached(
        "SELECT item_id, title, state FROM checklist_item WHERE checklist_id = ?1 ORDER BY ordinal",
    )?;
    let items = statement
        .query_map([checklist_id], |row| {
            let StateCode(state) = row.get(2)?;
            Ok(ChecklistDisplayItem {
                id: row.get(0)?,
                title: row.get(1)?,
                state,
            })
        })?
        .collect::<rusqlite::Result<_>>()?;
    Ok(Some(ChecklistDisplay {
        id: checklist_id,
        name,
        items,
    }))
}

#[cfg(test)]
mod tests {
    use anyhow::Context;

    use super::*;
    use crate::exchange::ChecklistItem;

    #[test]
    fn saved_versions_preserve_order_and_ownership_without_events() -> Result<()> {
        #[expect(clippy::disallowed_methods, reason = "load a disposable v108 schema")]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v109.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 0, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_source_event_id)
             VALUES (1, 'source', 1, 1, 0, 1), (2, 'source', 1, 1, 0, 2);",
        )?;
        let transaction = connection.transaction()?;
        let mut snapshot = ChecklistSnapshot {
            scope_id: "main".into(),
            name: Some("Release".into()),
            revision: 1,
            complete: false,
            current: vec![
                item("verify", ChecklistStatus::Pending),
                item("build", ChecklistStatus::InProgress),
            ],
            superseded: vec![item("draft", ChecklistStatus::Superseded)],
        };
        let first = write(&transaction, 1, &snapshot)?;
        assert_eq!(write(&transaction, 1, &snapshot)?, first);
        snapshot.current[0].status = ChecklistStatus::Completed;
        let second = write(&transaction, 1, &snapshot)?;
        transaction.commit()?;

        let denied = |context: rusqlite::hooks::AuthContext<'_>| {
            use rusqlite::hooks::{AuthAction, Authorization};
            if matches!(
                context.action,
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                }
            ) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        };
        connection.authorizer(Some(denied))?;
        assert!(read(&connection, 2, second)?.is_none());
        assert_eq!(latest_id(&connection, 1)?, Some(second));
        let first = read(&connection, 1, first)?.context("first Checklist version")?;
        let second = read(&connection, 1, second)?.context("second Checklist version")?;
        assert_eq!(
            first
                .items
                .iter()
                .map(|item| item.id.as_str())
                .collect::<Vec<_>>(),
            ["verify", "build", "draft"]
        );
        assert_eq!(first.items[0].state, ChecklistStatus::Pending);
        assert_eq!(second.items[0].state, ChecklistStatus::Completed);
        assert_eq!(second.items[2].state, ChecklistStatus::Superseded);
        Ok(())
    }

    fn item(id: &str, status: ChecklistStatus) -> ChecklistItem {
        ChecklistItem {
            id: id.into(),
            title: id.into(),
            provider_id: None,
            priority: None,
            provider_ordinal: 0,
            attributed: false,
            status,
        }
    }
}
