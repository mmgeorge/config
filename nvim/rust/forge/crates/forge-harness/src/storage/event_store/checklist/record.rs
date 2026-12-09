//! Persist the current checklist and its ordered items under the owning exchange.

use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{ChecklistItem, ChecklistSnapshot},
    provider::ChecklistStatus,
};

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

/// Commit a prepared checklist revision and its changed items under the stable exchange key.
pub(in crate::storage::event_store) fn write(
    transaction: &Connection,
    exchange_id: i64,
    previous: Option<&ChecklistSnapshot>,
    snapshot: &ChecklistSnapshot,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "checklist writes require an owner transaction"
    );
    let previous_revision = previous.map(|previous| previous.revision);
    ensure!(
        previous_revision.unwrap_or_default().checked_add(1) == Some(snapshot.revision),
        "checklist update does not advance its original revision"
    );
    let next_items = indexed_items(snapshot);
    ensure!(
        next_items.len() == snapshot.current.len() + snapshot.superseded.len(),
        "checklist revision repeats an item identity"
    );

    // Guard the accepted predecessor before writing its item changes.
    let changed = if let Some(previous_revision) = previous_revision {
        transaction.execute(
            "UPDATE checklist SET scope_id = ?2, name = ?3, revision = ?4, complete = ?5
             WHERE id = ?1 AND exchange_id = ?1 AND revision = ?6",
            params![
                exchange_id,
                snapshot.scope_id,
                snapshot.name,
                snapshot.revision,
                snapshot.complete,
                previous_revision
            ],
        )?
    } else {
        transaction.execute(
            "INSERT INTO checklist (id, exchange_id, scope_id, name, revision, complete)
             VALUES (?1, ?1, ?2, ?3, ?4, ?5)
             ON CONFLICT(id) DO NOTHING",
            params![
                exchange_id,
                snapshot.scope_id,
                snapshot.name,
                snapshot.revision,
                snapshot.complete
            ],
        )?
    };
    ensure!(changed == 1, "checklist predecessor changed");

    let previous_items = previous.map(indexed_items).unwrap_or_default();

    // Free moved ordinals before inserting their replacement ordering.
    let mut delete = transaction
        .prepare_cached("DELETE FROM checklist_item WHERE checklist_id = ?1 AND item_id = ?2")?;
    for (id, (ordinal, _, _)) in &previous_items {
        if next_items
            .get(id)
            .is_none_or(|(next, _, _)| next != ordinal)
        {
            delete.execute(params![exchange_id, id])?;
        }
    }
    let mut upsert = transaction.prepare_cached(
        "INSERT INTO checklist_item
            (checklist_id, item_id, ordinal, title, state, provider_id, priority,
             provider_ordinal, attributed, superseded)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)
         ON CONFLICT(checklist_id, item_id) DO UPDATE SET
            title = excluded.title, state = excluded.state, provider_id = excluded.provider_id,
            priority = excluded.priority, provider_ordinal = excluded.provider_ordinal,
            attributed = excluded.attributed, superseded = excluded.superseded",
    )?;
    for (id, next) in next_items {
        if previous_items.get(id) == Some(&next) {
            continue;
        }
        let (ordinal, item, superseded) = next;
        upsert.execute(params![
            exchange_id,
            id,
            i64::try_from(ordinal)?,
            item.title,
            StateCode(item.status),
            item.provider_id,
            item.priority,
            i64::try_from(item.provider_ordinal)?,
            item.attributed,
            superseded
        ])?;
    }
    Ok(())
}

fn indexed_items(
    snapshot: &ChecklistSnapshot,
) -> std::collections::HashMap<&str, (usize, &ChecklistItem, bool)> {
    snapshot
        .current
        .iter()
        .map(|item| (item, false))
        .chain(snapshot.superseded.iter().map(|item| (item, true)))
        .enumerate()
        .map(|(ordinal, (item, superseded))| (item.id.as_str(), (ordinal, item, superseded)))
        .collect()
}

/// Get the stable checklist key when the exchange has a saved revision.
pub(in crate::storage::event_store) fn latest_id(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Option<i64>> {
    Ok(connection
        .query_row(
            "SELECT id FROM checklist WHERE exchange_id = ?1 AND id = ?1",
            [exchange_id],
            |row| row.get(0),
        )
        .optional()?)
}

/// Read the current revision and its reconciliation metadata for a cold owner.
pub(super) fn snapshot(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Option<ChecklistSnapshot>> {
    let Some(mut snapshot) = connection.query_row(
        "SELECT scope_id, name, revision, complete FROM checklist WHERE id = ?1 AND exchange_id = ?1",
        [exchange_id],
        |row| Ok(ChecklistSnapshot {
            scope_id: row.get(0)?,
            name: row.get(1)?,
            revision: row.get(2)?,
            complete: row.get(3)?,
            current: Vec::new(),
            superseded: Vec::new(),
        }),
    ).optional()? else {
        return Ok(None);
    };
    let mut statement = connection.prepare_cached(
        "SELECT item_id, provider_id, title, priority, provider_ordinal, attributed, state, superseded
         FROM checklist_item WHERE checklist_id = ?1 ORDER BY ordinal",
    )?;
    let items = statement.query_map([exchange_id], |row| {
        let StateCode(status) = row.get(6)?;
        Ok((
            ChecklistItem {
                id: row.get(0)?,
                provider_id: row.get(1)?,
                title: row.get(2)?,
                priority: row.get(3)?,
                provider_ordinal: usize::try_from(row.get::<_, i64>(4)?).map_err(|error| {
                    rusqlite::Error::FromSqlConversionFailure(
                        4,
                        rusqlite::types::Type::Integer,
                        Box::new(error),
                    )
                })?,
                attributed: row.get(5)?,
                status,
            },
            row.get::<_, bool>(7)?,
        ))
    })?;
    for item in items {
        let (item, superseded) = item?;
        if superseded {
            snapshot.superseded.push(item);
        } else {
            snapshot.current.push(item);
        }
    }
    Ok(Some(snapshot))
}

/// Resolve a saved checklist by its owning exchange and stable display key.
pub(in crate::storage::event_store) fn read(
    connection: &Connection,
    exchange_id: i64,
    checklist_id: i64,
) -> Result<Option<ChecklistDisplay>> {
    let Some(name) = connection
        .query_row(
            "SELECT name FROM checklist WHERE exchange_id = ?1 AND id = ?2",
            params![exchange_id, checklist_id],
            |row| row.get::<_, Option<String>>(0),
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
                title: row.get::<_, String>(1)?.trim().to_owned(),
                state,
            })
        })?
        .collect::<rusqlite::Result<_>>()?;
    Ok(Some(ChecklistDisplay {
        id: checklist_id,
        name: name
            .map(|name| name.trim().to_owned())
            .filter(|name| !name.is_empty()),
        items,
    }))
}

#[cfg(test)]
mod tests {
    use anyhow::Context;

    use super::*;
    use crate::exchange::ChecklistItem;

    #[test]
    fn prepared_checklists_preserve_order_and_ownership_without_selects() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        #[expect(clippy::disallowed_methods, reason = "load a disposable entity schema")]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v110.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 0, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0), (2, 'source', 1, 1, 0);",
        )?;
        connection.authorizer(Some(|context: AuthContext<'_>| {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
        let previous = ChecklistSnapshot {
            scope_id: "main".into(),
            name: Some(" Release ".into()),
            revision: 1,
            complete: false,
            current: vec![
                item("verify", ChecklistStatus::Pending),
                item("build", ChecklistStatus::InProgress),
            ],
            superseded: vec![item("draft", ChecklistStatus::Superseded)],
        };
        let transaction = connection.transaction()?;
        write(&transaction, 1, None, &previous)?;
        let mut next = previous.clone();
        next.revision += 1;
        next.current.swap(0, 1);
        next.current[1].status = ChecklistStatus::Completed;
        next.current[1].priority = Some("primary".into());
        next.current[1].attributed = true;
        write(&transaction, 1, Some(&previous), &next)?;
        assert!(write(&transaction, 1, Some(&previous), &next).is_err());
        transaction.commit()?;

        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        assert!(read(&connection, 2, 1)?.is_none());
        assert_eq!(latest_id(&connection, 1)?, Some(1));
        assert_eq!(snapshot(&connection, 1)?, Some(next));
        let saved = read(&connection, 1, 1)?.context("saved Checklist")?;
        assert_eq!(saved.name.as_deref(), Some("Release"));
        assert_eq!(
            saved
                .items
                .iter()
                .map(|item| item.id.as_str())
                .collect::<Vec<_>>(),
            ["build", "verify", "draft"],
        );
        assert_eq!(saved.items[1].state, ChecklistStatus::Completed);
        assert_eq!(saved.items[2].state, ChecklistStatus::Superseded);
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
