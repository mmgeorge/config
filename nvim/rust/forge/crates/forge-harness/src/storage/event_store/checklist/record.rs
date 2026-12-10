//! Persist the current checklist and its ordered items under the owning exchange.

use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{ChecklistItem, ChecklistSnapshot},
    provider::ChecklistStatus,
};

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

/// Write the resident checklist at a settlement or durable attribution boundary.
pub(in crate::storage::event_store) fn save(
    transaction: &Connection,
    exchange_id: i64,
    snapshot: &ChecklistSnapshot,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "checklist writes require an owner transaction"
    );
    let unique = snapshot
        .current
        .iter()
        .chain(&snapshot.superseded)
        .map(|item| item.id.as_str())
        .collect::<std::collections::HashSet<_>>();
    ensure!(
        unique.len() == snapshot.current.len() + snapshot.superseded.len(),
        "checklist revision repeats an item identity"
    );
    let items = crate::codec::to_string(&(&snapshot.current, &snapshot.superseded))?;
    transaction.execute(
        "INSERT INTO checklist (id, exchange_id, scope_id, name, revision, complete, items_json)
         VALUES (?1, ?1, ?2, ?3, ?4, ?5, ?6)
         ON CONFLICT(id) DO UPDATE SET
           scope_id = excluded.scope_id, name = excluded.name, revision = excluded.revision,
           complete = excluded.complete, items_json = excluded.items_json
         WHERE excluded.revision > checklist.revision OR
           (excluded.revision = checklist.revision AND excluded.items_json <> checklist.items_json)",
        params![
            exchange_id,
            snapshot.scope_id,
            snapshot.name,
            snapshot.revision,
            snapshot.complete,
            items
        ],
    )?;
    Ok(())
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
    let Some((scope_id, name, revision, complete, items)) = connection
        .query_row(
            "SELECT scope_id, name, revision, complete, items_json
             FROM checklist WHERE id = ?1 AND exchange_id = ?1",
            [exchange_id],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    row.get(2)?,
                    row.get(3)?,
                    row.get::<_, String>(4)?,
                ))
            },
        )
        .optional()?
    else {
        return Ok(None);
    };
    let (current, superseded): (Vec<ChecklistItem>, Vec<ChecklistItem>) =
        crate::codec::from_str(&items)?;
    Ok(Some(ChecklistSnapshot {
        scope_id,
        name,
        revision,
        complete,
        current,
        superseded,
    }))
}

/// Resolve a saved checklist by its owning exchange and stable display key.
pub(in crate::storage::event_store) fn read(
    connection: &Connection,
    exchange_id: i64,
    checklist_id: i64,
) -> Result<Option<ChecklistDisplay>> {
    if checklist_id != exchange_id {
        return Ok(None);
    }
    Ok(
        snapshot(connection, exchange_id)?.map(|snapshot| ChecklistDisplay {
            id: checklist_id,
            name: snapshot.heading_name().map(str::to_owned),
            items: snapshot
                .current
                .into_iter()
                .chain(snapshot.superseded)
                .map(|item| ChecklistDisplayItem {
                    id: item.id,
                    title: item.title.trim().to_owned(),
                    state: item.status,
                })
                .collect(),
        }),
    )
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
        connection.execute_batch(include_str!("../schema_v114.sql"))?;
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
        save(&transaction, 1, &previous)?;
        let mut next = previous.clone();
        next.revision += 1;
        next.current.swap(0, 1);
        next.current[1].status = ChecklistStatus::Completed;
        next.current[1].priority = Some("primary".into());
        next.current[1].attributed = true;
        save(&transaction, 1, &next)?;
        save(&transaction, 1, &previous)?;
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
