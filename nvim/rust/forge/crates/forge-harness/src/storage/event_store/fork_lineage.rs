//! Resolve the completed ancestral exchanges a fork or aside inherits from SQLite entity rows.

use std::collections::HashSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::{
    session::{SessionParent, record::ForkState},
    state_code::StateCode,
};

/// One step in a fork or aside's lineage.
pub(super) struct LineageStep {
    pub(super) parent_id: String,
    pub(super) source_turn_id: Option<i64>,
    inherited_cut: Option<i64>,
    pub(super) created_at_ms: i64,
    pub(super) changes_provider: bool,
    pub(super) state: ForkState,
    pub(super) has_native_head: bool,
}

impl LineageStep {
    /// Report whether this fork carries its parent's inherited lineage forward.
    pub(super) fn inherits_ancestors(&self) -> bool {
        self.source_turn_id.is_some()
            || self.changes_provider
            || matches!(self.state, ForkState::ReadyCopied)
            || self.has_native_head
    }
}

/// Read the direct fork or aside parent step for `session_id`, if any.
pub(super) fn direct_parent(connection: &Connection, session_id: &str) -> Result<Option<LineageStep>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.session_type, child.parent_id, fork.source_turn_id, child.created_at_ms,
                child.provider <> parent.provider, fork.state,
                fork.provider_session_id IS NOT NULL AND fork.provider_checkpoint_id IS NULL,
                CASE WHEN owner.session_id <> parent.id THEN owner.id END
         FROM session AS child
         JOIN fork ON fork.session_id = child.id
         JOIN session AS parent ON parent.id = child.parent_id
         LEFT JOIN turn ON turn.id = fork.source_turn_id
         LEFT JOIN exchange AS owner ON owner.id = turn.exchange_id
         WHERE child.id = ?1",
    )?;
    let step = statement
        .query_row([session_id], |row| {
            let parent = SessionParent::decode(row, 0, 1)?;
            let parent_id = match parent {
                SessionParent::Fork(parent) | SessionParent::Aside(parent) => parent,
                _ => return Ok(None),
            };
            Ok(Some(LineageStep {
                parent_id,
                source_turn_id: row.get(2)?,
                created_at_ms: row.get(3)?,
                changes_provider: row.get(4)?,
                state: row.get::<_, StateCode<ForkState>>(5)?.0,
                has_native_head: row.get(6)?,
                inherited_cut: row.get(7)?,
            }))
        })
        .optional()?;
    Ok(step.flatten())
}

/// A native fork preserves checkpoint IDs. Provider handoffs carry only transcript rows.
pub(super) fn checkpoint_source<'a>(
    connection: &Connection,
    session: &'a str,
    owner: &'a str,
) -> Result<&'a str> {
    let mut current = session.to_owned();
    let mut seen = HashSet::new();
    while current != owner {
        let step = direct_parent(connection, &current)?.context("missing fork ancestor")?;
        ensure!(seen.insert(current), "fork lineage has a cycle");
        if step.changes_provider || !matches!(step.state, ForkState::ReadyCopied) {
            return Ok(owner);
        }
        current = step.parent_id;
    }
    Ok(session)
}

/// List the completed root exchanges `session_id` inherits through its lineage, oldest first.
///
/// Each entry pairs the owning ancestor session ID with its exchange ID. Only visible, closed root
/// exchanges at or before each step's boundary are included; an exchange still open at the
/// boundary (or with later turns after the pinned turn) stays omitted.
pub(super) fn inherited_exchanges(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<(String, i64)>> {
    let mut current = session_id.to_owned();
    let mut seen = HashSet::new();
    let mut segments = Vec::new();
    while let Some(step) = direct_parent(connection, &current)? {
        ensure!(seen.insert(current), "fork lineage has a cycle");
        if !step.inherits_ancestors() {
            break;
        }
        if let Some(cut) = step.inherited_cut {
            segments.push((step.parent_id.clone(), Vec::new(), Some(cut)));
        } else if step.source_turn_id.is_some() || step.changes_provider {
            let ids = completed_prefix(connection, &step)?;
            if !ids.is_empty() {
                segments.push((step.parent_id.clone(), ids, None));
            }
        }
        current = step.parent_id;
    }
    let mut inherited = Vec::new();
    for (owner, ids, cut) in segments.into_iter().rev() {
        if let Some(cut) = cut {
            let index = inherited
                .iter()
                .position(|(_, id)| *id == cut)
                .context("fork checkpoint is outside the inherited transcript")?;
            inherited.truncate(index + 1);
        }
        for id in ids {
            inherited.push((owner.clone(), id));
        }
    }
    Ok(inherited)
}

/// List only the inherited exchange IDs for `session_id`, oldest first.
pub(super) fn inherited_exchange_ids(connection: &Connection, session_id: &str) -> Result<Vec<i64>> {
    Ok(inherited_exchanges(connection, session_id)?
        .into_iter()
        .map(|(_, id)| id)
        .collect())
}

/// List a parent's own visible completed root exchanges up to `step`'s boundary, oldest first.
fn completed_prefix(connection: &Connection, step: &LineageStep) -> Result<Vec<i64>> {
    let mut statement = connection.prepare_cached(
        "WITH boundary AS (
             SELECT owner.id AS exchange_id, owner.opened_at_ms, turn.requested_at_ms, turn.id
             FROM turn JOIN exchange AS owner ON owner.id = turn.exchange_id
             WHERE turn.id = ?3 AND owner.session_id = ?1
         )
         SELECT owner.id FROM exchange AS owner
         LEFT JOIN boundary ON 1
         WHERE owner.session_id = ?1 AND owner.assigning_exchange_id IS NULL
           AND (owner.history_disposition = 0 OR owner.rolled_back_at_ms > ?2)
           AND owner.retracted_at_ms IS NULL
           AND owner.closed_at_ms IS NOT NULL
           AND (
               (?3 IS NULL AND owner.opened_at_ms < ?2 AND owner.closed_at_ms <= ?2)
               OR (owner.opened_at_ms, owner.id) < (boundary.opened_at_ms, boundary.exchange_id)
               OR (owner.id = boundary.exchange_id AND NOT EXISTS (
                   SELECT 1 FROM turn AS later WHERE later.exchange_id = owner.id
                     AND (later.requested_at_ms, later.id) > (boundary.requested_at_ms, boundary.id)
               ))
           )
         ORDER BY owner.opened_at_ms, owner.id",
    )?;
    let ids = statement
        .query_map(
            params![step.parent_id, step.created_at_ms, step.source_turn_id],
            |row| row.get(0),
        )?
        .collect::<rusqlite::Result<_>>()?;
    Ok(ids)
}
