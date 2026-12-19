//! Resolve the completed ancestral exchanges a fork or aside inherits from SQLite entity rows.

use std::collections::HashSet;

use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

use super::session::SessionParent;
use crate::activity::{DisplayKind, DisplayOrder};

/// One step in a fork or aside's lineage.
pub struct LineageStep {
    pub parent_id: String,
    pub source_turn_id: Option<i64>,
    inherited_cut: Option<(String, i64, i64)>,
    pub created_at_ms: i64,
    pub changes_provider: bool,
}

impl LineageStep {
    /// Report whether this fork carries its parent's inherited lineage forward.
    pub fn inherits_ancestors(&self) -> bool {
        self.source_turn_id.is_some() || self.changes_provider
    }
}

/// Read the direct fork or aside parent step for `session_id`, if any.
pub fn direct_parent(connection: &Connection, session_id: &str) -> Result<Option<LineageStep>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.session_type, child.parent_id, child.source_turn_id, child.created_at_ms,
                child.provider <> parent.provider,
                CASE WHEN owner.session_id <> parent.id
                     AND child.source_turn_id IS NOT parent.source_turn_id THEN owner.id END,
                owner.session_id, owner.opened_at_ms
         FROM session AS child
         JOIN session AS parent ON parent.id = child.parent_id
         LEFT JOIN turn ON turn.id = child.source_turn_id AND turn.agent_id IS NULL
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
            let inherited_cut = row
                .get::<_, Option<i64>>(5)?
                .map(|id| -> rusqlite::Result<_> { Ok((row.get(6)?, row.get(7)?, id)) })
                .transpose()?;
            Ok(Some(LineageStep {
                parent_id,
                source_turn_id: row.get(2)?,
                created_at_ms: row.get(3)?,
                changes_provider: row.get(4)?,
                inherited_cut,
            }))
        })
        .optional()?;
    Ok(step.flatten())
}

/// A native fork preserves checkpoint IDs. Provider handoffs carry only transcript rows.
pub fn checkpoint_source<'a>(
    connection: &Connection,
    session: &'a str,
    owner: &'a str,
) -> Result<&'a str> {
    let mut current = session.to_owned();
    let mut seen = HashSet::new();
    while current != owner {
        let step = direct_parent(connection, &current)?.context("missing fork ancestor")?;
        ensure!(seen.insert(current), "fork lineage has a cycle");
        if step.changes_provider || step.source_turn_id.is_none() {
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
pub fn inherited_exchanges(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<(String, i64)>> {
    let mut inherited = Vec::new();
    for segment in segments(connection, session_id)? {
        let mut rows = completed_prefix(connection, &segment, None, -1)?;
        rows.reverse();
        inherited.extend(
            rows.into_iter()
                .map(|order| (segment.step.parent_id.clone(), order.2)),
        );
    }
    Ok(inherited)
}

/// Read at most `limit` inherited exchange IDs before a timeline cursor.
/// Each ancestor supplies only its bounded suffix and lineage cuts apply before paging.
pub fn inherited_exchange_window(
    connection: &Connection,
    session_id: &str,
    before: Option<DisplayOrder>,
    limit: usize,
) -> Result<Vec<i64>> {
    window_from_segments(
        connection,
        segments(connection, session_id)?,
        before,
        Some(limit),
    )
}

/// The immediate parent and durable pin selected for an uncommitted native fork.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PreparedLineage {
    pub parent_id: String,
    pub source_turn_id: i64,
    pub created_at_ms: i64,
}

impl PreparedLineage {
    /// Read the same bounded projection the child will inherit after its row commits.
    pub fn exchange_window(
        &self,
        connection: &Connection,
        before: Option<DisplayOrder>,
        limit: Option<usize>,
    ) -> Result<Vec<i64>> {
        let mut segments = segments(connection, &self.parent_id)?;
        let inherited_cut = connection.query_row(
            "SELECT CASE WHEN owner.session_id <> parent.id AND turn.id IS NOT parent.source_turn_id THEN owner.id END,
                    owner.session_id, owner.opened_at_ms
             FROM session AS parent JOIN turn ON turn.id = ?2 AND turn.agent_id IS NULL
             JOIN exchange AS owner ON owner.id = turn.exchange_id WHERE parent.id = ?1",
            params![self.parent_id, self.source_turn_id],
            |row| row.get::<_, Option<i64>>(0)?.map(|id| -> rusqlite::Result<_> {
                Ok((row.get(1)?, row.get(2)?, id))
            }).transpose(),
        )?;
        apply_step(
            &mut segments,
            LineageStep {
                parent_id: self.parent_id.clone(),
                source_turn_id: Some(self.source_turn_id),
                created_at_ms: self.created_at_ms,
                changes_provider: false,
                inherited_cut,
            },
        )?;
        window_from_segments(connection, segments, before, limit)
    }
}

fn window_from_segments(
    connection: &Connection,
    segments: Vec<Segment>,
    before: Option<DisplayOrder>,
    limit: Option<usize>,
) -> Result<Vec<i64>> {
    let mut window = Vec::new();
    let sql_limit = limit.map(i64::try_from).transpose()?.unwrap_or(-1);
    for segment in segments {
        window.extend(completed_prefix(connection, &segment, before, sql_limit)?);
        window.sort_unstable();
        if let Some(limit) = limit
            && window.len() > limit
        {
            window.drain(..window.len() - limit);
        }
    }
    Ok(window.into_iter().map(|order| order.2).collect())
}

struct Segment {
    step: LineageStep,
    cut: Option<(i64, i64)>,
}

fn segments(connection: &Connection, session_id: &str) -> Result<Vec<Segment>> {
    let mut current = session_id.to_owned();
    let mut seen = HashSet::new();
    let mut steps = Vec::new();
    while let Some(step) = direct_parent(connection, &current)? {
        ensure!(seen.insert(current), "fork lineage has a cycle");
        if !step.inherits_ancestors() {
            break;
        }
        current = step.parent_id.clone();
        steps.push(step);
    }
    let mut result: Vec<Segment> = Vec::new();
    for step in steps.into_iter().rev() {
        apply_step(&mut result, step)?;
    }
    Ok(result)
}

fn apply_step(result: &mut Vec<Segment>, step: LineageStep) -> Result<()> {
    if let Some((owner, time, id)) = &step.inherited_cut {
        let index = result
            .iter()
            .position(|segment| &segment.step.parent_id == owner)
            .context("fork checkpoint is outside the inherited transcript")?;
        result.truncate(index + 1);
        let bound = (*time, *id);
        let cut = &mut result[index].cut;
        ensure!(
            cut.is_none_or(|cut| bound <= cut),
            "fork checkpoint is outside the inherited transcript"
        );
        *cut = Some(bound);
    } else {
        result.push(Segment { step, cut: None });
    }
    Ok(())
}

/// List only the inherited exchange IDs for `session_id`, oldest first.
pub fn inherited_exchange_ids(connection: &Connection, session_id: &str) -> Result<Vec<i64>> {
    Ok(inherited_exchanges(connection, session_id)?
        .into_iter()
        .map(|(_, id)| id)
        .collect())
}

/// List a parent's own visible completed root exchanges up to `step`'s boundary, oldest first.
fn completed_prefix(
    connection: &Connection,
    segment: &Segment,
    before: Option<DisplayOrder>,
    limit: i64,
) -> Result<Vec<DisplayOrder>> {
    let step = &segment.step;
    let (cut_time, cut_id) = segment
        .cut
        .map_or((None, None), |(time, id)| (Some(time), Some(id)));
    let before_time = before.map(|order| order.0);
    let before_id = before
        .filter(|order| order.1 == DisplayKind::Exchange)
        .map(|order| order.2);
    let mut statement = connection.prepare_cached(
        "WITH boundary AS (
             SELECT owner.id AS exchange_id, owner.opened_at_ms, turn.requested_at_ms, turn.id
             FROM turn JOIN exchange AS owner ON owner.id = turn.exchange_id
             WHERE turn.id = ?3 AND turn.agent_id IS NULL AND owner.session_id = ?1
         )
         SELECT owner.opened_at_ms, owner.id FROM exchange AS owner
         LEFT JOIN boundary ON 1
         WHERE owner.session_id = ?1
           AND (owner.history_disposition = 0 OR owner.rolled_back_at_ms > ?2)
           AND owner.retracted_at_ms IS NULL
           AND owner.closed_at_ms <= ?2
           AND (?4 IS NULL OR (owner.opened_at_ms, owner.id) <= (?4, ?5))
           AND (?6 IS NULL OR (?7 IS NULL AND owner.opened_at_ms <= ?6)
                OR (owner.opened_at_ms, owner.id) < (?6, ?7))
           AND (
               (?3 IS NULL AND owner.opened_at_ms < ?2 AND owner.closed_at_ms <= ?2)
               OR (owner.opened_at_ms, owner.id) < (boundary.opened_at_ms, boundary.exchange_id)
               OR (owner.id = boundary.exchange_id AND NOT EXISTS (
                   SELECT 1 FROM turn AS later WHERE later.exchange_id = owner.id AND later.agent_id IS NULL
                     AND (later.requested_at_ms, later.id) > (boundary.requested_at_ms, boundary.id)
               ))
           )
         ORDER BY owner.opened_at_ms DESC, owner.id DESC LIMIT ?8",
    )?;
    let ids = statement
        .query_map(
            params![
                step.parent_id,
                step.created_at_ms,
                step.source_turn_id,
                cut_time,
                cut_id,
                before_time,
                before_id,
                limit
            ],
            |row| {
                Ok(DisplayOrder(
                    row.get(0)?,
                    DisplayKind::Exchange,
                    row.get(1)?,
                ))
            },
        )?
        .collect::<rusqlite::Result<_>>()?;
    Ok(ids)
}
