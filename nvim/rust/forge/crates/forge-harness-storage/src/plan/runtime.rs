//! Read and write retained plan data within the calling history transaction.
use super::PlanRow;
use crate::{notice::PlanNotice, state_code::StateCode};
use anyhow::{Context, Result, ensure};
use forge_exchange::timeline::TimelineOwner;
use forge_plan::{ExchangeAnchor, PlanDeviation, PlanLifecycleRecord};
use forge_protocol::codec;
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

pub struct PlanEvidence<'record, Record> {
    pub kind: &'static str,
    pub id: &'record str,
    pub plan_id: &'record str,
    pub execution_id: &'record str,
    pub record: &'record Record,
}

pub const DEVIATION: &str = "plan_deviation";
pub const AUDIT: &str = "plan_audit";
pub const RESOLUTION: &str = "plan_resolution";

impl<'record> From<&'record PlanDeviation> for PlanEvidence<'record, PlanDeviation> {
    fn from(record: &'record PlanDeviation) -> Self {
        Self {
            kind: DEVIATION,
            id: &record.id,
            plan_id: &record.plan_id,
            execution_id: &record.execution_id,
            record,
        }
    }
}

/// Read the task slot without losing the exact stored predecessor used by the task fence.
pub fn task_payload(connection: &Connection, id: &str) -> Result<Option<String>> {
    crate::session::task_payload(connection, id)
        .optional()?
        .context("task session is unavailable")
}
/// Atomically replace the active slot only when its captured predecessor is still current.
pub fn commit_task(
    connection: &Connection,
    session_id: &str,
    payload: Option<&str>,
    previous_payload: Option<&str>,
    now_ms: i64,
) -> Result<usize> {
    let updated = connection.execute(
        "UPDATE session SET task = ?2, updated_at_ms = max(updated_at_ms, ?4)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL AND task IS ?3",
        params![session_id, payload, previous_payload, now_ms,],
    )?;
    Ok(updated)
}

/// Read the latest visible exchange without hydrating it.
pub fn latest_exchange(connection: &Connection, session_id: &str) -> Result<Option<String>> {
    let latest: Option<String> = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1
                   AND retracted_at_ms IS NULL AND history_disposition = 0
                 ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
            [session_id],
            |row| crate::identity::read_id(row, 0),
        )
        .optional()?;
    Ok(latest)
}

pub fn save_runtime(
    connection: &Connection,
    id: &str,
    session_id: &str,
    runtime: &impl Serialize,
) -> Result<()> {
    connection.execute(
        "UPDATE plan SET runtime_json = ?3 WHERE id = ?1 AND session_id = ?2",
        params![id, session_id, codec::to_string(runtime)?],
    )?;
    Ok(())
}

pub fn delete(connection: &Connection, id: &str) -> Result<()> {
    connection.execute("DELETE FROM plan WHERE id = ?1", [id])?;
    Ok(())
}

pub fn submission_owner(
    connection: &Connection,
    session_id: &str,
    id: &str,
    revision: u32,
) -> Result<Option<TimelineOwner>> {
    let row: Option<(i64, Option<String>)> = connection
        .query_row(
            "SELECT notice.exchange_id, json_extract(notice.detail_json, '$.anchor')
             FROM notice JOIN exchange ON exchange.id = notice.exchange_id
             WHERE notice.session_id = ?1 AND notice.plan_id = ?2 AND notice.plan_revision = ?3
               AND notice.kind = 10 AND notice.turn_id IS NOT NULL
               AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
             ORDER BY notice.display_at_ms DESC, notice.id DESC LIMIT 1",
            params![session_id, id, revision],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(exchange_id, anchor)| {
        let anchor: Option<ExchangeAnchor> = anchor.as_deref().map(codec::from_str).transpose()?;
        Ok(TimelineOwner::Exchange {
            session_id: session_id.to_owned(),
            exchange_id: exchange_id.to_string(),
            node_count: anchor.map_or(0, |anchor| anchor.node_count),
        })
    })
    .transpose()
}
pub fn lifecycle(connection: &Connection, session_id: &str) -> Result<Vec<PlanLifecycleRecord>> {
    let mut statement = connection.prepare_cached(
        "SELECT coalesce(projected_detail_json, detail_json) FROM notice
             WHERE session_id = ?1 AND plan_id IS NOT NULL AND detail_json IS NOT NULL
               AND kind IN (10, 11, 12, 13, 14, 18, 19, 20)
             ORDER BY id",
    )?;
    statement
        .query_map([session_id], |row| row.get::<_, String>(0))?
        .map(|row| Ok(codec::from_str(&row?)?))
        .collect()
}
pub fn latest_input(
    connection: &Connection,
    session_id: &str,
    id: &str,
    revision: u32,
    kind: PlanNotice,
    user_revision: Option<u32>,
) -> Result<Option<std::sync::Arc<PlanLifecycleRecord>>> {
    let detail: Option<String> = connection
        .query_row(
            "SELECT detail_json FROM notice
                 WHERE session_id = ?1 AND plan_id = ?2 AND plan_revision = ?3 AND kind = ?4
                   AND detail_json IS NOT NULL
                   AND (?5 IS NULL OR json_extract(detail_json, '$.user_revision') = ?5)
                 ORDER BY id DESC LIMIT 1",
            params![session_id, id, revision, StateCode(kind), user_revision],
            |row| row.get(0),
        )
        .optional()?;
    Ok(detail
        .as_deref()
        .map(|detail| codec::from_str(detail).map(std::sync::Arc::new))
        .transpose()?)
}
pub fn anchor_revision(
    transaction: &Connection,
    session_id: &str,
    exchange_id: &str,
    decision: &str,
    anchor: &ExchangeAnchor,
) -> Result<()> {
    let written = transaction.execute(
        "UPDATE notice SET exchange_id = ?3,
                 projected_detail_json = json_set(detail_json, '$.anchor', json(?4))
             WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL AND kind = 11",
        params![session_id, decision, exchange_id, codec::to_string(anchor)?],
    )?;
    ensure!(
        written == 1,
        "revision request no longer awaits an exchange"
    );
    Ok(())
}
pub fn unanchored_revision(
    connection: &Connection,
    session_id: &str,
    id: &str,
    user_revision: u32,
) -> Result<Option<String>> {
    Ok(connection
        .query_row(
            "SELECT item_id FROM notice
             WHERE session_id = ?1 AND plan_id = ?2 AND kind = 11 AND exchange_id IS NULL
               AND json_extract(detail_json, '$.user_revision') = ?3
             ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            params![session_id, id, user_revision],
            |row| row.get(0),
        )
        .optional()?)
}
pub fn terminal_owner(
    connection: &Connection,
    session_id: &str,
    request_id: &str,
) -> Result<Option<TimelineOwner>> {
    let item_id = format!("{session_id}:terminal:{request_id}");
    let exchange_id: Option<Option<i64>> = connection
        .query_row(
            "SELECT exchange_id FROM notice WHERE session_id = ?1 AND item_id = ?2 AND kind = 1",
            params![session_id, item_id],
            |row| row.get(0),
        )
        .optional()?;
    Ok(exchange_id.map(|exchange_id| match exchange_id {
        Some(exchange_id) => TimelineOwner::Exchange {
            session_id: session_id.to_owned(),
            exchange_id: exchange_id.to_string(),
            node_count: 0,
        },
        None => TimelineOwner::session(session_id),
    }))
}
pub fn evidence_list<Record: serde::de::DeserializeOwned>(
    connection: &Connection,
    session: &str,
    kind: &str,
) -> Result<Vec<Record>> {
    let mut statement = connection.prepare_cached(
        "SELECT evidence.value FROM plan
             JOIN plan_execution AS run ON run.plan_id = plan.id
             JOIN json_each(run.evidence_json) AS evidence
             WHERE plan.session_id = ?1 AND evidence.key GLOB (?2 || ':*')
             ORDER BY coalesce(json_extract(evidence.value, '$.created_at_ms'),
                               json_extract(evidence.value, '$.resolved_at_ms')),
                      run.created_at_ms, evidence.id, run.id",
    )?;
    statement
        .query_map(params![session, kind], |row| row.get::<_, String>(0))?
        .map(|row| Ok(codec::from_str(&row?)?))
        .collect()
}
pub fn write_evidence(
    connection: &Connection,
    evidence: PlanEvidence<'_, impl Serialize>,
) -> Result<()> {
    let key = format!("{}:{}", evidence.kind, evidence.id);
    // Store complete serialized records as values so patching preserves explicit null fields.
    let patch = serde_json::json!({ (key): codec::to_string(evidence.record)? });
    let changed = connection.execute(
        "UPDATE plan_execution SET evidence_json = json_patch(evidence_json, ?3)
         WHERE id = ?1 AND plan_id = ?2",
        params![evidence.execution_id, evidence.plan_id, patch.to_string()],
    )?;
    ensure!(changed == 1, "plan evidence has no owned execution");
    Ok(())
}

pub fn plan_runtime<Runtime: serde::de::DeserializeOwned>(
    connection: &Connection,
    row: &PlanRow,
) -> Result<Runtime> {
    let details: String = connection.query_row(
        "SELECT runtime_json FROM plan WHERE id = ?1 AND session_id = ?2",
        params![row.id, row.session_id],
        |row| row.get(0),
    )?;
    codec::from_str(&details).context("decode committed plan review state")
}
