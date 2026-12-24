//! Store execution workflow evidence under the plan that owns the run.

use crate::Result;
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

use forge_plan::{
    ExecutionRevision, PlanExecutionLifecycleRecord, PlanExecutionRecord, PlanExecutionState,
    SemanticProgress,
    implementation_report::ImplementationReportRef,
};

#[derive(Deserialize, Serialize)]
struct ExecutionPayload {
    original_revision: u32,
    revision: u32,
    generation: u64,
    manual_verification: Vec<String>,
    implementation_report: Option<ImplementationReportRef>,
    planning_provider_session_id: Option<String>,
    execution_provider_session_id: Option<String>,
    lifecycle: Vec<PlanExecutionLifecycleRecord>,
    findings: Vec<String>,
    progress: SemanticProgress,
    revision_history: Vec<ExecutionRevision>,
    approval_comments: Vec<String>,
    pending_revision_reason: Option<String>,
    resume_after_review: bool,
    #[serde(rename = "observed_source")]
    scanned_sources: BTreeMap<String, String>,
    #[serde(rename = "observed_document_version")]
    scanned_draft_version: u64,
}

/// Persist one execution with the plan ownership validated by its prepared writer.
fn write(connection: &Connection, record: &PlanExecutionRecord) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "plan execution write requires a transaction"
    );
    let payload = ExecutionPayload {
        original_revision: record.original_revision,
        revision: record.revision,
        generation: record.generation,
        manual_verification: record.manual_verification.clone(),
        implementation_report: record.implementation_report.clone(),
        planning_provider_session_id: record.planning_provider_session_id.clone(),
        execution_provider_session_id: record.execution_provider_session_id.clone(),
        lifecycle: record.lifecycle.clone(),
        findings: record.findings.clone(),
        progress: record.progress.clone(),
        revision_history: record.revision_history.clone(),
        approval_comments: record.approval_comments.clone(),
        pending_revision_reason: record.pending_revision_reason.clone(),
        resume_after_review: record.resume_after_review,
        scanned_sources: record.scanned_sources.clone(),
        scanned_draft_version: record.scanned_draft_version,
    };
    let changed = connection.execute(
        "INSERT INTO plan_execution (
             id, plan_id, state, created_at_ms, completed_at_ms, baseline_checkpoint_id,
             observed_checkpoint_id, record_json
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)
         ON CONFLICT(id) DO UPDATE SET state = excluded.state,
             completed_at_ms = excluded.completed_at_ms,
             baseline_checkpoint_id = excluded.baseline_checkpoint_id,
             observed_checkpoint_id = excluded.observed_checkpoint_id,
             record_json = excluded.record_json
         WHERE plan_execution.plan_id = excluded.plan_id
           AND plan_execution.created_at_ms = excluded.created_at_ms",
        params![
            record.id,
            record.plan_id,
            state_name(record.state),
            record.created_at_ms,
            record.completed_at_ms,
            record.baseline_checkpoint,
            record.workspace_checkpoint,
            forge_protocol::codec::to_string(&payload)?,
        ],
    )?;
    ensure!(
        changed == 1,
        "execution cannot change its owning plan or creation time"
    );
    Ok(())
}

/// Read execution evidence by its stable run ID.
pub fn get(connection: &Connection, id: &str) -> Result<Option<PlanExecutionRecord>> {
    let record = connection
        .query_row(
            "SELECT execution.*, plan.session_id FROM plan_execution AS execution
         JOIN plan ON plan.id = execution.plan_id WHERE execution.id = ?1",
            [id],
            decode,
        )
        .optional()?;
    Ok(record)
}

/// Read the session's executions in creation order.
pub fn list(connection: &Connection, session: &str) -> Result<Vec<PlanExecutionRecord>> {
    let mut query = connection.prepare_cached(
        "SELECT execution.*, plan.session_id FROM plan
         JOIN plan_execution AS execution ON execution.plan_id = plan.id
         WHERE plan.session_id = ?1 ORDER BY execution.created_at_ms, execution.id",
    )?;
    Ok(query
        .query_map([session], decode)?
        .collect::<rusqlite::Result<_>>()?)
}

fn decode(row: &Row<'_>) -> rusqlite::Result<PlanExecutionRecord> {
    use rusqlite::{Error, types::Type};
    let payload_column = row.as_ref().column_index("record_json")?;
    let state_column = row.as_ref().column_index("state")?;
    let json: String = row.get(payload_column)?;
    let payload: ExecutionPayload = serde_json::from_str(&json).map_err(|error| {
        Error::FromSqlConversionFailure(payload_column, Type::Text, Box::new(error))
    })?;
    let state: String = row.get(state_column)?;
    let state = match state.as_str() {
        "active" => PlanExecutionState::Active,
        "complete" => PlanExecutionState::Complete,
        "paused" => PlanExecutionState::Paused,
        "stalled" => PlanExecutionState::Stalled,
        "blocked" => PlanExecutionState::Blocked,
        "cancelled" => PlanExecutionState::Cancelled,
        _ => {
            return Err(Error::FromSqlConversionFailure(
                state_column,
                Type::Text,
                Box::new(std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    format!("unknown plan execution state {state}"),
                )),
            ));
        }
    };
    Ok(PlanExecutionRecord {
        id: row.get("id")?,
        session_id: row.get("session_id")?,
        plan_id: row.get("plan_id")?,
        state,
        created_at_ms: row.get("created_at_ms")?,
        completed_at_ms: row.get("completed_at_ms")?,
        baseline_checkpoint: row.get("baseline_checkpoint_id")?,
        workspace_checkpoint: row.get("observed_checkpoint_id")?,
        original_revision: payload.original_revision,
        revision: payload.revision,
        generation: payload.generation,
        manual_verification: payload.manual_verification,
        implementation_report: payload.implementation_report,
        planning_provider_session_id: payload.planning_provider_session_id,
        execution_provider_session_id: payload.execution_provider_session_id,
        lifecycle: payload.lifecycle,
        findings: payload.findings,
        progress: payload.progress,
        revision_history: payload.revision_history,
        approval_comments: payload.approval_comments,
        pending_revision_reason: payload.pending_revision_reason,
        resume_after_review: payload.resume_after_review,
        scanned_sources: payload.scanned_sources,
        scanned_draft_version: payload.scanned_draft_version,
    })
}

fn state_name(state: PlanExecutionState) -> &'static str {
    match state {
        PlanExecutionState::Active => "active",
        PlanExecutionState::Complete => "complete",
        PlanExecutionState::Paused => "paused",
        PlanExecutionState::Stalled => "stalled",
        PlanExecutionState::Blocked => "blocked",
        PlanExecutionState::Cancelled => "cancelled",
    }
}
/// Save an execution and the newly appended notices using the prepared predecessor.
pub fn commit(
    connection: &Connection,
    record: &PlanExecutionRecord,
    previous: Option<&PlanExecutionRecord>,
) -> Result<()> {
    use crate::notice::{self, NoticeKind, NoticeLocation, NoticeRowWrite, StatusNotice};
    use forge_plan::PlanExecutionLifecycleEvent;

    if let Some(previous) = previous {
        ensure!(
            previous.id == record.id
                && previous.plan_id == record.plan_id
                && previous.session_id == record.session_id,
            "execution cannot change its owning plan or session"
        );
    }
    write(connection, record)?;

    // Publish only lifecycle entries added after the prepared predecessor.
    let previous_sequence = previous
        .and_then(|previous| previous.lifecycle.last())
        .map_or(0, |event| event.sequence);
    let first_new = record
        .lifecycle
        .partition_point(|event| event.sequence <= previous_sequence);
    for event in &record.lifecycle[first_new..] {
        let exchange = event
            .anchor
            .as_ref()
            .map(|anchor| anchor.exchange_id.as_str())
            .or(event.after_exchange_id.as_deref());
        let location = match exchange {
            Some(exchange_id) => NoticeLocation::Exchange {
                session_id: &record.session_id,
                exchange_id: crate::identity::row_id(exchange_id)?,
                turn_id: None,
            },
            None => NoticeLocation::Session(&record.session_id),
        };
        let status = match event.event {
            PlanExecutionLifecycleEvent::Completed { .. } => StatusNotice::TaskCompleted,
            PlanExecutionLifecycleEvent::Failed { .. }
            | PlanExecutionLifecycleEvent::Review { .. } => StatusNotice::TaskAdvancement,
        };
        let item_id = format!("execution:{}:{}", record.id, event.sequence);
        notice::insert_row(
            connection,
            NoticeRowWrite {
                location,
                item_id: Some(&item_id),
                detail_json: None,
                display_at_ms: event.occurred_at_ms,
                heading: &event.event.heading(),
                body: None,
                kind: NoticeKind::Status(status),
            },
        )?;
    }
    Ok(())
}
