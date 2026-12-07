use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};

use crate::exchange::{ArtifactChange, PlanSubmissionNodes};
use crate::plan::{
    PlanDocument, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanFileStore,
    PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanState,
    execution::PlanExecutionLifecycleRecord, review_source::PlanReviewSource,
};
use crate::storage::{PlanAmendmentHistory, PlanSubmissionHistory};

mod runtime;
pub(super) use runtime::task_notice_detail;

/// Holds plan selection metadata independently of its editable and frozen files.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct PlanRow {
    /// Stable identity across task attachments.
    pub(super) id: String,
    /// Owner used to locate the retained plan files.
    pub(super) session_id: String,
    /// Title available to selectors without opening any files.
    pub(super) title: String,
    /// Current review lifecycle.
    pub(super) state: PlanState,
    /// Version of the editable draft.
    pub(super) draft_revision: u64,
    /// Latest committed frozen revision.
    pub(super) submitted_revision: Option<u32>,
    /// Revision authorized for execution, including during amendment review.
    pub(super) accepted_revision: Option<u32>,
}

impl From<&PlanRecord> for PlanRow {
    fn from(record: &PlanRecord) -> Self {
        Self {
            id: record.id.clone(),
            session_id: record.session_id.clone(),
            title: record.title.clone(),
            state: record.state,
            draft_revision: record.document_version,
            submitted_revision: record.submitted_version.map(|_| record.model_revision),
            accepted_revision: record.accepted_revision,
        }
    }
}

#[derive(Deserialize, Serialize)]
struct FrozenRevision {
    revision: u32,
    document_version: u64,
}

#[derive(Deserialize, Serialize)]
pub(super) struct AmendmentEvent {
    pub(super) execution_id: String,
    pub(super) lifecycle: PlanExecutionLifecycleRecord,
}

/// Get plan metadata by its stable identity without touching its files.
pub(super) fn get(connection: &Connection, id: &str) -> Result<Option<PlanRow>> {
    let mut statement = connection.prepare(
        "SELECT id, session_id, title, state, draft_revision, submitted_revision, accepted_revision
         FROM plan WHERE id = ?1",
    )?;
    let mut rows = statement.query([id])?;
    rows.next()?.map(decode).transpose()
}

/// List a session's plans in stable ID order using the session index.
pub(super) fn list(connection: &Connection, session_id: &str) -> Result<Vec<PlanRow>> {
    let mut statement = connection.prepare(
        "SELECT id, session_id, title, state, draft_revision, submitted_revision, accepted_revision
         FROM plan WHERE session_id = ?1 ORDER BY id",
    )?;
    let mut rows = statement.query([session_id])?;
    let mut plans = Vec::new();
    while let Some(row) = rows.next()? {
        plans.push(decode(row)?);
    }
    Ok(plans)
}

/// Prepare a reviewed revision through the existing immutable file journal.
///
/// The caller must serialize plan updates, commit through `write`, then
/// reconcile the journal using whichever plan record actually committed.
pub(super) fn freeze_reviewed(
    connection: &Connection,
    files: &PlanFileStore,
    prior: &PlanRecord,
    target: &PlanRecord,
    reviewed: &PlanReviewSource,
) -> Result<()> {
    let before = PlanRow::from(prior);
    let after = PlanRow::from(target);
    ensure!(
        get(connection, &prior.id)?.as_ref() == Some(&before),
        "plan changed before freezing a revision"
    );
    ensure!(
        after.id == before.id && after.session_id == before.session_id,
        "plan ownership changed before freezing a revision"
    );
    ensure!(
        after.submitted_revision > before.submitted_revision
            && target.submitted_version == Some(reviewed.document.version)
            && target.document_version == reviewed.document.version,
        "freeze requires a new submitted revision for the reviewed document"
    );
    if let Some(revision) = before.submitted_revision {
        ensure!(
            frozen_version(connection, &before, revision)? == prior.submitted_version,
            "plan changed before freezing a revision"
        );
    }
    files.submit_reviewed_revision_guarded(prior, target.model_revision, reviewed)?;
    files.seal_plan_artifacts(target)
}

/// Apply a plan transition and its typed events in the caller's write transaction.
///
/// The caller applies the existing lifecycle state machine first and supplies
/// the observed row to reject stale writes. The caller commits task and
/// delivery updates with this change and rolls back on error.
pub(super) fn write(
    connection: &Connection,
    files: &PlanFileStore,
    expected: Option<&PlanRow>,
    target: &PlanRecord,
    lifecycle: &[PlanLifecycleRecord],
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "plan update requires a write transaction"
    );
    let row = PlanRow::from(target);
    ensure!(
        get(connection, &row.id)?.as_ref() == expected,
        "plan {} changed before its update",
        row.id
    );
    validate_transition(expected, &row, lifecycle)?;
    let previous_submission = expected.and_then(|plan| plan.submitted_revision);
    if let (Some(revision), Some(document_version)) =
        (row.submitted_revision, target.submitted_version)
    {
        if previous_submission == Some(revision) {
            ensure!(
                frozen_version(connection, &row, revision)? == Some(document_version),
                "plan {} revision {revision} already identifies another document version",
                row.id
            );
            if row.accepted_revision != expected.and_then(|plan| plan.accepted_revision) {
                read_document(files, &row, revision, document_version)?;
            }
        } else {
            read_document(files, &row, revision, document_version)?;
            append_event(
                connection,
                &row,
                None,
                "plan_revision_frozen",
                target.updated_at_ms,
                &FrozenRevision {
                    revision,
                    document_version,
                },
            )?;
        }
    }
    let state: String = serde_json::from_value(serde_json::to_value(row.state)?)?;
    connection.execute(
        "INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision, accepted_revision)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
         ON CONFLICT(id) DO UPDATE SET title = excluded.title, state = excluded.state,
             draft_revision = excluded.draft_revision, submitted_revision = excluded.submitted_revision,
             accepted_revision = excluded.accepted_revision",
        params![
            row.id, row.session_id, row.title, state, i64::try_from(row.draft_revision)?,
            row.submitted_revision, row.accepted_revision,
        ],
    )?;
    for event in lifecycle {
        append_lifecycle(connection, &row, event)?;
    }
    Ok(())
}

fn append_lifecycle(
    connection: &Connection,
    row: &PlanRow,
    event: &PlanLifecycleRecord,
) -> Result<()> {
    append_lifecycle_with_source(connection, row, event, None)
}

fn append_lifecycle_with_source(
    connection: &Connection,
    row: &PlanRow,
    event: &PlanLifecycleRecord,
    source: Option<(&str, &str)>,
) -> Result<()> {
    use rusqlite::OptionalExtension;
    ensure!(
        event.plan_id == row.id && event.session_id == row.session_id,
        "plan lifecycle event does not belong to its plan"
    );
    let previous: Option<(String, Option<String>, Option<String>)> = connection.query_row(
        "SELECT details, turn_id, stream_id FROM session_event WHERE session_id = ?1 AND item_id = ?2
         AND kind = 'plan_lifecycle' AND json_extract(details, '$.id') = ?3
         ORDER BY event_id DESC LIMIT 1",
        params![row.session_id, row.id, event.id],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    ).optional()?;
    let details = serde_json::to_string(event)?;
    let (turn_id, stream_id) = source.unzip();
    if let Some((previous, previous_turn, previous_stream)) = previous {
        ensure!(
            previous == details
                && (source.is_none()
                    || (previous_turn.as_deref() == turn_id
                        && previous_stream.as_deref() == stream_id)),
            "plan lifecycle event disagrees with its committed identity"
        );
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, 'plan_lifecycle', ?5, ?6, ?7)",
        params![
            row.session_id, event.anchor.as_ref().map(|anchor| anchor.exchange_id.as_str()),
            turn_id, row.id, event.created_at_ms, details, stream_id,
        ],
    )?;
    Ok(())
}

fn append_submission(
    connection: &Connection,
    row: &PlanRow,
    submission: &PlanSubmissionHistory<'_>,
) -> Result<()> {
    let event = submission.lifecycle;
    ensure!(
        matches!(
            event.kind,
            PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated
        ) && row.submitted_revision == Some(event.model_revision),
        "plan submission history does not describe the committed revision"
    );
    let anchor = event
        .anchor
        .as_ref()
        .context("plan submission has no exchange anchor")?;
    let owner = super::turn::TurnOwner {
        session_id: &row.session_id,
        exchange_id: &anchor.exchange_id,
        turn_id: submission.turn_id,
    };
    let stream_id = format!("plan-submission:{}", event.id);
    append_plan_source(connection, owner, &stream_id, submission.nodes)?;
    append_lifecycle_with_source(
        connection,
        row,
        event,
        Some((submission.turn_id, &stream_id)),
    )
}

fn append_amendment(
    connection: &Connection,
    row: &PlanRow,
    execution: &PlanExecutionRecord,
    amendment: &PlanAmendmentHistory<'_>,
) -> Result<()> {
    use rusqlite::OptionalExtension;
    ensure!(
        row.session_id == execution.session_id && execution.id == amendment.execution_id,
        "plan amendment has a different execution owner"
    );
    let PlanExecutionLifecycleEvent::Review { revision, .. } = &amendment.lifecycle.event else {
        anyhow::bail!("plan amendment has no review event");
    };
    ensure!(
        row.submitted_revision == Some(*revision)
            && amendment.artifact.revision_request
            && amendment
                .artifact
                .declaration
                .as_ref()
                .is_some_and(|declaration| declaration.plan_id == row.id
                    && declaration.revision == *revision),
        "plan amendment history does not describe the committed revision"
    );
    let anchor = amendment
        .lifecycle
        .anchor
        .as_ref()
        .context("plan amendment has no exchange anchor")?;
    let owner = super::turn::TurnOwner {
        session_id: &row.session_id,
        exchange_id: &anchor.exchange_id,
        turn_id: amendment.turn_id,
    };
    let stream_id = format!("plan-amendment:{}", amendment.artifact.id);
    append_plan_source(connection, owner, &stream_id, amendment.artifact)?;
    let details = serde_json::to_string(&AmendmentEvent {
        execution_id: execution.id.clone(),
        lifecycle: amendment.lifecycle.clone(),
    })?;
    let previous: Option<(String, String)> = connection
        .query_row(
            "SELECT turn_id, details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND item_id = ?3
           AND kind = 'plan_amendment_submitted' AND stream_id = ?4",
            params![row.session_id, anchor.exchange_id, row.id, stream_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    if let Some((turn, previous)) = previous {
        ensure!(
            turn == amendment.turn_id && previous == details,
            "plan amendment disagrees with its committed identity"
        );
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, 'plan_amendment_submitted', ?5, ?6, ?7)",
        params![row.session_id, anchor.exchange_id, amendment.turn_id, row.id,
            amendment.lifecycle.occurred_at_ms, details, stream_id],
    )?;
    Ok(())
}

fn append_plan_source(
    connection: &Connection,
    owner: super::turn::TurnOwner<'_>,
    stream_id: &str,
    content: &impl Serialize,
) -> Result<()> {
    ensure!(
        owner.native_started_at(connection)?.is_some(),
        "plan submission has no started turn"
    );
    let source = serde_json::to_string(content)?;
    super::content::append(connection, stream_id, 0, &source)?;
    Ok(())
}

/// Load the exact source nodes linked to a visible submitted Plan lifecycle.
pub(super) fn read_submission_nodes(
    connection: &Connection,
    stream_id: &str,
) -> Result<PlanSubmissionNodes> {
    read_plan_source(connection, stream_id)
}

/// Load the artifact linked to the visible implementation review.
pub(super) fn read_amendment_artifact(
    connection: &Connection,
    stream_id: &str,
) -> Result<ArtifactChange> {
    read_plan_source(connection, stream_id)
}

fn read_plan_source<T: serde::de::DeserializeOwned>(
    connection: &Connection,
    stream_id: &str,
) -> Result<T> {
    let body = super::content::read_bytes(connection, stream_id, 0, usize::MAX)?;
    Ok(serde_json::from_slice(&body.content)?)
}

/// Load a specific committed frozen revision. Missing or mismatching recorded files fail.
///
/// A path published before a rolled-back database write grants no authority.
pub(super) fn read_frozen(
    connection: &Connection,
    files: &PlanFileStore,
    id: &str,
    revision: u32,
) -> Result<Option<PlanDocument>> {
    let Some(row) = get(connection, id)? else {
        return Ok(None);
    };
    let Some(version) = frozen_version(connection, &row, revision)? else {
        return Ok(None);
    };
    Ok(Some(read_document(files, &row, revision, version)?))
}

/// Resolve a sealed file journal from the plan record proven by committed metadata.
///
/// Run after the database transaction settles and before admitting another file mutation.
pub(super) fn reconcile_files(
    connection: &Connection,
    files: &PlanFileStore,
    committed: &PlanRecord,
) -> Result<()> {
    ensure!(
        connection.is_autocommit(),
        "plan recovery requires committed metadata"
    );
    let row = PlanRow::from(committed);
    ensure!(
        get(connection, &row.id)?.as_ref() == Some(&row),
        "plan artifact recovery requires the committed plan record"
    );
    if let Some(revision) = row.submitted_revision {
        ensure!(
            frozen_version(connection, &row, revision)? == committed.submitted_version,
            "plan artifact recovery requires the committed submitted document version"
        );
    }
    files.reconcile_plan_artifacts(committed)
}

fn validate_transition(
    expected: Option<&PlanRow>,
    row: &PlanRow,
    lifecycle: &[PlanLifecycleRecord],
) -> Result<()> {
    ensure!(!row.id.is_empty(), "plan identity is empty");
    if let Some(expected) = expected {
        ensure!(
            row.session_id == expected.session_id,
            "plan ownership cannot change"
        );
        ensure!(
            row.submitted_revision >= expected.submitted_revision
                && row.accepted_revision >= expected.accepted_revision,
            "plan revision pointers cannot go backward"
        );
    }
    ensure!(
        row.submitted_revision != Some(0) && row.accepted_revision <= row.submitted_revision,
        "invalid submitted or accepted plan revision"
    );
    ensure!(
        lifecycle
            .iter()
            .all(|event| event.plan_id == row.id && event.session_id == row.session_id),
        "plan lifecycle event does not belong to its plan"
    );
    if row.accepted_revision != expected.and_then(|plan| plan.accepted_revision) {
        ensure!(
            row.accepted_revision == row.submitted_revision
                && lifecycle.iter().any(|event| {
                    event.kind == PlanLifecycleKind::Accepted
                        && Some(event.model_revision) == row.accepted_revision
                }),
            "plan acceptance requires an event for the submitted revision"
        );
    }
    Ok(())
}

fn frozen_version(connection: &Connection, row: &PlanRow, revision: u32) -> Result<Option<u64>> {
    let mut statement = connection.prepare(
        "SELECT details FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND kind = 'plan_revision_frozen'
           AND json_extract(details, '$.revision') = ?3",
    )?;
    let mut rows = statement.query(params![row.session_id, row.id, revision])?;
    let Some(record) = rows.next()? else {
        return Ok(None);
    };
    let evidence: FrozenRevision = serde_json::from_str(&record.get::<_, String>(0)?)?;
    ensure!(
        rows.next()?.is_none(),
        "duplicate frozen plan revision {revision}"
    );
    Ok(Some(evidence.document_version))
}

fn read_document(
    files: &PlanFileStore,
    row: &PlanRow,
    revision: u32,
    document_version: u64,
) -> Result<PlanDocument> {
    let document = files.read_submitted_document(&row.session_id, &row.id, revision)?;
    ensure!(
        document.plan_id == row.id && document.version == document_version,
        "frozen plan {} revision {revision} does not match recorded metadata",
        row.id
    );
    Ok(document)
}

fn append_event(
    connection: &Connection,
    row: &PlanRow,
    exchange_id: Option<&str>,
    kind: &str,
    timestamp: i64,
    details: &impl Serialize,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
        params![row.session_id, exchange_id, row.id, kind, timestamp, serde_json::to_string(details)?],
    )?;
    Ok(())
}

fn decode(row: &Row<'_>) -> Result<PlanRow> {
    let state = serde_json::from_value(serde_json::Value::String(row.get(3)?))
        .context("decode plan lifecycle state")?;
    Ok(PlanRow {
        id: row.get(0)?,
        session_id: row.get(1)?,
        title: row.get(2)?,
        state,
        draft_revision: u64::try_from(row.get::<_, i64>(4)?)
            .context("plan draft revision cannot be negative")?,
        submitted_revision: row.get(5)?,
        accepted_revision: row.get(6)?,
    })
}

#[cfg(test)]
mod tests;
