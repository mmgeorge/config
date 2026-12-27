use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use crate::{
    history::HistoryStore,
    plan::{
        PlanDocument, PlanExecutionRecord, PlanFileStore, PlanGeneration, PlanLifecycleRecord, PlanRecord,
        PlanReview,
    },
    task::{Task, WorkflowSnapshot},
};

use forge_exchange::timeline::{SessionEventKind, SessionEventRecord};

use super::notice;
use forge_history::plan::{
    PlanRow, append_lifecycle, validate_transition,
    record::{self, SavedPlan, metadata},
};

/// Retain the review and recovery facts that the indexed plan row does not own.
#[derive(Deserialize, Serialize)]
struct PlanRuntime {
    request: String,
    model_revision: u32,
    user_revision: u32,
    manual_changes: Vec<forge_provider_api::forge::PlanEdit>,
    unplaced_review_comments: Vec<String>,
    review_digest: Option<String>,
    accepted_digest: Option<String>,
    review: Option<PlanReview>,
    generation: PlanGeneration,
    created_at_ms: i64,
    updated_at_ms: i64,
}

use forge_history::plan::runtime as records;
impl From<&PlanRecord> for PlanRuntime {
    fn from(record: &PlanRecord) -> Self {
        Self {
            request: record.request.clone(),
            model_revision: record.model_revision,
            user_revision: record.user_revision,
            manual_changes: record.manual_changes.clone(),
            unplaced_review_comments: record.unplaced_review_comments.clone(),
            review_digest: record.review_digest.clone(),
            accepted_digest: record.accepted_digest.clone(),
            review: record.review.clone(),
            generation: record.generation.clone(),
            created_at_ms: record.created_at_ms,
            updated_at_ms: record.updated_at_ms,
        }
    }
}

/// Validate that a selected plan is unchanged and belongs to this session.
pub(crate) fn validate_plan_source(
    store: &HistoryStore,
    session_id: &str,
    source: &crate::task_selection::PlanSelection,
) -> std::result::Result<(), crate::task_selection::TaskCommandError> {
    use crate::task_selection::TaskCommandError;

    let plan = store
        .load_plan(source.id().as_str())
        .map_err(|_| TaskCommandError::StateUnavailable)?
        .ok_or(TaskCommandError::PlanMissing)?;
    source.validate(&plan)?;
    if plan.session_id != session_id {
        return Err(TaskCommandError::PlanForeignSession);
    }
    Ok(())
}

/// Read the task slot without losing the exact stored predecessor used by the task fence.
pub(super) fn read_task_payload(
    connection: &Connection,
    id: &str,
) -> Result<Option<String>> {
    records::task_payload(connection, id).map_err(crate::HarnessError::from)
}

/// Validate and write the task slot in the transaction holding its dependent effects.
pub(super) fn write_task_row(
    connection: &Connection,
    session_id: &str,
    previous_payload: Option<&str>,
    active: Option<&Task>,
    now_ms: i64,
) -> Result<Option<String>> {
    if let Some(task) = active {
        let task_session = match &task.workflow {
            WorkflowSnapshot::Goal { .. } => None,
            WorkflowSnapshot::Plan { plan } => Some(plan.artifact.session_id.as_str()),
            WorkflowSnapshot::Implement { execution } => {
                Some(execution.record.session_id.as_str())
            }
        };
        ensure!(
            task_session.is_none_or(|task_session| task_session == session_id),
            "active task has no owned plan"
        );
    }
    let payload = active.map(crate::codec::to_string).transpose()?;
    let updated = records::commit_task(
        connection,
        session_id,
        payload.as_deref(),
        previous_payload,
        now_ms,
    )?;
    if updated == 0 {
        read_task_payload(connection, session_id)?;
        crate::error::bail!("task changed during artifact preparation");
    }
    Ok(payload)
}

/// Commit indexed plan metadata, review state, and typed lifecycle evidence together.
pub(super) fn write_plan(
    connection: &Connection,
    files: &PlanFileStore,
    record: &PlanRecord,
    lifecycle: &[PlanLifecycleRecord],
) -> Result<PlanRecord> {
    let previous = SavedPlan::load(connection, &record.id)?;
    write_plan_from_predecessor(connection, files, record, lifecycle, previous)
}

/// Save a live plan using review facts published by its owning task.
pub(super) fn write_prepared_plan(
    connection: &Connection,
    files: &PlanFileStore,
    record: &PlanRecord,
    lifecycle: &[PlanLifecycleRecord],
    predecessor: &PlanRecord,
) -> Result<PlanRecord> {
    write_plan_from_predecessor(
        connection,
        files,
        record,
        lifecycle,
        Some(SavedPlan {
            metadata: PlanRow::from(predecessor),
            runtime: PlanRuntime::from(predecessor),
            submitted_version: predecessor.submitted_version,
        }),
    )
}

fn write_plan_from_predecessor(
    connection: &Connection,
    files: &PlanFileStore,
    record: &PlanRecord,
    lifecycle: &[PlanLifecycleRecord],
    previous: Option<SavedPlan<PlanRuntime>>,
) -> Result<PlanRecord> {
    let mut record = record.clone();
    let submitted_version = previous.as_ref().and_then(|plan| plan.submitted_version);
    let expected = previous.map(|plan| {
        preserve_review_answers(&mut record, plan.runtime.review);
        plan.metadata
    });
    write(
        connection,
        files,
        expected.as_ref(),
        submitted_version,
        &record,
        lifecycle,
    )?;
    records::save_runtime(
        connection,
        &record.id,
        &record.session_id,
        &PlanRuntime::from(&record),
    )?;
    Ok(record)
}

/// Rebuild the plan from its indexed metadata and committed review facts.
pub(super) fn read_plan(
    connection: &Connection,
    files: &PlanFileStore,
    id: &str,
) -> Result<Option<PlanRecord>> {
    Ok(SavedPlan::load(connection, id)?.map(|plan| plan_record(files, plan)))
}

/// Append lifecycle evidence in the caller's plan or task transaction.
pub(super) fn append_plan_lifecycle(
    connection: &Connection,
    files: &PlanFileStore,
    record: &PlanLifecycleRecord,
    cached_plan: Option<&PlanRecord>,
) -> Result<()> {
    let plan = plan_row_for_write(connection, &record.plan_id, cached_plan)?;
    forge_history::plan::append_lifecycle(connection, files.settings_root(), &plan, record)
        .map_err(crate::HarnessError::from)
}

pub(super) fn append_plan_submission(
    connection: &Connection,
    files: &PlanFileStore,
    submission: &crate::history::PlanSubmissionHistory<'_>,
    cached_plan: Option<&PlanRecord>,
) -> Result<()> {
    let plan = plan_row_for_write(connection, &submission.lifecycle.plan_id, cached_plan)?;
    forge_history::plan::append_submission(connection, files.settings_root(), &plan, submission)
        .map_err(crate::HarnessError::from)
}

/// Locate the exchange that submitted the exact revision selected for approval.
pub(crate) fn plan_submission_placement(
    store: &HistoryStore,
    session_id: &str,
    selection: &crate::task_selection::PlanSelection,
) -> Result<Option<forge_exchange::timeline::TimelinePlacement>> {
    records::submission_placement(
        &store.connection,
        session_id,
        selection.id().as_str(),
        selection.model_revision(),
    )
    .map_err(crate::HarnessError::from)
}

pub(super) fn append_plan_amendment(
    connection: &Connection,
    files: &PlanFileStore,
    execution: &PlanExecutionRecord,
    amendment: &crate::history::PlanAmendmentHistory<'_>,
    cached_plan: Option<&PlanRecord>,
) -> Result<()> {
    let plan = plan_row_for_write(connection, &execution.plan_id, cached_plan)?;
    forge_history::plan::append_amendment(
        connection,
        files.settings_root(),
        &plan,
        execution,
        amendment,
    )
    .map_err(crate::HarnessError::from)
}

/// Bind an unanchored review decision to the exchange admitted in this transaction.
pub(super) fn anchor_plan_revision(
    transaction: &rusqlite::Transaction<'_>,
    exchange: &forge_exchange::Exchange,
    decision: &str,
) -> Result<()> {
    let anchor = crate::plan::ExchangeAnchor::capture(exchange);
    records::anchor_revision(
        transaction,
        &exchange.session_id,
        &exchange.id,
        decision,
        &anchor,
    )
    .map_err(crate::HarnessError::from)
}

/// Find the current change request if admission has not yet assigned it an exchange.
pub(crate) fn unanchored_revision_request(
    store: &HistoryStore,
    session_id: &str,
    id: &str,
) -> Result<Option<String>> {
    let Some(record) = store
        .load_plan(id)?
        .filter(|record| record.session_id == session_id)
    else {
        return Ok(None);
    };
    records::unanchored_revision(&store.connection, session_id, id, record.user_revision)
        .map_err(crate::HarnessError::from)
}

/// Commit task-owned timeline evidence with the task slot that produced it.
pub(super) fn write_task_notice(
    connection: &Connection,
    event: &SessionEventRecord,
) -> Result<()> {
    notice::record_task_row(connection, event).map_err(crate::HarnessError::from)
}

/// Update the addressed notice with a terminal receipt's committed disposition.
pub(super) fn refresh_terminal_notice(
    connection: &Connection,
    session_id: &str,
    request_id: &str,
    disposition: &crate::history::TerminalDisposition,
) -> Result<Option<SessionEventKind>> {
    let detail = match disposition {
        crate::history::TerminalDisposition::Committed {
            result:
                crate::history::ApprovedExecution {
                    execution_started: false,
                    ..
                },
        } => None,
        crate::history::TerminalDisposition::Committed { .. } => {
            Some(SessionEventKind::TaskAdvancement {
                message: "Approved plan entered execution".into(),
            })
        }
        crate::history::TerminalDisposition::Rejected { reason } => {
            Some(SessionEventKind::TaskAdvancement {
                message: format!("Execution did not start: {reason}"),
            })
        }
        crate::history::TerminalDisposition::Pending => return Ok(None),
    };
    let item_id = format!("{session_id}:terminal:{request_id}");
    notice::apply_task_row_disposition(
        connection,
        session_id,
        &item_id,
        SystemClock.now_ms(),
        detail.as_ref(),
    )?;
    Ok(detail)
}

/// Get the recorded owner of a terminal request's transcript notice.
pub(crate) fn terminal_request_placement(
    store: &HistoryStore,
    session_id: &str,
    request_id: &str,
) -> Result<Option<forge_exchange::timeline::TimelinePlacement>> {
    records::terminal_placement(&store.connection, session_id, request_id)
        .map_err(crate::HarnessError::from)
}

/// Read committed task notices for one addressed settled exchange.
pub(crate) fn settled_task_notices(
    store: &HistoryStore,
    session_id: &str,
    exchange_id: &str,
) -> Result<Vec<SessionEventRecord>> {
    notice::task_rows(
        &store.connection,
        session_id,
        forge_history::identity::row_id(exchange_id)?,
    )
    .map_err(crate::HarnessError::from)
}

/// Read one committed task event by its stable session-scoped identity.
pub(super) fn read_task_notice(
    store: &HistoryStore,
    session_id: &str,
    id: &str,
) -> Result<Option<SessionEventRecord>> {
    notice::task_row(&store.connection, session_id, id).map_err(crate::HarnessError::from)
}

/// Retire the task's unanswered questions and their queued replies.
pub(super) fn retire_task_questions(
    connection: &Connection,
    session_id: &str,
    task_id: &str,
) -> Result<std::collections::BTreeSet<String>> {
    Ok(forge_history::question::retire_task_questions(
        connection, session_id, task_id,
    )?)
}

/// Keep newer committed answers when a write carries an older copy of the same review questions.
fn preserve_review_answers(record: &mut PlanRecord, previous: Option<PlanReview>) {
    if let (Some(review), Some(previous)) = (&mut record.review, previous)
        && review.elicitation.question_set.id == previous.elicitation.question_set.id
        && review.elicitation.answer_revision < previous.elicitation.answer_revision
    {
        review.elicitation = previous.elicitation;
    }
}

pub(super) fn list_plans(
    connection: &Connection,
    files: &PlanFileStore,
    session_id: &str,
) -> Result<Vec<PlanRecord>> {
    let mut plans: Vec<_> = SavedPlan::list(connection, session_id)?
        .into_iter()
        .map(|plan| plan_record(files, plan))
        .collect();
    plans.sort_by_key(|plan| plan.created_at_ms);
    Ok(plans)
}

fn plan_record(files: &PlanFileStore, plan: SavedPlan<PlanRuntime>) -> PlanRecord {
    let SavedPlan {
        metadata: row,
        runtime,
        submitted_version,
    } = plan;
    PlanRecord {
        working_path: files
            .working_path(&row.session_id, &row.id)
            .to_string_lossy()
            .into_owned(),
        id: row.id,
        session_id: row.session_id,
        title: row.title,
        state: row.state,
        document_version: row.draft_revision,
        accepted_revision: row.accepted_revision,
        submitted_version,
        request: runtime.request,
        model_revision: runtime.model_revision,
        user_revision: runtime.user_revision,
        manual_changes: runtime.manual_changes,
        unplaced_review_comments: runtime.unplaced_review_comments,
        review_digest: runtime.review_digest,
        accepted_digest: runtime.accepted_digest,
        review: runtime.review,
        generation: runtime.generation,
        created_at_ms: runtime.created_at_ms,
        updated_at_ms: runtime.updated_at_ms,
    }
}

fn plan_row_for_write(
    connection: &Connection,
    id: &str,
    cached_plan: Option<&PlanRecord>,
) -> Result<PlanRow> {
    if let Some(plan) = cached_plan {
        ensure!(
            plan.id == id,
            "loaded plan does not match the requested plan"
        );
        return Ok(PlanRow::from(plan));
    }
    metadata(connection, id)?.context("plan is missing from history")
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

/// Apply a plan transition and its typed events in the caller's write transaction.
///
/// Validate the expected row in the same transaction as task and input changes.
fn write(
    connection: &Connection,
    files: &PlanFileStore,
    expected: Option<&PlanRow>,
    expected_document_version: Option<u64>,
    target: &PlanRecord,
    lifecycle: &[PlanLifecycleRecord],
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "plan update requires a write transaction"
    );
    let row = PlanRow::from(target);
    validate_transition(expected, &row, lifecycle)?;
    let previous_submission = expected.and_then(|plan| plan.submitted_revision);
    let mut fresh_revision = None;
    if let (Some(revision), Some(document_version)) =
        (row.submitted_revision, target.submitted_version)
    {
        if previous_submission == Some(revision) {
            ensure!(
                expected_document_version == Some(document_version),
                "plan {} revision {revision} already identifies another document version",
                row.id
            );
            if row.accepted_revision != expected.and_then(|plan| plan.accepted_revision) {
                read_document(files, &row, revision, document_version)?;
            }
        } else {
            // The commit that adds a revision writes its files after this transaction's rows.
            fresh_revision = Some((revision, document_version));
        }
    }

    record::save(connection, &row, expected)?;
    if let Some((revision, document_version)) = fresh_revision {
        forge_history::plan::freeze_version(connection, &row, revision, document_version)?;
    }
    for event in lifecycle {
        append_lifecycle(connection, files.settings_root(), &row, event)?;
    }
    Ok(())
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
