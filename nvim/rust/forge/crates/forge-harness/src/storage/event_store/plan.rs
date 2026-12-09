use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::plan::{
    PlanDocument, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanFileStore,
    PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanState,
};
use crate::storage::{PlanAmendmentHistory, PlanSubmissionHistory};

pub(super) mod execution_record;
pub(super) mod record;
pub(super) use record::{get, list};
mod runtime;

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

/// Prepare a reviewed revision through the existing immutable file journal.
///
/// The caller must serialize plan updates, commit through `write`, then
/// reconcile the journal using whichever plan record actually committed.
#[cfg(test)]
fn freeze_reviewed(
    connection: &Connection,
    files: &PlanFileStore,
    prior: &PlanRecord,
    target: &PlanRecord,
    reviewed: &crate::plan::review_source::PlanReviewSource,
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
            let saved_version = match expected_document_version {
                Some(version) => Some(version),
                None => frozen_version(connection, &row, revision)?,
            };
            ensure!(
                saved_version == Some(document_version),
                "plan {} revision {revision} already identifies another document version",
                row.id
            );
            if row.accepted_revision != expected.and_then(|plan| plan.accepted_revision) {
                read_document(files, &row, revision, document_version)?;
            }
        } else {
            read_document(files, &row, revision, document_version)?;
            fresh_revision = Some((revision, document_version));
        }
    }

    record::save(connection, &row, expected)?;
    if let Some((revision, document_version)) = fresh_revision {
        let changed = connection.execute(
            "UPDATE plan SET frozen_revisions_json = json_insert(frozen_revisions_json, ?3, ?4)
             WHERE id = ?1 AND session_id = ?2
               AND json_extract(frozen_revisions_json, ?3) IS NULL",
            params![
                row.id,
                row.session_id,
                revision_key(revision),
                document_version
            ],
        )?;
        ensure!(changed == 1, "plan revision already has committed metadata");
    }
    for event in lifecycle {
        append_lifecycle(connection, files, &row, event)?;
    }
    Ok(())
}

fn append_lifecycle(
    connection: &Connection,
    files: &PlanFileStore,
    row: &PlanRow,
    event: &PlanLifecycleRecord,
) -> Result<()> {
    ensure!(
        event.plan_id == row.id && event.session_id == row.session_id,
        "plan lifecycle event does not belong to its plan"
    );
    super::notice::record_plan_row(
        connection,
        files.settings_root(),
        None,
        &row.title,
        event,
        None,
    )?;
    super::question::interaction::plan_lifecycle_display(connection, event)
}

fn append_submission(
    connection: &Connection,
    files: &PlanFileStore,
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
    ensure!(
        event.plan_id == row.id && event.session_id == row.session_id && event.anchor.is_some(),
        "plan submission has no owned exchange anchor"
    );
    super::notice::record_plan_row(
        connection,
        files.settings_root(),
        Some(super::admission::row_id(submission.turn_id)?),
        &row.title,
        event,
        Some(submission.nodes),
    )
}

fn append_amendment(
    connection: &Connection,
    files: &PlanFileStore,
    row: &PlanRow,
    execution: &PlanExecutionRecord,
    amendment: &PlanAmendmentHistory<'_>,
) -> Result<()> {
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
    super::notice::record_amendment_row(
        connection,
        files.settings_root(),
        &row.session_id,
        revision,
        amendment,
    )
}

/// Load a specific committed frozen revision. Missing or mismatching recorded files fail.
///
/// A path published before a rolled-back database write grants no authority.
#[cfg(test)]
fn read_frozen(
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
#[cfg(test)]
fn reconcile_files(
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
    let version = connection
        .query_row(
            "SELECT json_extract(frozen_revisions_json, ?3) FROM plan
         WHERE id = ?1 AND session_id = ?2",
            params![row.id, row.session_id, revision_key(revision)],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    Ok(version)
}

/// Address a frozen document version within its owning plan's revision map.
pub(super) fn revision_key(revision: u32) -> String {
    format!("$.\"{revision}\"")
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

#[cfg(test)]
mod tests;
