use anyhow::{Result, ensure};
use rusqlite::Connection;

use crate::plan::{PlanDocument, PlanFileStore, PlanLifecycleRecord, PlanRecord};
use forge_harness_storage::plan::{append_lifecycle, validate_transition};

pub(super) use forge_harness_storage::plan::{
    PlanRow, execution_record, frozen_version, get, list, record,
};
mod runtime;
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
        forge_harness_storage::plan::freeze_version(connection, &row, revision, document_version)?;
    }
    for event in lifecycle {
        append_lifecycle(connection, files.settings_root(), &row, event)?;
    }
    Ok(())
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
