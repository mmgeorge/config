use crate::error::{Result, ensure};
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
