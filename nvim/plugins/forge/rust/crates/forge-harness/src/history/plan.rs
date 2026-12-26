use crate::error::{Result, ensure};
use rusqlite::Connection;

use crate::plan::{PlanDocument, PlanFileStore, PlanLifecycleRecord, PlanRecord};
use forge_history::plan::{PlanRow, append_lifecycle, record, validate_transition};

#[cfg(any(test, feature = "test-fixtures"))]
mod fixture;
mod records;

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
