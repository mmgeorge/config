//! Store indexed plan metadata, revision identities and execution evidence.
use crate::{Result};
use crate::ensure;
use forge_plan::PlanState;
use rusqlite::{Connection, OptionalExtension, params};
pub mod execution_record;
pub mod record;
pub mod runtime;
pub use record::{get, list};
crate::stored_state!(PlanState {
    ConfiguringChecks = 0,
    Generating = 1,
    AwaitingInput = 2,
    AwaitingReview = 3,
    Revising = 4,
    Accepted = 5,
    Rejected = 6,
    Cancelled = 7,
    Failed = 8,
});

/// Holds plan selection metadata independently of its editable and frozen files.
#[derive(Debug, PartialEq, Eq)]
pub struct PlanRow {
    /// Stable identity across task attachments.
    pub id: String,
    /// Owner used to locate the retained plan files.
    pub session_id: String,
    /// Title available to selectors without opening any files.
    pub title: String,
    /// Current review lifecycle.
    pub state: PlanState,
    /// Version of the editable draft.
    pub draft_revision: u64,
    /// Latest committed frozen revision.
    pub submitted_revision: Option<u32>,
    /// Revision authorized for execution, including during amendment review.
    pub accepted_revision: Option<u32>,
}

/// Claim an unassigned revision number in the same transaction as plan metadata.
pub fn freeze_version(
    connection: &Connection,
    row: &PlanRow,
    revision: u32,
    document_version: u64,
) -> Result<()> {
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
    Ok(())
}
pub fn frozen_version(
    connection: &Connection,
    row: &PlanRow,
    revision: u32,
) -> Result<Option<u64>> {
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
pub fn revision_key(revision: u32) -> String {
    format!("$.\"{revision}\"")
}

/// Indexed source content committed with its submitted revision and lifecycle.
pub struct PlanSubmissionHistory<'exchange> {
    pub turn_id: &'exchange str,
    pub lifecycle: &'exchange forge_plan::PlanLifecycleRecord,
    pub nodes: &'exchange forge_exchange::PlanSubmissionNodes,
}

/// Indexed amendment artifact and review event committed with its execution state.
pub struct PlanAmendmentHistory<'exchange> {
    pub turn_id: &'exchange str,
    pub artifact: &'exchange forge_exchange::ArtifactChange,
    pub execution_id: String,
    pub lifecycle: forge_plan::PlanExecutionLifecycleRecord,
}

use forge_plan::{
    PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanLifecycleKind, PlanLifecycleRecord,
};
use std::path::Path;
pub fn append_lifecycle(
    connection: &Connection,
    settings_root: &Path,
    row: &PlanRow,
    event: &PlanLifecycleRecord,
) -> Result<()> {
    ensure!(
        event.plan_id == row.id && event.session_id == row.session_id,
        "plan lifecycle event does not belong to its plan"
    );
    super::notice::record_plan_row(connection, settings_root, None, &row.title, event, None)?;
    super::question::interaction::plan_lifecycle_display(connection, event)
}

pub fn append_submission(
    connection: &Connection,
    settings_root: &Path,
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
        settings_root,
        Some(crate::identity::row_id(submission.turn_id)?),
        &row.title,
        event,
        Some(submission.nodes),
    )
}

pub fn append_amendment(
    connection: &Connection,
    settings_root: &Path,
    row: &PlanRow,
    execution: &PlanExecutionRecord,
    amendment: &PlanAmendmentHistory<'_>,
) -> Result<()> {
    ensure!(
        row.session_id == execution.session_id && execution.id == amendment.execution_id,
        "plan amendment has a different execution owner"
    );
    let PlanExecutionLifecycleEvent::Review { revision, .. } = &amendment.lifecycle.event else {
        crate::bail!("plan amendment has no review event");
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
        settings_root,
        &row.session_id,
        revision,
        amendment,
    )
}

pub fn validate_transition(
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
