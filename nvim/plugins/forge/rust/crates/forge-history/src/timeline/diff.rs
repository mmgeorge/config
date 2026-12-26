//! Resolve a transcript comparison from the saved records that supplied its heading.

use crate::{
    Context, Result,
    artifact::record::ArtifactId,
    database::HistoryConnection,
    ensure,
    exchange::file_changes,
    fork_lineage,
    notice::{self, NoticeKind},
    objects,
    tool::changes,
};
use forge_exchange::change::{ProviderDiffBuilder, replay::EditRecord};
use rusqlite::Connection;
use std::path::Path;

/// Source of one comparison in the viewing session.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SavedDiff {
    /// Operations from a visible tool call.
    Tool { session_id: String, tool_id: i64 },
    /// Host operations attached to a notice.
    Host {
        session_id: String,
        notice_id: i64,
        artifact_id: ArtifactId,
    },
    /// Net edits pinned to an exchange and its baseline.
    Edits {
        session_id: String,
        exchange_id: i64,
        object_id: String,
    },
    /// Plan changes from all contributing operations in a root exchange.
    PlanEdits {
        session_id: String,
        exchange_id: i64,
    },
    /// Workspace or document changes from a submitted review.
    Review {
        session_id: String,
        notice_id: i64,
        artifact_id: ArtifactId,
        patch: ReviewPatch,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReviewPatch {
    ProposedChanges,
    DocumentOverview,
}

impl SavedDiff {
    /// Recheck visibility and load the selected patch in one read snapshot.
    #[expect(
        clippy::disallowed_methods,
        reason = "read a saved comparison outside the live session"
    )]
    pub fn load(&self, root: &Path) -> Result<String> {
        let history = HistoryConnection::read_only(root)?;
        let snapshot = history.unchecked_transaction()?;
        let patch = self.read(&snapshot, root)?;
        snapshot.commit()?;
        Ok(patch)
    }

    fn read(&self, connection: &Connection, root: &Path) -> Result<String> {
        let changes = match self {
            Self::Tool {
                session_id,
                tool_id,
            } => changes::saved(connection, session_id, *tool_id)?,
            Self::Host {
                session_id,
                notice_id,
                artifact_id,
            } => {
                let row = notice::current_for_session_by_id(connection, session_id, *notice_id)?;
                ensure!(
                    row.is_some_and(
                        |notice| notice.kind == NoticeKind::HostFileChange(*artifact_id)
                    ),
                    "saved host change lost its original notice",
                );
                file_changes::read_saved(connection, &objects::open(root)?, *artifact_id)?
            }
            Self::Edits {
                session_id,
                exchange_id,
                object_id,
            } => {
                return read_edits(connection, root, session_id, *exchange_id, object_id);
            }
            Self::PlanEdits {
                session_id,
                exchange_id,
            } => {
                let patch = super::plan_edits::patch(
                    connection,
                    &objects::open(root)?,
                    session_id,
                    *exchange_id,
                )?;
                ensure!(
                    !patch.is_empty(),
                    "reported plan edits are no longer visible"
                );
                return Ok(patch);
            }
            Self::Review {
                session_id,
                notice_id,
                artifact_id,
                patch,
            } => {
                return review(
                    connection,
                    root,
                    session_id,
                    *notice_id,
                    *artifact_id,
                    *patch,
                );
            }
        };
        ProviderDiffBuilder::build_changes(&changes).context("saved provider changes have no patch")
    }
}

fn read_edits(
    connection: &Connection,
    root: &Path,
    session: &str,
    exchange_id: i64,
    object_id: &str,
) -> Result<String> {
    let inherited = fork_lineage::inherited_exchange_ids(connection, session)?;
    let summary = super::exchange::saved_exchange(connection, session, exchange_id, &inherited)?
        .and_then(|exchange| exchange.summary)
        .context("reported edits are no longer visible")?;
    ensure!(
        summary.edit_object_id.as_deref() == Some(object_id),
        "reported edits changed since the heading was loaded"
    );
    let bytes = objects::open(root)?.get(object_id)?;
    let record: EditRecord = serde_json::from_slice(&bytes)?;
    ensure!(
        record.exchange_id == exchange_id.to_string()
            && summary.file_checkpoint_before_id.as_ref() == Some(&record.baseline_id),
        "reported edits do not belong to the selected exchange and baseline"
    );
    Ok(record.patch)
}

fn review(
    connection: &Connection,
    root: &Path,
    session: &str,
    notice_id: i64,
    artifact_id: ArtifactId,
    patch: ReviewPatch,
) -> Result<String> {
    let notice = notice::current_for_session_by_id(connection, session, notice_id)?
        .context("saved Plan notice is outside the visible transcript")?;
    ensure!(
        matches!(notice.kind, NoticeKind::Plan { review: Some(id), .. } if id == artifact_id),
        "saved Plan review changed before the patch opened"
    );
    let review = notice::read_plan_review(connection, &objects::open(root)?, artifact_id)?;
    let source = review.artifact.context("saved Plan review has no patch")?;
    Ok(match patch {
        ReviewPatch::ProposedChanges => source.diff_text,
        ReviewPatch::DocumentOverview => source.declaration.document_diff,
    })
}
