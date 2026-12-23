//! Resolve a saved Plan patch from its immutable review artifact.

use std::path::Path;

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::history::database::HistoryConnection;

use super::super::{artifact::record::ArtifactId, notice};
use super::display;

/// Address one exact patch in the review version attached to a Plan notice.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct IndexedPlanPatch {
    viewing_session_id: String,
    notice_id: i64,
    artifact_id: ArtifactId,
    kind: PatchKind,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
enum PatchKind {
    ProposedChanges,
    DocumentOverview,
}

impl IndexedPlanPatch {
    /// Address the captured workspace changes.
    pub(super) fn proposed_changes(
        viewing_session_id: &str,
        notice_id: i64,
        artifact_id: ArtifactId,
    ) -> Self {
        Self {
            viewing_session_id: viewing_session_id.to_owned(),
            notice_id,
            artifact_id,
            kind: PatchKind::ProposedChanges,
        }
    }

    /// Address the captured document comparison.
    pub(super) fn document_overview(
        viewing_session_id: &str,
        notice_id: i64,
        artifact_id: ArtifactId,
    ) -> Self {
        Self {
            viewing_session_id: viewing_session_id.to_owned(),
            notice_id,
            artifact_id,
            kind: PatchKind::DocumentOverview,
        }
    }

    /// Count document chunks as sections and proposed workspace changes as files.
    pub(crate) fn subject(&self) -> &'static str {
        match self.kind {
            PatchKind::ProposedChanges => "file",
            PatchKind::DocumentOverview => "section",
        }
    }

    /// Read the selected patch from its saved artifact.
    #[expect(
        clippy::disallowed_methods,
        reason = "read a saved plan artifact outside the live session"
    )]
    pub(crate) fn load(&self, history_root: &Path) -> Result<String> {
        let connection = HistoryConnection::read_only(history_root)?;
        let snapshot = connection.unchecked_transaction()?;
        let objects = crate::history::objects::open(history_root)?;
        let notice = display::visible_notice(&snapshot, &self.viewing_session_id, self.notice_id)?
            .context("saved Plan notice is outside the visible transcript")?;
        ensure!(
            matches!(notice.kind, notice::NoticeKind::Plan { review: Some(id), .. } if id == self.artifact_id),
            "saved Plan review changed before the patch opened"
        );
        let review = notice::read_plan_review(&snapshot, &objects, self.artifact_id)?;
        let source = review.artifact.context("saved Plan review has no patch")?;
        let patch = match self.kind {
            PatchKind::ProposedChanges => source.diff_text,
            PatchKind::DocumentOverview => {
                source
                    .declaration
                    .context("saved Plan review has no document overview")?
                    .document_diff
            }
        };
        snapshot.commit()?;
        Ok(patch)
    }
}
