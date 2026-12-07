use std::{collections::HashSet, path::Path};

use anyhow::{Context, Result};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::buffer::{
    identity::DisplayRegistry,
    projection::{self, ProjectedEntry, ProjectionSource},
    transcript::TranscriptRenderer,
};
use crate::plan::ExchangePlanEvent;
use crate::storage::database::HistoryConnection;

use super::super::{HISTORY_SCHEMA, checkpoint::EditsSummary, transcript};
use super::retained_plan_submission;

/// Identify the exact visible Plan delta without storing the patch in the transcript document.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct IndexedPlanPatch {
    session_id: String,
    exchange_id: String,
    event_id: i64,
    kind: PatchKind,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
enum PatchKind {
    ProposedChanges,
    DocumentOverview,
}

impl IndexedPlanPatch {
    /// Count document chunks as sections and proposed workspace changes as files.
    pub(crate) fn subject(&self) -> &'static str {
        match self.kind {
            PatchKind::ProposedChanges => "file",
            PatchKind::DocumentOverview => "section",
        }
    }

    /// Load the underlying patch of the requested retained Plan artifact.
    pub(crate) fn load(&self, history_root: &Path) -> Result<String> {
        let connection = HistoryConnection::read_only_schema(history_root, HISTORY_SCHEMA)?;
        let snapshot = connection.unchecked_transaction()?;
        let entry = transcript::entry(&snapshot, &self.session_id, self.event_id)?
            .context("Plan patch source is outside the transcript")?;
        let (_, nodes) =
            retained_plan_submission(&snapshot, &self.exchange_id, &entry.introduction)?;
        let patch = match self.kind {
            PatchKind::ProposedChanges => nodes.artifact.diff_text,
            PatchKind::DocumentOverview => {
                nodes
                    .artifact
                    .declaration
                    .context("Plan patch has no document overview")?
                    .document_diff
            }
        };
        snapshot.commit()?;
        Ok(patch)
    }
}

/// Compact facts for a committed Plan artifact and its publication notice.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct SettledPlanResult {
    event: ExchangePlanEvent,
    artifact_id: Option<String>,
    revision_request: Option<u32>,
    reason: Option<String>,
    patch: Vec<PlanPatchHeading>,
}

#[derive(Debug, Deserialize, Serialize)]
struct PlanPatchHeading {
    id: String,
    label: String,
    summary: EditsSummary,
    source: IndexedPlanPatch,
}

impl SettledPlanResult {
    /// Extract only visible labels, patch statistics, and immutable addresses on settlement.
    pub(super) fn capture(
        connection: &Connection,
        session_id: &str,
        exchange_id: &str,
        event: &transcript::Event,
    ) -> Result<Self> {
        let (mut record, nodes) = retained_plan_submission(connection, exchange_id, event)?;
        fill_plan_title(connection, session_id, &mut record)?;
        let artifact = nodes.artifact;
        let declaration = artifact.declaration.as_ref();
        let address = |kind| IndexedPlanPatch {
            session_id: session_id.to_owned(),
            exchange_id: exchange_id.to_owned(),
            event_id: event.event_id,
            kind,
        };
        let mut patch = Vec::new();
        if !artifact.diff_text.is_empty() {
            let label = match (artifact.revision_request, declaration.is_some()) {
                (true, _) => "Changes",
                (false, true) => "Proposed changes",
                (false, false) => "Changed",
            };
            patch.push(PlanPatchHeading {
                id: artifact.id.clone(),
                label: label.into(),
                summary: EditsSummary::from_patch(&artifact.diff_text),
                source: address(PatchKind::ProposedChanges),
            });
        }
        if let Some(declaration) =
            declaration.filter(|declaration| !declaration.document_diff.is_empty())
        {
            patch.push(PlanPatchHeading {
                id: format!("{}:document", artifact.id),
                label: "Plan overview".into(),
                summary: EditsSummary::from_patch(&declaration.document_diff),
                source: address(PatchKind::DocumentOverview),
            });
        }
        Ok(Self {
            event: record,
            artifact_id: Some(artifact.id),
            revision_request: declaration
                .filter(|_| artifact.revision_request)
                .map(|value| value.revision),
            reason: declaration.and_then(|value| value.reason.clone()),
            patch,
        })
    }

    /// Render a Plan lifecycle row without an attached artifact.
    pub(super) fn event(event: ExchangePlanEvent) -> Self {
        Self {
            event,
            artifact_id: None,
            revision_request: None,
            reason: None,
            patch: Vec::new(),
        }
    }

    /// Restore visible Plan headings and attach their exact lazy patch sources.
    pub(super) fn render(
        &self,
        width: &WidthProfile,
        exchange_id: &str,
        expanded: Option<&HashSet<FoldId>>,
    ) -> Result<Vec<ProjectedEntry>> {
        let mut result = Vec::new();
        let renderer = TranscriptRenderer::new(width)?;
        if let Some((revision, artifact_id)) = self.revision_request.zip(self.artifact_id.as_ref())
        {
            let id = BlockId(format!("{artifact_id}:request"));
            let mut heading = renderer.literal(
                id.clone(),
                &format!("▸ Plan revision requested · revision {revision}"),
                0,
            )?;
            heading.metadata.transcript_exchange = Some(exchange_id.into());
            let mut request = ProjectedEntry::retained_block(heading, width, false)?;
            if expanded.is_some_and(|choices| choices.contains(&FoldId(id.0.clone()))) {
                request.retain_rows(self.render_patches(width, &renderer, exchange_id)?);
            } else if self.reason.is_some() || !self.patch.is_empty() {
                request
                    .entry
                    .block
                    .push(super::summary::deferred_block(&id, exchange_id));
            }
            if request.entry.block.len() > 1 {
                ProjectedEntry::retained_fold(&mut request.entry.block, 0, NodeKind::Group)?;
            }
            result.push(request);
        } else {
            result.extend(self.render_patches(width, &renderer, exchange_id)?);
        }
        result.push(projection::project(
            ProjectionSource::RetainedPlanSubmission {
                exchange_id,
                resolution: None,
                artifact: None,
                event: &self.event,
            },
            width,
            0,
            false,
            &Default::default(),
            &Default::default(),
            &mut DisplayRegistry::default(),
        )?);
        Ok(result)
    }

    fn render_patches(
        &self,
        width: &WidthProfile,
        renderer: &TranscriptRenderer<'_>,
        exchange_id: &str,
    ) -> Result<Vec<ProjectedEntry>> {
        let mut result = Vec::new();
        let id = self.artifact_id.as_deref().unwrap_or(&self.event.id);
        if let Some(reason) = &self.reason {
            let mut heading = renderer.literal(BlockId(format!("{id}:reason")), reason, 0)?;
            heading.metadata.transcript_exchange = Some(exchange_id.into());
            result.push(ProjectedEntry::retained_block(heading, width, false)?);
        }
        for patch in &self.patch {
            match &patch.summary {
                EditsSummary::Compared { files: 0, .. } => {}
                EditsSummary::Compared {
                    files,
                    additions,
                    deletions,
                } => {
                    let stats = forge_diff::patch::PatchStats {
                        file_count: *files,
                        additions: *additions,
                        deletions: *deletions,
                    };
                    result.push(ProjectedEntry::retained_plan_patch(
                        width,
                        exchange_id,
                        patch.id.clone(),
                        &patch.label,
                        stats,
                        patch.source.clone(),
                    )?);
                }
                EditsSummary::Unavailable { reason } => {
                    let heading = renderer.literal(
                        BlockId(patch.id.clone()),
                        &format!("◇ {}: preview unavailable ({reason})", patch.label),
                        0,
                    )?;
                    result.push(ProjectedEntry::retained_block(heading, width, false)?);
                }
            }
        }
        Ok(result)
    }
}

/// Use the Plan table only for older lifecycle facts without a captured title.
pub(super) fn fill_plan_title(
    connection: &Connection,
    session_id: &str,
    event: &mut ExchangePlanEvent,
) -> Result<()> {
    if let crate::plan::PlanEventContent::Lifecycle { title, lifecycle } = &mut event.content
        && title.is_empty()
    {
        if let Some(saved) = connection
            .prepare_cached("SELECT title FROM plan WHERE session_id = ?1 AND id = ?2")?
            .query_row(params![session_id, lifecycle.plan_id], |row| {
                row.get::<_, String>(0)
            })
            .optional()?
        {
            *title = saved;
        }
    }
    Ok(())
}
