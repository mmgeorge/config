use std::{collections::{BTreeMap, HashMap}, sync::Arc};

use forge_buffer::{
    block::{BufferBlock, SourceAnchor},
    change::ChangeScope,
    document::BufferDocument,
    identity::{BlockId, TargetId},
};
use forge_diff::cache::AnalysisHandle;
use forge_diff_view::navigation::FileNavigation;
use forge_syntax::syntax::HighlightedSource;
use serde::Serialize;

use crate::error::{Context, Result};
use super::{ReviewTarget, section::ReviewComparisonIdentity};

#[derive(Clone, Debug, Serialize)]
pub struct ReviewFileAnalysis {
    pub path: String,
    pub base_commit: String,
    pub head_commit: String,
    pub merge_base: String,
    pub old_blob: Option<String>,
    pub new_blob: Option<String>,
    pub syntax_diagnostic: Option<String>,
    pub more: bool,
}

#[derive(Debug, Serialize)]
pub struct ReviewFileDiff {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timing: Option<ReviewDiffTiming>,
    #[serde(flatten)]
    pub file: ReviewFileAnalysis,
    pub patch: Option<forge_buffer::patch::BufferPatch>,
}

/// Native timings recorded while loading or rendering a PR diff.
#[derive(Clone, Debug, Default, Serialize)]
pub struct ReviewDiffTiming {
    /// PR file path for a file expansion.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    /// Published commit ID for a commit expansion.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub commit: Option<String>,
    /// Microseconds spent acquiring local Git objects.
    pub source_us: u64,
    /// Microseconds spent validating and comparing source bytes.
    pub diff_us: u64,
    /// Microseconds spent analyzing source syntax.
    pub syntax_us: u64,
    /// Microseconds spent preparing and publishing review rows.
    #[serde(rename = "projection_us")]
    pub render_us: u64,
}

#[derive(Clone)]
pub(crate) struct RetainedFile {
    /// Limit comment anchors if neither exact alignment matches the published sides.
    pub(crate) remote_lines: Option<Arc<[Vec<usize>; 2]>>,
    pub(crate) navigation: Option<FileNavigation>,
    pub commit: Option<String>,
    pub identity: ReviewComparisonIdentity,
    pub summary: ReviewFileAnalysis,
    pub diff: AnalysisHandle,
    pub old_syntax: Option<HighlightedSource>,
    pub new_syntax: Option<HighlightedSource>,
    pub(crate) rows: ReviewRows,
    pub(crate) target:
        Arc<BTreeMap<TargetId, ReviewTarget>>,
    pub(crate) changes: Arc<HashMap<BlockId, ChangeScope>>,
    pub(crate) source_anchor: Arc<Vec<SourceAnchor>>,
    pub source_view: Option<Arc<forge_diff_view::source_diff::SourceDiffView>>,
    pub view_revision: u64,
}

/// Track the canonical block range and hold pending rows until the layout can publish them.
#[derive(Clone, Default)]
pub(crate) struct ReviewRows {
    pub(crate) pending: Option<Arc<Vec<BufferBlock>>>,
    pub(crate) retained_prefix: usize,
    pub(crate) published_count: usize,
}

impl ReviewRows {
    /// Keep newly rendered rows until the canonical document accepts them.
    pub(crate) fn prepare(&mut self, rows: Vec<BufferBlock>) {
        self.retained_prefix = 0;
        self.pending = Some(Arc::new(rows));
    }

    /// Move a prepared body into the canonical document's splice.
    pub(crate) fn take_pending(&mut self) -> Option<Vec<BufferBlock>> {
        self.pending.take().map(Arc::unwrap_or_clone)
    }

    /// Keep a body available when its heading no longer exists in the document.
    pub(crate) fn detach(&mut self, rows: Vec<BufferBlock>) {
        self.published_count = 0;
        self.prepare(rows);
    }

    /// Record the published range and drop the pending rows.
    pub(crate) fn publish(&mut self, count: usize) {
        self.pending = None;
        self.retained_prefix = 0;
        self.published_count = count;
    }

    /// Copy just this body into a separate full-reflow capture.
    pub(crate) fn capture(
        &self,
        document: Option<&BufferDocument>,
        start: Option<usize>,
    ) -> Result<Vec<BufferBlock>> {
        if let Some(rows) = &self.pending {
            return Ok((**rows).clone());
        }
        if self.published_count == 0 {
            return Ok(Vec::new());
        }
        let document = document.context("published review body lost its document")?;
        let start = start.context("published review body lost its anchor")?;
        Ok(document
            .blocks(document.revision(), start..start + self.published_count)?
            .cloned()
            .collect())
    }
}
