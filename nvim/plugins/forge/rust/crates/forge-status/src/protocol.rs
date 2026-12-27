use forge_buffer::{
    block::TextPosition,
    identity::{BlockId, DocumentId, DocumentRevision, InputSequence, TargetId, ViewId},
};
use forge_git::snapshot::{ChangeKind, LineStats, PathRecord, PathState};
use serde::{Deserialize, Serialize};
use thiserror::Error;

/// Reject invalid status inputs while preserving buffer identity validation failures.
#[derive(Debug, Error)]
pub enum StatusInputError {
    /// A buffer identity or counter violates its shared contract.
    #[error(transparent)]
    Contract(#[from] forge_buffer::ContractError),
    /// The action name is empty.
    #[error("invalid status action")]
    InvalidAction,
}

use crate::{StatusSection, context::StatusContext};

#[derive(Clone, Debug, PartialEq, Serialize)]
/// Complete status inventory. Lua projects headers independently of native diff bodies.
pub struct StatusSnapshot {
    /// Whether collapsed headers accept cursor-driven statistics requests.
    pub cursor_counts: bool,
    pub document: DocumentId,
    pub revision: DocumentRevision,
    pub view: StatusView,
    pub diff_view: forge_diff_view::view::DiffViewOptions,
    pub head: StatusHead,
    pub(crate) context: Option<StatusContext>,
    pub section: Vec<StatusSectionRecord>,
    pub file: Vec<StatusFile>,
    pub pending: Vec<u64>,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum StatusView {
    Status,
    Local {
        path: String,
    },
    Comparison {
        title: String,
        path: Option<String>,
        worktree: bool,
    },
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct StatusHead {
    /// Identify the target checkout separately from the branch comparison base.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub checkout: Option<String>,
    pub(crate) state: &'static str,
    pub(crate) reference: Option<String>,
    pub object: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct StatusSectionRecord {
    pub kind: StatusSection,
    pub file: Vec<u64>,
}

/// Replace a contiguous membership range in base-revision section coordinates.
#[derive(Clone, Debug, Serialize)]
pub struct SectionEdit {
    pub kind: StatusSection,
    pub start: usize,
    pub removed: usize,
    pub file: Vec<u64>,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct StatusFile {
    pub(crate) header: Vec<forge_buffer::block::TextChunk>,
    pub id: u64,
    pub section: StatusSection,
    pub change: &'static str,
    pub path: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) origin: Option<String>,
    pub(crate) untracked: bool,
    pub stats: LineStats,
    pub generation: u64,
}

impl StatusFile {
    /// Build a wire heading from the current file or a captured before-image.
    pub(crate) fn from_record(
        id: u64,
        generation: u64,
        section: StatusSection,
        record: &PathRecord,
    ) -> Self {
        let untracked = matches!(record.state, PathState::Untracked);
        let kind = if untracked {
            ChangeKind::Added
        } else if section == StatusSection::Staged {
            record.staged
        } else {
            record.unstaged
        };
        use forge_diff_view::file_header::FileChange;
        let change = match kind {
            ChangeKind::Added => FileChange::Added,
            ChangeKind::Deleted => FileChange::Deleted,
            ChangeKind::Renamed => FileChange::Renamed,
            ChangeKind::Copied => FileChange::Copied,
            ChangeKind::Unmerged => FileChange::Conflicted,
            _ => FileChange::Modified,
        };
        let stats = if section == StatusSection::Staged {
            record.staged_stats
        } else {
            record.unstaged_stats
        };
        let origin = match &record.state {
            PathState::Tracked {
                relocation: Some(relocation),
                ..
            } => Some(relocation.origin.display_label().replace(['\n', '\r'], " ")),
            _ => None,
        };
        let path = record.path.display_label().replace(['\n', '\r'], " ");
        use forge_diff_view::file_header::FileSummary;
        let summary = match stats {
            LineStats::Exact { added, deleted } => FileSummary::Lines { added, deleted },
            LineStats::Lfs => FileSummary::Lfs,
            _ if untracked => FileSummary::New,
            _ => FileSummary::None,
        };
        StatusFile {
            header: change.header(&path, summary),
            id,
            section,
            change: change.name(),
            path,
            origin,
            untracked,
            stats,
            generation,
        }
    }
}

/// Identify one displayed comparison, independently of unrelated inventory changes.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CountTarget {
    /// Document-local file handle.
    pub id: u64,
    /// Source generation captured when the header was displayed.
    pub generation: u64,
}

/// Display-only counts. Reading a page does not advance the inventory revision.
#[derive(Debug, Serialize)]
pub struct FileCount {
    #[serde(flatten)]
    pub target: CountTarget,
    pub stats: LineStats,
    /// Highlighted line count or storage label.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub suffix: Option<Vec<forge_buffer::block::TextChunk>>,
}

/// Keep a heading when it has a matching edit, a notice, or indeterminate evidence.
#[derive(Debug, Serialize)]
pub struct FileMatch {
    #[serde(flatten)]
    pub(crate) target: CountTarget,
    pub matches: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diagnostic: Option<String>,
}

#[derive(Clone, Debug, Serialize)]
/// Contiguous inventory change. Body revisions advance independently of this revision.
pub struct StatusDelta {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    pub(crate) document: DocumentId,
    pub base: DocumentRevision,
    pub next: DocumentRevision,
    pub removed: Vec<u64>,
    /// Reuse a retired heading for a fresh generation-one handle on the opposite side.
    /// Each tuple contains the base handle, new handle and destination section.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub moved: Vec<(u64, u64, StatusSection)>,
    pub file: Vec<StatusFile>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub section_edit: Vec<SectionEdit>,
    pub(crate) pending: Vec<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub head: Option<StatusHead>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub context: Option<StatusContext>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
/// Captured action with native identities instead of Lua header layout coordinates.
pub struct StatusInput {
    pub document: DocumentId,
    pub revision: DocumentRevision,
    pub view: ViewId,
    pub sequence: InputSequence,
    pub action: String,
    pub location: StatusLocation,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum StatusLocation {
    Boundary {
        after_files: bool,
    },
    File {
        id: u64,
    },
    Section {
        section: StatusSection,
    },
    Context {
        role: String,
    },
    Body {
        file: u64,
        generation: u64,
        revision: DocumentRevision,
        block: BlockId,
        position: TextPosition,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        target: Option<TargetId>,
    },
}

/// Identify the editor input that first published a predicted change.
#[derive(Clone, Debug, Serialize)]
pub struct StatusOrigin {
    pub(crate) view: ViewId,
    pub sequence: InputSequence,
}

impl StatusInput {
    pub fn validate(&self) -> std::result::Result<(), StatusInputError> {
        self.document.validate()?;
        self.revision.validate()?;
        self.view.validate()?;
        self.sequence.validate()?;
        if self.action.is_empty() {
            return Err(StatusInputError::InvalidAction);
        }
        Ok(())
    }

    pub(crate) fn position(&self) -> TextPosition {
        match &self.location {
            StatusLocation::Body { position, .. } => *position,
            _ => TextPosition { row: 0, column: 0 },
        }
    }
}

#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StatusSelection {
    pub target: Vec<StatusLocation>,
}

pub(crate) fn file_target(id: u64) -> TargetId {
    TargetId(format!("file:{id}"))
}
