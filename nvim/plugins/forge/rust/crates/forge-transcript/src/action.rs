//! Actions available from a transcript row and the sources they capture.
use std::sync::Arc;

use forge_exchange::metrics::LivePlanChanges;
use forge_history::{
    checkpoint::IndexedCheckpointDiff,
    question::display::HistoricalQuestion,
    timeline::diff::SavedDiff,
};
use serde::Serialize;

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TranscriptAction {
    Question {
        question_set_id: String,
    },
    #[serde(skip)]
    SavedQuestion {
        exchange_id: i64,
        question_set_id: String,
    },
    HistoricalQuestions {
        question_set_id: String,
        questions: Vec<HistoricalQuestion>,
    },
    Tool {
        call_id: super::identity::DisplayId,
    },
    Diff {
        #[serde(skip)]
        source: DiffSource,
        #[serde(skip)]
        syntax: bool,
    },
    File {
        path: String,
        line: usize,
        #[serde(skip_serializing_if = "Option::is_none")]
        column: Option<usize>,
    },
    Declaration {
        plan_id: String,
        revision: u32,
        path: String,
        baseline: bool,
        document: bool,
        line: usize,
    },
    Plan {
        plan_id: String,
        revision: Option<u32>,
    },
    /// Open the reviewed revision at the saved comment or a specific discussion message.
    PlanReview {
        plan_id: String,
        revision: u32,
        #[serde(skip_serializing_if = "Option::is_none")]
        annotation_id: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        thread_id: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        reply_index: Option<u32>,
    },
    Agent {
        run_id: String,
    },
    AgentExchange {
        session_id: String,
        exchange_id: String,
    },
    Session {
        session_id: String,
    },
    Url {
        url: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        column: Option<usize>,
    },
    /// Resolve the captured transcript column when the editor activates a verified row.
    #[serde(skip)]
    SourceLine {
        url: String,
        prefix: usize,
    },
    /// Confirm and apply a reply's verified replacement to the captured source.
    Suggestion {
        /// Captured lines, replaced span, and replacement text.
        edit: forge_markdown::suggestion::SuggestionEdit,
    },
}

impl TranscriptAction {
    /// Borrow the saved source when this action opens a comparison.
    pub fn diff_source(&self) -> Option<&DiffSource> {
        match self {
            Self::Diff { source, .. } => Some(source),
            _ => None,
        }
    }
}


/// Immutable source of an expandable transcript comparison.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DiffSource {
    /// Inline patch and any saved workspace boundaries that can substantiate it.
    Patch {
        /// Captured patch text.
        text: Arc<String>,
        /// Original before and after records, when available.
        checkpoint: Option<SavedCheckpoint>,
    },
    /// Comparison rebuilt from the two checkpoints of an indexed exchange.
    Checkpoint(IndexedCheckpointDiff),
    /// Comparison loaded from pinned tool, exchange or review records.
    Saved(SavedDiff),
    /// Plan operations captured from the live exchange.
    LivePlanEdits(LivePlanChanges),
}

/// Saved workspace boundaries attached to an inline patch.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SavedCheckpoint {
    /// Session that owns both retained checkpoints.
    pub session_id: String,
    /// Initial checkpoint ID.
    pub before: String,
    /// Closing checkpoint ID.
    pub after: String,
}
