//! Recorded conversation state and checked edits shared by live and saved exchanges.

pub mod agent;
pub mod approval;
pub mod change;
pub mod checks;
pub mod discussion;
mod file_change;
pub mod input;
mod interval_coverage;
pub mod lifecycle;
pub mod node;
pub mod question;
pub mod source_sequence;
pub mod state;
pub mod task;
#[cfg(any(test, feature = "test-fixtures"))]
pub mod test_support;
pub mod timeline;
pub use file_change::{FileChangeReservation, HostFileChange};
pub use node::*;
pub use source_sequence::SourceSequence;
pub use state::*;
pub mod metrics;
pub mod tool_duration;
pub mod turn;

mod active;
mod change_result;
pub mod content;
mod history;
mod message;
mod observation;
mod record;
mod thought;
mod tool;
mod turn_edit;

pub use active::RunningTurn;
pub use change_result::{CheckpointComparison, ExchangeChangeResult};
pub use content::{Commentary, CommentarySource, CommentaryTools, ExchangeEntry, ToolUndo};
pub use history::ConversationSection;
pub use lifecycle::{ExchangeClock, ExchangePhase, ExchangeQuestion, ToolClock};
pub use metrics::{
    ExchangeMetrics, ThreadUsageBaseline, ToolTiming, UsageBreakdown, UsageCompletion,
    UsageMutation, UserWait, WaitBlockerState,
};
pub use observation::{ExchangeChange, ExchangeEdit, MessageChange, NativeInputChange, ToolEdit};
pub use record::*;
pub use task::{ExchangeOpening, TaskStart};
pub use thought::{CommentaryView, EntryPart, ExchangeContentView, ThoughtCall, ThoughtGroup};
use turn::ToolCall;

/// Extend a resident message using its original native identity.
#[derive(Debug)]
pub struct MessageAppend {
    pub turn: forge_provider_api::TurnAddress,
    pub item: forge_provider_api::ItemId,
    pub offset: usize,
    pub sequence: u64,
    pub text: String,
    pub may_change_input_ownership: bool,
}

#[derive(Clone, Copy, Debug, Default)]
/// In-memory totals derived from commentary-owned tool state transitions.
pub struct ToolCounter {
    pub total: usize,
    pub completed: usize,
    pub running: usize,
    pub failed: usize,
    /// Calls a permission decision refused before they ran.
    pub denied: usize,
}

impl ToolCounter {
    pub fn contribution(tool: &ToolCall) -> Self {
        Self {
            total: 1,
            failed: usize::from(tool.failed),
            completed: usize::from(
                tool.state() == crate::turn::ToolState::Completed && !tool.failed,
            ),
            running: usize::from(tool.state() == crate::turn::ToolState::Running),
            denied: usize::from(tool.state() == crate::turn::ToolState::Denied),
        }
    }

    pub fn add(&mut self, contribution: Self) {
        self.total += contribution.total;
        self.failed += contribution.failed;
        self.completed += contribution.completed;
        self.running += contribution.running;
        self.denied += contribution.denied;
    }

    pub fn replace(&mut self, old: Self, new: Self) {
        self.total -= old.total;
        self.failed -= old.failed;
        self.completed -= old.completed;
        self.running -= old.running;
        self.denied -= old.denied;
        self.add(new);
    }
}

/// Keep the fitted record and exact source boundary fixed across launch retries.
#[derive(serde::Serialize, serde::Deserialize)]
pub struct ManagedSpawnHistory {
    pub through_session_id: String,
    pub through_exchange_id: i64,
    pub handoff: forge_provider_api::forge::Handoff,
}

pub mod error;
pub use error::ExchangeError;
