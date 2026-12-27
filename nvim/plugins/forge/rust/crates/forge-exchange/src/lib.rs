//! Recorded conversation state and checked edits shared by live and saved
//! exchanges.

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
pub mod notice_text;
pub mod question;
pub(crate) mod source_sequence;
pub mod state;
pub mod task;
#[cfg(any(test, feature = "test-fixtures"))]
pub mod test_support;
pub mod timeline;
pub(crate) use source_sequence::SourceSequence;
pub use {
  file_change::{FileChangeReservation, HostFileChange},
  node::*,
  state::*,
};
pub mod metrics;
pub mod tool_duration;
pub mod turn;

mod change_result;
pub mod content;
mod exchange;
mod exchange_edit;
mod message;
mod thought;
mod tool;

use turn::ToolCall;
pub use {
  change_result::{CheckpointComparison, ExchangeChangeResult},
  content::{Commentary, CommentarySource, CommentaryTools, ExchangeEntry},
  exchange::*,
  exchange_edit::{ExchangeChange, ExchangeEdit, ToolEdit, ToolOutputAppend},
  lifecycle::{ExchangeClock, ExchangePhase, ToolClock},
  metrics::{ExchangeMetrics, ThreadUsageBaseline, UsageBreakdown},
  task::TaskStart,
  thought::{CommentaryView, EntryPart, ExchangeContentView, ThoughtCall, ThoughtGroup},
};
pub(crate) use {exchange_edit::ToolLifecycleUpdate, metrics::TurnUsageUpdate};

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
      completed: usize::from(tool.state() == crate::turn::ToolState::Completed && !tool.failed),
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

pub mod error;
pub use error::ExchangeError;
