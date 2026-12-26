use serde::{Deserialize, Serialize};

/// Limit automatic task turns and count consecutive turns without progress.
///
/// Stop scheduling inputs when either limit is reached.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnBudget {
    pub turn_count: u32,
    pub max_turn_count: u32,
    pub consecutive_no_progress: u8,
    pub max_consecutive_no_progress: u8,
}

impl TurnBudget {
    /// Set the total turn and no-progress limits.
    pub(crate) fn new(max_turn_count: u32, max_consecutive_no_progress: u8) -> Self {
        Self {
            turn_count: 0,
            max_turn_count,
            consecutive_no_progress: 0,
            max_consecutive_no_progress,
        }
    }

    /// Account for one closed exchange and report whether another exchange remains available.
    pub(crate) fn record_turn(&mut self, progress: bool) -> bool {
        self.turn_count = self.turn_count.saturating_add(1);
        if progress {
            self.consecutive_no_progress = 0;
        } else {
            self.consecutive_no_progress = self.consecutive_no_progress.saturating_add(1);
        }
        !self.exhausted()
    }

    /// Check both limits before starting another turn.
    pub(crate) fn exhausted(&self) -> bool {
        self.turn_count >= self.max_turn_count
            || self.consecutive_no_progress >= self.max_consecutive_no_progress
    }

    /// Reset all consumed allowance while preserving configured limits.
    pub(crate) fn reset(&mut self) {
        self.turn_count = 0;
        self.consecutive_no_progress = 0;
    }

    /// Start a new progress interval after an external decision unblocks the loop.
    pub(crate) fn reset_no_progress(&mut self) {
        self.consecutive_no_progress = 0;
    }
}

impl Default for TurnBudget {
    fn default() -> Self {
        Self::new(20, 5)
    }
}
