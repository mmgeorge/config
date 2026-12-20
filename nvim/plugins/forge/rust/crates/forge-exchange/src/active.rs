//! Validate the current turn before assigning a thread measurement.

use super::Exchange;
use forge_provider_api::{InvocationScope, ThreadId};

/// A checked borrow of the last admitted turn for thread-scoped accounting.
pub struct RunningTurn<'a> {
    pub(super) record: &'a mut Exchange,
    pub(super) position: usize,
}

impl<'a> RunningTurn<'a> {
    pub fn current(
        record: &'a mut Exchange,
        scope: &InvocationScope,
        thread: &ThreadId,
    ) -> Option<Self> {
        let position = record.turn.len().checked_sub(1)?;
        let turn = &record.turn[position];
        let address = turn.provider();
        if record.is_finished()
            || record.cancellation_requested
            || turn.state() != crate::turn::TurnState::Running
            || &address.scope != scope
            || &address.thread_id != thread
        {
            return None;
        }
        Some(Self { record, position })
    }
}
