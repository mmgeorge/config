//! Write accepted user steering under its original prompt and invocation.

use crate::error::Result;
use forge_history::{steering, turn::TurnKey};
use forge_provider_api::SubmissionId;

use super::{DeferredSteerRow, HistoryStore, PromptId};

impl HistoryStore {
    /// Save the accepted input and retire its pending row in one transaction.
    pub(crate) fn save_accepted_input(
        &mut self,
        turn: TurnKey<'_>,
        input_id: &str,
        authored_prompt: Option<PromptId>,
        submission: &SubmissionId,
        consumed: bool,
        display_at_ms: i64,
    ) -> Result<()> {
        self.writer()?
            .commit_session(turn.session_id, |transaction| {
                if let Some(prompt) = authored_prompt {
                    steering::retain_row(
                        transaction,
                        turn,
                        prompt,
                        input_id,
                        Some(submission.as_str()),
                        consumed,
                        display_at_ms,
                    )?;
                }
                transaction.remove_pending(turn.session_id, input_id)
            })
            .map_err(crate::HarnessError::from)
    }

    /// Retain a consumed steer for exchange settlement.
    pub(crate) fn stage_steer(&mut self, exchange_id: &str, steer: DeferredSteerRow) {
        self.pending_settlements
            .entry(exchange_id.to_owned())
            .or_default()
            .steers
            .push(steer);
    }

    /// Retain steering accepted at a turn boundary for exchange settlement.
    pub(crate) fn stage_steers(&mut self, exchange_id: &str, steers: Vec<DeferredSteerRow>) {
        if !steers.is_empty() {
            self.pending_settlements
                .entry(exchange_id.to_owned())
                .or_default()
                .steers
                .extend(steers);
        }
    }
}
