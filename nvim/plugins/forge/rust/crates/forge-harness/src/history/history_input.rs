use crate::error::{Result, ensure};

use crate::session::{AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeResumePredecessor};

use super::SqliteStore;

impl SqliteStore {
    /// Commit a nonstructural resume and its restarted steering receipts together.
    pub(crate) fn save_resumed_exchange(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        use crate::session::ExchangeState;

        ensure!(
            exchange.state() == ExchangeState::Running && exchange.elicitation().is_none(),
            "addressed resume requires an open exchange without elicitation"
        );
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.save_event_exchange_resume(exchange, previous)
    }

    /// Commit an accepted input before applying its prepared placement in memory.
    pub(crate) fn save_addressed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        edit: AcceptedInputSourceEdit<'_>,
        now_ms: i64,
    ) -> Result<()> {
        let display_at_ms = match edit {
            AcceptedInputSourceEdit::Replace {
                anchor,
                destination: None,
            } => exchange
                .message_for_node(anchor.node)
                .map_or(now_ms, forge_exchange::turn::Message::opened_at_ms),
            AcceptedInputSourceEdit::Insert(_) | AcceptedInputSourceEdit::Replace { .. } => now_ms,
        };
        self.save_indexed_input_acceptance(exchange, scope, receipt, prompt, display_at_ms)
    }

    /// Commit the accepted input and retire its exact pending send together.
    pub(crate) fn save_indexed_input_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prompt: &ExchangeInput,
        now_ms: i64,
    ) -> Result<()> {
        use crate::session::provider::ScopeOwner;

        let owner = scope.owner();
        ensure!(
            scope.exchange_id.as_str() == exchange.id
                && owner.session_id().as_str() == exchange.session_id
                && owner.agent_id().as_str() == exchange.agent_id,
            "accepted input crosses original ownership"
        );
        ensure!(
            prompt.submission_id.as_ref() == Some(receipt),
            "acceptance belongs to another receipt"
        );
        let record = Self::event_prompt_receipt(&self.data_root, receipt)?;
        let writer = self.writer()?;
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::event_store::retain_accepted_steering(
                        transaction,
                        scope,
                        &record,
                        &prompt.id,
                        prompt.consumption.is_consumed(),
                        now_ms,
                    )?;
                    transaction.remove_pending(&exchange.session_id, &prompt.id)
                },
            )
            .map_err(crate::HarnessError::from)
    }
}
