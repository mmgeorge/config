//! Retain unsent steering selected for a live replacement.

use std::collections::HashMap;

use crate::error::{Context, Result, ensure};
use rusqlite::TransactionBehavior;

use crate::{
    exchange::{Exchange, ExchangeNode, HistoryDisposition},
    input::SteeringTransfer,
    provider::ProviderInput,
    storage::{
        SqliteStore,
        pending_messages::{self, PendingMessage},
    },
};

impl SqliteStore {
    /// Stage the exact unsent drafts while the input queue and writer lease are held.
    pub(in crate::storage) fn transfer_event_exchange_inputs(
        &mut self,
        exchange: &Exchange,
        transfer: SteeringTransfer<'_>,
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        ensure!(
            exchange.is_waiting()
                && exchange.disposition() == HistoryDisposition::Current
                && transfer.source_start <= exchange.source_node_count(),
            "steering transfer lost its parked exchange"
        );
        let mut selected = transfer
            .removed
            .iter()
            .map(|(_, message)| (message.id.as_str(), message))
            .collect::<HashMap<_, _>>();
        ensure!(
            selected.len() == transfer.removed.len(),
            "duplicate steering transfer identity"
        );

        // Save the newly adopted drafts in the order prepared by the exchange.
        let mut messages = Vec::new();
        for position in transfer.source_start..exchange.source_node_count() {
            let Some(ExchangeNode::ExchangeInput { prompt }) = exchange.source_node(position)
            else {
                crate::error::bail!("steering transfer staged unrelated source content");
            };
            let message = selected
                .remove(prompt.id.as_str())
                .context("staged steering has no selected queue row")?;
            let attachments = prompt
                .adopted_attachments
                .as_ref()
                .context("adopted steer lost its attachments")?;
            ensure!(
                message.is_pending_steering()
                    && message.prompt_id().is_some()
                    && message.text == prompt.text
                    && prompt.submission_id.is_none(),
                "selected steering changed before transfer"
            );
            let input = ProviderInput::from_message(message).with_attachments(attachments.clone());
            messages.push(PendingMessage::prepare_steering(
                message.id.clone(),
                exchange.session_id.clone(),
                &input,
                &exchange.id,
            )?);
        }
        for (id, message) in selected {
            let prompt = exchange
                .input_node(id)
                .context("selected steering has no exchange row")?;
            ensure!(
                message.text == prompt.text
                    && message.submission_id()
                        == prompt.submission_id.as_ref().map(|id| id.as_str()),
                "selected steering changed before transfer"
            );
        }

        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for message in &messages {
            pending_messages::admit_view_input(
                &transaction,
                &message.recipient_session_id,
                &message.id,
            )?;
            pending_messages::ensure_pending(&transaction, message)?;
        }
        transaction.commit()?;
        for message in messages {
            writer.publish_pending(message);
        }
        Ok(())
    }
}
