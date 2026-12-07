use std::{collections::BTreeMap, path::Path};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ExchangeId, SubmissionId};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::{
    exchange::{
        Exchange, ExchangeInput, ExchangeNode, HistoryDisposition,
        command::{InputId, QueuedModelSettings},
    },
    input::{InputDelivery, InputMessage, SteeringTransfer},
    provider::{SessionId, ThreadOwner, submission::SubmissionState},
    storage::SqliteStore,
};

use super::super::{
    content,
    prompt::{self, PromptKey, State, Transition},
    steering,
};
use super::{ExchangeOwner, hydrate};

impl SqliteStore {
    /// Verify the parked projection against the current indexed source prefix.
    pub(in crate::storage) fn event_parked_steering_predecessor_matches(
        &self,
        exchange: &Exchange,
    ) -> Result<bool> {
        self.read_snapshot(|| {
            matches_parked(
                &self.connection,
                &self.data_root,
                exchange,
                exchange.source_node_count(),
            )
        })
    }

    /// Remove exact unsent rows and introduce them under their parked exchange atomically.
    pub(in crate::storage) fn transfer_event_exchange_inputs(
        &mut self,
        exchange: &Exchange,
        transfer: SteeringTransfer<'_>,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let root = &self.data_root;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            matches_parked(&transaction, root, exchange, transfer.source_start)?,
            "steering transfer disagrees with the durable exchange predecessor"
        );
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let session = SessionId::from(owner.session_id);
        let exchange_id = ExchangeId::from(owner.exchange_id);
        let mut selected: BTreeMap<_, _> = transfer
            .removed
            .iter()
            .map(|(_, message)| (message.id.as_str(), message))
            .collect();
        ensure!(
            selected.len() == transfer.removed.len(),
            "duplicate steering transfer identity"
        );

        for position in transfer.source_start..exchange.source_node_count() {
            let Some(ExchangeNode::ExchangeInput { prompt }) = exchange.source_node(position)
            else {
                anyhow::bail!("steering transfer staged unrelated source content");
            };
            let message = selected
                .remove(prompt.id.as_str())
                .context("staged steering has no selected queue row")?;
            let id = InputId::new(&message.id)?;
            let key = PromptKey {
                session_id: &session,
                id: &id,
            };
            let authored_stream = verify_prompt(&transaction, root, &key, message, prompt)?;
            let discarded = message
                .submission_id()
                .map(SubmissionId::try_from)
                .transpose()?;
            if let Some(receipt) = &discarded {
                let record = Self::event_prompt_receipt(root, receipt)?;
                ensure!(
                    record.request.owner()? == ThreadOwner::root(owner.session_id)
                        && record.input_message_id.as_deref() == Some(id.as_str())
                        && record.steering_target().is_none_or(|(scope, _)| {
                            exchange
                                .turn
                                .last()
                                .is_some_and(|turn| &turn.provider().scope == scope)
                        })
                        && matches!(record.delivery, SubmissionState::Cancelled),
                    "steering transfer has no retired attempt for this prompt"
                );
            }
            key.transition(
                &transaction,
                Transition::Adopt {
                    exchange_id: &exchange_id,
                    discarded: discarded.as_ref(),
                },
            )?;
            let latest = exchange
                .turn
                .last()
                .map(|turn| turn.provider().scope.turn_id.as_str());
            steering::retain_adoption(
                &transaction,
                owner,
                latest,
                prompt,
                transfer.operation_id,
                authored_stream.as_deref(),
            )?;
        }

        for (id, message) in selected {
            let prompt = exchange
                .input_node(id)
                .context("selected steering has no exchange row")?;
            let id = InputId::new(id)?;
            let saved = PromptKey {
                session_id: &session,
                id: &id,
            }
            .get(&transaction)?
            .context("selected steering has no retained queue identity")?;
            let exact_phase = match &prompt.submission_id {
                Some(receipt) => {
                    saved.state == State::Accepted
                        && saved
                            .delivery()
                            .and_then(|delivery| delivery.receipt.as_ref())
                            == Some(receipt)
                        && message.submission_id() == Some(receipt.as_str())
                }
                None => saved.state == State::Removed && prompt.adopted_attachments.is_some(),
            };
            ensure!(
                exact_phase
                    && saved.exchange_id.as_ref() == Some(&exchange_id)
                    && prompt.text == message.text
                    && steering::original_row(&transaction, owner, prompt, true)?,
                "selected steering has no matching durable exchange row"
            );
        }
        transaction.commit()?;
        Ok(())
    }
}

fn matches_parked(
    connection: &Connection,
    root: &Path,
    exchange: &Exchange,
    source_start: usize,
) -> Result<bool> {
    if !exchange.is_parked()
        || exchange.disposition() != HistoryDisposition::Current
        || source_start > exchange.source_node_count()
    {
        return Ok(false);
    }
    let Some(retained) =
        hydrate::load_through(connection, &exchange.id, Some(root), true, i64::MAX)?
    else {
        return Ok(false);
    };
    let retained_turn = retained.turn.last().map(|turn| &turn.provider().scope);
    let preceding_turn = exchange.turn.last().map(|turn| &turn.provider().scope);
    let tail = |exchange: &Exchange| {
        source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(|node| node.id().to_owned())
    };
    let unresolved: bool = connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM session_event AS request
         WHERE request.session_id = ?1 AND request.exchange_id = ?2 AND request.kind = 'turn_requested'
           AND NOT EXISTS (SELECT 1 FROM session_event AS finish
             WHERE finish.turn_id = request.turn_id AND finish.kind = 'turn_finished'))",
        params![exchange.session_id, exchange.id], |row| row.get(0),
    )?;
    Ok(retained.is_parked()
        && retained.disposition() == HistoryDisposition::Current
        && retained.session_id == exchange.session_id
        && retained.agent_id == exchange.agent_id
        && retained.ordinal == exchange.ordinal
        && retained.clock == exchange.clock
        && retained.collection == exchange.collection
        && retained.cancellation_requested == exchange.cancellation_requested
        && retained_turn == preceding_turn
        && !unresolved
        && retained.source_node_count() == source_start
        && tail(&retained) == tail(exchange))
}

fn verify_prompt(
    connection: &Connection,
    root: &Path,
    key: &PromptKey<'_>,
    message: &InputMessage,
    adoption: &ExchangeInput,
) -> Result<Option<String>> {
    let prompt = key
        .get(connection)?
        .context("selected steer has no durable prompt")?;
    let draft = prompt.delivery_draft(connection)?;
    let submission = prompt
        .submission()
        .context("selected steer has no submission")?;
    ensure!(
        message.is_pending_steering()
            && adoption.submission_id.is_none()
            && adoption.text == message.text
            && draft.text == message.text
            && prompt.intent.as_ref() == Some(&message.intent)
            && submission.config.as_ref().map(QueuedModelSettings::encode) == message.config
            && submission.turn.as_deref() == message.turn()
            && (prompt.state != State::Sending || message.delivery() == InputDelivery::Delivering),
        "steering queue changed before transfer"
    );
    let attachments = prompt::adoption_attachments(connection, Some(root), draft.attachments)?;
    ensure!(
        adoption.adopted_attachments.as_deref() == Some(attachments.as_slice()),
        "steering attachment changed before transfer"
    );
    Ok(prompt.authored_delivery_stream().map(str::to_owned))
}
