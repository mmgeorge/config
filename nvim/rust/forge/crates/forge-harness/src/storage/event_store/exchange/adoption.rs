use std::{collections::BTreeMap, path::Path};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::{
    exchange::{Exchange, ExchangeNode, HistoryDisposition},
    input::SteeringTransfer,
    provider::SessionId,
    storage::SqliteStore,
};

use super::super::{authored_prompt, steering};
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
            let authored_id = message
                .prompt_id()
                .context("selected steer has no authored prompt")?;
            let authored = authored_prompt::load(&transaction, &session, authored_id)?
                .context("selected steer has no prompt in its owning session")?;
            let workspace: String = transaction.query_row(
                "SELECT workspace_path FROM session WHERE id = ?1",
                [owner.session_id],
                |row| row.get(0),
            )?;
            let selection = message
                .attachments
                .iter()
                .cloned()
                .map(serde_json::from_value)
                .collect::<serde_json::Result<_>>()?;
            let attachments =
                crate::attachment::resolve_selections(Path::new(&workspace), selection)?;
            ensure!(
                message.is_pending_steering()
                    && prompt.submission_id.is_none()
                    && prompt.text == message.text
                    && prompt.adopted_attachments.as_deref() == Some(attachments.as_slice()),
                "steering queue changed before transfer"
            );
            let display_id = if authored.text == prompt.text {
                authored_id
            } else {
                authored_prompt::insert(
                    &transaction,
                    &session,
                    Path::new(&workspace),
                    &crate::attachment::PromptDraft {
                        text: prompt.text.clone(),
                        attachments: attachments.into_iter().map(Into::into).collect(),
                    },
                    authored_prompt::RecallEligibility::DisplayCopy,
                )?
            };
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
                authored_id,
                display_id,
            )?;
        }

        for (id, message) in selected {
            let prompt = exchange
                .input_node(id)
                .context("selected steering has no exchange row")?;
            ensure!(
                message.submission_id() == prompt.submission_id.as_ref().map(|id| id.as_str())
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
