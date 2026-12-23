use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};

use crate::session::{Exchange, MessageChange};
use forge_exchange::turn::{MessageKind, MessageState};

use super::SqliteStore;
use std::collections::BTreeMap;

use forge_history::{identity::row_id, state_code::StateCode};
use rusqlite::{OptionalExtension, params};

impl SqliteStore {
    /// Read the Git revisions pinned by the response writer for this display block.
    pub(crate) fn diff_revisions(
        &self,
        exchange: &str,
        block: &str,
    ) -> Result<BTreeMap<String, String>> {
        let (exchange, stream) = response_address(exchange, block)?;
        let revisions = self
            .connection
            .query_row(
                "SELECT json_extract(content_json, '$.diff_revisions') FROM exchange_text
             WHERE exchange_id = ?1 AND stream_id = ?2 AND state = ?3",
                params![exchange, stream, StateCode(MessageState::Completed)],
                |row| row.get::<_, Option<String>>(0),
            )
            .optional()?
            .flatten();
        Ok(revisions
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?
            .unwrap_or_default())
    }

    /// Stage a message update in memory during a live exchange without committing to SQLite.
    ///
    /// Correlated native user echoes still confirm carried/accepted steering in memory and
    /// queue deferred `steer` rows for the single settlement transaction.
    pub(crate) fn stage_message_in_memory(
        &mut self,
        source: &Exchange,
        edit: &MessageChange,
        pending: Option<&super::pending_messages::PendingInbox>,
    ) -> Result<()> {
        let update = &edit.update;
        if update
            .append()
            .is_some_and(|append| !append.may_change_input_ownership)
        {
            return Ok(());
        }
        let (turn, item) = update.address();
        let message = source
            .turn_by_address(turn)
            .and_then(|owner| owner.provider_message(item))
            .context("accepted message lost its original owner")?;
        if let Some(receipt) = message.submission_id() {
            use crate::session::provider::ScopeOwner;
            let empty = Default::default();
            let placement = edit.input.as_ref().map_or(&empty, |input| &input.edit);
            ensure!(
                message.kind() == MessageKind::User,
                "native input changed message kind"
            );
            let record = Self::event_prompt_receipt(&self.data_root, receipt)?;
            ensure!(
                record.request.owner()? == turn.scope.owner()
                    && record
                        .steering_target()
                        .is_none_or(|(scope, _)| scope == &turn.scope),
                "native input echo belongs to another invocation owner"
            );
            let consumed = matches!(
                &placement.source,
                Some(
                    crate::session::NativeInputSourceEdit::Append { .. }
                        | crate::session::NativeInputSourceEdit::MoveConsumed { .. }
                )
            );
            let now_ms = SystemClock.now_ms();
            for id in &placement.restarted {
                ensure!(
                    record
                        .request
                        .input
                        .turn()
                        .restarted_steering_ids()
                        .any(|value| value == id),
                    "native input confirmed someone else's carried steer"
                );
                let row = source
                    .input_node(id)
                    .context("replacement lost its carried steer")?;
                if row.submission_id.is_some() {
                    continue;
                }
                if let Some(queued) = pending.and_then(|inbox| inbox.get(id)) {
                    let (input, src) = queued.decode()?.into_input_and_source()?;
                    ensure!(
                        matches!(src, super::pending_messages::PendingSource::Steering { exchange_id } if exchange_id == source.id),
                        "replacement carries a pending steer from another exchange"
                    );
                    let prompt = input
                        .authored_prompt_id()
                        .context("adopted steer has no authored prompt")?;
                    self.pending_settlements
                        .entry(source.id.clone())
                        .or_default()
                        .steers
                        .push(super::event_store::DeferredSteerRow {
                            turn_id: turn.scope.turn_id.as_str().to_owned(),
                            prompt_id: prompt,
                            input_id: id.clone(),
                            submission_id: Some(receipt.as_str().to_owned()),
                            consumption_observed: true,
                            display_at_ms: now_ms,
                        });
                }
                if let Some(inbox) = pending {
                    inbox.remove(id);
                }
            }
            if let Some(input_id) = record.input_message_id.as_deref().filter(|_| {
                consumed && record.task_receipt.is_none() && record.steering_target().is_some()
            }) {
                if let Some(crate::session::NativeInputSourceEdit::MoveConsumed { id, .. }) =
                    &placement.source
                {
                    ensure!(input_id == id, "native input moved an unrelated prompt");
                }
                if let Some(prompt) = record.authored_prompt() {
                    self.pending_settlements
                        .entry(source.id.clone())
                        .or_default()
                        .steers
                        .push(super::event_store::DeferredSteerRow {
                            turn_id: turn.scope.turn_id.as_str().to_owned(),
                            prompt_id: prompt,
                            input_id: input_id.to_owned(),
                            submission_id: Some(record.id.clone()),
                            consumption_observed: true,
                            display_at_ms: message.opened_at_ms(),
                        });
                }
                if let Some(inbox) = pending {
                    inbox.remove(input_id);
                }
            }
        }
        Ok(())
    }
}

/// Resolve the message stream identifier shared by live message nodes and indexed history.
pub(crate) fn response_stream_id(block: &str) -> Result<String> {
    let (turn, item) = block
        .split_once(":content:")
        .context("invalid response address")?;
    let stream = forge_history::message::entity::stream_id(item);
    ensure!(
        forge_history::message::display_address(&stream) == Some((turn, item)),
        "response block does not address a message stream"
    );
    Ok(stream)
}

/// Use the body stream shared by live message nodes and indexed history.
fn response_address(exchange: &str, block: &str) -> Result<(i64, String)> {
    Ok((row_id(exchange)?, response_stream_id(block)?))
}
