use crate::error::{Context, Result, ensure};

use crate::exchange::{Exchange, MessageChange, MessageUpdate};
use crate::turn::{MessageKind, MessageState};

use super::SqliteStore;
use std::collections::BTreeMap;

use forge_harness_storage::{identity::row_id, state_code::StateCode};
use rusqlite::{OptionalExtension, params};

impl SqliteStore {
    /// Record resolved Git revisions alongside the completed message's native content.
    pub(crate) fn save_diff_revisions(
        root: &std::path::Path,
        exchange: &str,
        block: &str,
        revisions: BTreeMap<String, String>,
    ) -> Result<()> {
        let (exchange, stream) = response_address(exchange, block)?;
        let revisions = serde_json::to_string(&revisions)?;
        super::writer::HistoryWriter::for_root(root)?.commit(move |connection| {
            let recorded = connection.execute(
                "UPDATE exchange_text
                 SET content_json = json_insert(content_json, '$.diff_revisions', json(?3))
                 WHERE exchange_id = ?1 AND stream_id = ?2 AND state = ?4",
                params![
                    exchange,
                    stream,
                    revisions,
                    StateCode(MessageState::Completed)
                ],
            )?;
            forge_harness_storage::ensure!(recorded == 1, "linked diff has no completed response");
            Ok(())
        })?;
        Ok(())
    }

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

    /// Commit a correlated echo with its input, keeping ordinary stream deltas resident.
    pub(crate) fn save_message(&mut self, source: &Exchange, edit: &MessageChange) -> Result<()> {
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
        if message.submission_id().is_some() {
            let placement = edit.input.as_ref().map(|input| &input.edit);
            let empty = Default::default();
            ensure!(
                self.save_addressed_native_input(
                    source,
                    Some((update, placement.unwrap_or(&empty)))
                )?,
                "native message lost its submission receipt"
            );
            return Ok(());
        }
        if matches!(update, MessageUpdate::Appended(_))
            || (!matches!(update, MessageUpdate::Started(_))
                && message.state() == MessageState::Streaming)
        {
            return Ok(());
        }
        if let Some(failure) = self.history_write_failure(&source.session_id) {
            return Err(failure.into());
        }
        if matches!(update, MessageUpdate::Started(_)) && message.kind() != MessageKind::User {
            ensure!(
                self.save_addressed_item_admission(source, Some(update), None)?,
                "message admission lost its original owner"
            );
            return Ok(());
        }
        // A foreign echo can acquire its first visible row after its original message admission.
        self.event_save_message(source, update)
    }
}

/// Use the body stream shared by live message nodes and indexed history.
fn response_address(exchange: &str, block: &str) -> Result<(i64, String)> {
    let (turn, item) = block
        .split_once(":content:")
        .context("invalid response address")?;
    let stream = forge_harness_storage::message::entity::stream_id(item);
    ensure!(
        forge_harness_storage::message::display_address(&stream) == Some((turn, item)),
        "response block does not address a message stream"
    );
    Ok((row_id(exchange)?, stream))
}
