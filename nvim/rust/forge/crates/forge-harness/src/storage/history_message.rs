use crate::error::{Context, Result, ensure};

use crate::exchange::{Exchange, MessageChange, MessageUpdate};
use crate::turn::{MessageKind, MessageState};

use super::SqliteStore;

impl SqliteStore {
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
