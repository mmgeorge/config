use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};

use crate::session::{Exchange, MessageChange};
use forge_exchange::turn::MessageKind;

use super::HistoryStore;
use std::collections::BTreeMap;

impl HistoryStore {
    /// Read the Git revisions pinned by the response writer for this display block.
    pub(crate) fn diff_revisions(
        &self,
        exchange: &str,
        block: &str,
    ) -> Result<BTreeMap<String, String>> {
        forge_history::message::diff_revisions(&self.connection, exchange, block).map_err(Into::into)
    }

    /// Stage a message update in memory during a live exchange without committing to SQLite.
    ///
    /// Correlated native user echoes still confirm carried/accepted steering in memory and
    /// queue deferred `steer` rows for the single settlement transaction.
    pub(crate) fn stage_message_in_memory(
        &mut self,
        source: &Exchange,
        edit: &MessageChange,
        pending: &super::pending_messages::PendingInputs,
        submissions: &std::sync::Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<()> {
        let turn = &edit.turn;
        let message = edit
            .message(source)
            .context("accepted message lost its original owner")?;
        if let Some(receipt) = message.submission_id() {
            use crate::session::provider::ThreadScope;
            ensure!(
                message.kind() == MessageKind::User,
                "native input changed message kind"
            );
            let record = submissions.submission(receipt.as_str())?.record()?;
            ensure!(
                record.request.thread()? == turn.scope.thread()
                    && record
                        .current_steering_attempt()
                        .is_none_or(|(scope, _)| scope == &turn.scope),
                "native input echo belongs to another invocation owner"
            );
            let consumed = edit.placed();
            let now_ms = SystemClock.now_ms();
            for id in &edit.restarted {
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
                if let Some(queued) = pending.get(id) {
                    let prompt = super::turn_inputs::adopted_steer_prompt(source, &queued)?;
                    self.pending_settlements
                        .entry(source.id.clone())
                        .or_default()
                        .steers
                        .push(super::DeferredSteerRow::consumed(
                            &turn.scope,
                            prompt,
                            id,
                            Some(receipt),
                            now_ms,
                        ));
                }
                pending.remove(id);
            }
            if let Some(input_id) = record.input_message_id.as_deref().filter(|_| {
                consumed
                    && record.task_receipt.is_none()
                    && record.current_steering_attempt().is_some()
            }) {
                if let Some(id) = edit.moved_input() {
                    ensure!(input_id == id, "native input moved an unrelated prompt");
                }
                if let Some(prompt) = record.prompt_id() {
                    self.pending_settlements
                        .entry(source.id.clone())
                        .or_default()
                        .steers
                        .push(super::DeferredSteerRow::consumed(
                            &turn.scope,
                            prompt,
                            input_id,
                            Some(receipt),
                            message.opened_at_ms(),
                        ));
                }
                pending.remove(input_id);
            }
        }
        Ok(())
    }
}
