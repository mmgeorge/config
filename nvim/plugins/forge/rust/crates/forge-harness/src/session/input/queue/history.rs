use std::collections::HashMap;

use super::{InputAction, InputId, InputMessage, InputOperation, InputSnapshot, InputUpdate, SessionInputQueue};
use crate::error::{Context, Result, ensure};
use crate::history::{pending_messages::PendingMessage, writer::WriteScope};
use crate::session::{
    Exchange, ExchangeNode, HistoryDisposition,
    provider::ProviderInput,
};

impl SessionInputQueue {
    /// Move the selected drafts to this session's waiting exchange in queue order.
    pub(super) fn transfer_steering(
        &self,
        exchange: &Exchange,
        removed: &[InputMessage],
        source_start: usize,
    ) -> Result<()> {
        ensure!(
            self.session_id == exchange.session_id
                && exchange.is_waiting()
                && exchange.disposition() == HistoryDisposition::Current
                && source_start <= exchange.source_node_count(),
            "steering transfer requires this session's waiting exchange"
        );
        let messages = transferred_messages(exchange, removed, source_start)?;
        self.writer.exclusive(|_| {
            self.check_write_scope()?;
            ensure!(self.pending.is_live(), "steering recipient is offline");
            for message in messages {
                self.pending.remove_view(&message.id);
                self.pending.publish(message);
            }
            Ok(())
        })?
    }

    /// Retire adopted copies before their explicit retry drafts become visible.
    pub(super) fn retire_unsent_steering<'input>(
        &self,
        input: impl IntoIterator<Item = &'input InputId>,
    ) -> Result<()> {
        self.writer.exclusive(|_| {
            self.check_write_scope()?;
            for id in input {
                self.pending.remove_with_view(id.as_str());
            }
            Ok(())
        })?
    }

    /// Save prompts and stage their command results before exposing a queue update.
    pub(super) fn save<'submitted, 'removed>(
        &self,
        snapshot: &InputSnapshot,
        receipt: Option<(&InputOperation, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'submitted InputId>,
        removed: impl Iterator<Item = &'removed InputId>,
    ) -> Result<Vec<(InputId, crate::history::PromptId)>> {
        let mut submitted = submitted.into_iter().peekable();
        if receipt.is_none() && submitted.peek().is_none() {
            self.writer.exclusive(|_| -> Result<()> {
                self.check_write_scope()?;
                for id in removed {
                    self.pending.remove_view(id.as_str());
                }
                Ok(())
            })??;
            return Ok(Vec::new());
        }

        let mut prompts = Vec::new();
        let command_state = self.writer.commit_borrowed(
            WriteScope::Session(self.session_id.clone()),
            |transaction| {
                let action = receipt.and_then(|(operation, outcome)| {
                    outcome.error.is_none().then_some(&operation.action)
                });
                let submission = match action {
                    Some(InputAction::Submit { message }) => Some(message.as_ref()),
                    _ => None,
                };
                prompts = self.save_prompts(transaction, snapshot, submission, submitted)?;
                if matches!(
                    action,
                    Some(InputAction::Remove { .. } | InputAction::Commit { .. })
                ) {
                    for id in removed {
                        transaction.remove_pending(&self.session_id, id.as_str())?;
                    }
                } else {
                    for id in removed {
                        transaction.remove_pending_view(&self.session_id, id.as_str());
                    }
                }
                if let Some(message) = submission {
                    let message = snapshot
                        .messages
                        .iter()
                        .find(|entry| entry.id == message.id)
                        .unwrap_or(message);
                    let discussion = self.is_discussion_input(message);
                    if discussion || is_status_change(message) {
                        transaction.save_view_input(&self.session_id, message, discussion)?;
                    }
                } else if let Some(InputAction::Commit { edits, .. }) = action {
                    for message in snapshot
                        .messages
                        .iter()
                        .filter(|message| edits.iter().any(|edit| edit.id == message.id))
                    {
                        let discussion = self.is_discussion_input(message);
                        if discussion || is_status_change(message) {
                            transaction.save_view_input(&self.session_id, message, discussion)?;
                        }
                    }
                }
                Ok(match receipt {
                    Some((operation, outcome)) => self.commands.stage_input(&operation.id, outcome)
                        .map_err(crate::HarnessError::from)?,
                    None => None,
                })
            },
        )?;
        // Expose command progress only after its queue transaction commits.
        if let Some(state) = command_state {
            state.publish();
        }
        Ok(prompts)
    }

    fn save_prompts<'input>(
        &self,
        transaction: &forge_history::writer::HistoryTransaction<'_>,
        snapshot: &InputSnapshot,
        submission: Option<&InputMessage>,
        submitted: impl Iterator<Item = &'input InputId>,
    ) -> Result<Vec<(InputId, crate::history::PromptId)>> {
        use crate::attachment::PromptDraft;
        use crate::history::insert_prompt;

        let mut prompts = Vec::new();
        for id in submitted {
            let Some(message) = snapshot.messages.iter().find(|message| {
                &message.id == id && message.kind.is_composer_input()
            }) else {
                continue;
            };
            if message.prompt_id().is_some() {
                continue;
            }
            let authored = submission
                .filter(|source| &source.id == id)
                .and_then(InputMessage::authored_draft)
                .or_else(|| message.authored_draft());
            let fallback;
            let draft = match authored {
                Some(draft) => draft,
                None => {
                    fallback = PromptDraft {
                        text: message.text.clone(),
                        attachments: message.attachments.clone(),
                    };
                    &fallback
                }
            };
            let prompt_id = insert_prompt(transaction, &self.session_id, &self.workspace, draft)?;
            prompts.push((id.clone(), prompt_id));
        }
        Ok(prompts)
    }

    fn is_discussion_input(&self, message: &InputMessage) -> bool {
        self.inline_discussion
            && message.turn().is_none()
            && matches!(message.kind, super::InputKind::User)
    }

    fn check_write_scope(&self) -> Result<()> {
        if let Some(failure) = self.writer.failure(&WriteScope::Session(self.session_id.clone())) {
            return Err(failure.into());
        }
        Ok(())
    }
}

fn is_status_change(message: &InputMessage) -> bool {
    use forge_provider_api::forge::{StatusDiffAction, TurnKind};
    matches!(
        message.turn().map(|turn| turn.kind()),
        Some(TurnKind::StatusDiff { action: StatusDiffAction::RequestChanges, context, .. })
            if context.source.is_some()
    )
}

fn transferred_messages(
    exchange: &Exchange,
    removed: &[InputMessage],
    source_start: usize,
) -> Result<Vec<PendingMessage>> {
    let mut selected = removed
        .iter()
        .map(|message| (message.id.as_str(), message))
        .collect::<HashMap<_, _>>();
    ensure!(
        selected.len() == removed.len(),
        "duplicate steering transfer identity"
    );

    // Save the newly adopted drafts in the order prepared by the exchange.
    let mut messages = Vec::new();
    for position in source_start..exchange.source_node_count() {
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
            message.id.as_str().to_owned(),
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
    Ok(messages)
}
