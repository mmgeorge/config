use super::{InputSnapshot, InputState, InputUpdate, SteeringTransfer};
use crate::storage::{pending_messages::PendingMessage, writer::WriteScope};
use anyhow::{Result, ensure};

/// Persist active input separately from immutable idempotency receipts.
pub(super) struct InputJournal {
    /// The state root's history writer; every queue statement runs on its connection.
    writer: crate::storage::writer::HistoryWriter,
    root: std::path::PathBuf,
    session_id: String,
    /// A discussion reservation belongs to the session for its entire lifetime.
    inline_discussion: bool,
}

impl InputJournal {
    /// Open the writer for the owning editor queue.
    pub(super) fn open(root: &std::path::Path, session_id: &str) -> Result<Self> {
        let writer = crate::storage::writer::HistoryWriter::for_root(root)?;
        let inline_discussion = writer.connection()?.query_row(
            "SELECT EXISTS(SELECT 1 FROM thread WHERE fork_session_id = ?1)",
            [session_id],
            |row| row.get(0),
        )?;
        Ok(Self {
            inline_discussion,
            writer,
            root: root.to_owned(),
            session_id: session_id.into(),
        })
    }

    fn is_discussion_input(&self, message: &super::InputMessage) -> bool {
        self.inline_discussion
            && message.turn().is_none()
            && matches!(message.purpose, super::InputPurpose::User)
    }

    /// Start with an empty editor queue and a fresh owner-specific revision.
    pub(super) fn new_state() -> Result<InputState> {
        let bytes = uuid::Uuid::new_v4();
        let owner_revision = (u64::from_le_bytes(bytes.as_bytes()[..8].try_into()?) >> 16) + 1;
        Ok(InputState {
            snapshot: InputSnapshot {
                revision: owner_revision,
                control_revision: owner_revision,
                ..Default::default()
            },
            ..Default::default()
        })
    }

    pub(super) fn restore_view_inputs(&self, state: &mut InputState) -> Result<()> {
        let store = crate::storage::HistoryReader::current(&self.root)?;
        let inputs = store.load_view_inputs(&self.session_id)?;
        state.submitted.extend(inputs.iter().map(|message| message.id.clone()));
        state.snapshot.messages = inputs;
        Ok(())
    }

    /// Move ownership from the queue to the parked exchange without a crash window.
    pub(super) fn save_steering_transfer(
        &mut self,
        exchange: &crate::exchange::Exchange,
        transfer: SteeringTransfer<'_>,
    ) -> Result<()> {
        ensure!(
            self.session_id == exchange.session_id && exchange.is_waiting(),
            "steering transfer requires this session's parked exchange"
        );
        self.writer
            .exclusive(|store| store.transfer_exchange_inputs(exchange, transfer))?
    }

    /// Retire adopted copies before their explicit retry drafts become visible.
    pub(super) fn retire_unsent_steering<'input>(
        &mut self,
        input: impl IntoIterator<Item = &'input str>,
    ) -> Result<()> {
        self.writer.commit_borrowed(
            WriteScope::Session(self.session_id.clone()),
            |transaction| {
                for id in input {
                    transaction.remove_pending(&self.session_id, id)?;
                }
                Ok(())
            },
        )
    }

    /// Save authored inputs while keeping the live queue on its session owner.
    pub(super) fn save<'input>(
        &mut self,
        workspace: &std::path::Path,
        snapshot: &InputSnapshot,
        receipt: Option<(&str, &str, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'input str>,
        removed: &std::collections::HashMap<&str, Option<&str>>,
    ) -> Result<Vec<(String, crate::storage::PromptId)>> {
        let mut prompts = Vec::new();
        let command_state = self.writer.commit_borrowed(
            WriteScope::Session(self.session_id.clone()),
            |transaction| {
                let action = match receipt {
                    Some((_, request, outcome)) if outcome.error.is_none() => {
                        Some(serde_json::from_str::<super::InputOperation>(request)?.action)
                    }
                    _ => None,
                };
                {
                    use crate::{attachment::PromptDraft, storage::authored_insert};
                    let session_id = crate::provider::SessionId::from(self.session_id.as_str());
                    for logical_id in submitted {
                        let Some(message) = snapshot.messages.iter().find(|message| {
                            message.id == logical_id && message.purpose.is_composer_input()
                        }) else {
                            continue;
                        };
                        if message.prompt_id().is_some() {
                            continue;
                        }
                        let authored = match &action {
                            Some(super::InputAction::Submit { message }) => {
                                message.authored_draft()
                            }
                            _ => None,
                        };
                        let draft = match authored {
                            Some(draft) => draft.clone(),
                            None => PromptDraft {
                                text: message.text.clone(),
                                attachments: message
                                    .attachments
                                    .iter()
                                    .cloned()
                                    .map(serde_json::from_value)
                                    .collect::<serde_json::Result<_>>()?,
                            },
                        };
                        let id = authored_insert(transaction, &session_id, workspace, &draft)?;
                        prompts.push((logical_id.to_owned(), id));
                    }
                }
                if matches!(
                    &action,
                    Some(super::InputAction::Remove { .. } | super::InputAction::Commit { .. })
                ) {
                    for id in removed.keys() {
                        transaction.remove_pending(&self.session_id, id)?;
                    }
                }
                if let Some(super::InputAction::Submit { message }) = action {
                    let message = snapshot
                        .messages
                        .iter()
                        .find(|entry| entry.id == message.id)
                        .unwrap_or(&message);
                    let discussion = self.is_discussion_input(message);
                    if discussion || is_status_change(message) {
                        let prompt_id = message.prompt_id().or_else(|| prompts.iter()
                            .find_map(|(id, prompt)| (id == &message.id).then_some(*prompt)));
                        crate::storage::pending_messages::save_view_input(
                            transaction, &self.session_id, message, prompt_id, discussion,
                        )?;
                    } else if matches!(message.purpose, super::InputPurpose::Clarification { .. }) {
                        transaction.enqueue_pending(PendingMessage::prepare_clarification(
                            message.id.clone(),
                            self.session_id.clone(),
                            message,
                        )?)?;
                    } else if message.turn().is_some_and(|turn| {
                        matches!(
                            turn.kind(),
                            forge_provider_api::forge::TurnKind::SessionMessage { .. }
                        )
                    }) {
                        transaction.enqueue_pending(PendingMessage::prepare(
                            message.id.clone(),
                            self.session_id.clone(),
                            &crate::provider::ProviderInput::from_message(message),
                        )?)?;
                    }
                } else if let Some(super::InputAction::Commit { edits, .. }) = action {
                    for message in snapshot.messages.iter()
                        .filter(|message| edits.iter().any(|edit| edit.id == message.id))
                    {
                        let discussion = self.is_discussion_input(message);
                        if discussion || is_status_change(message) {
                            crate::storage::pending_messages::save_view_input(
                                transaction, &self.session_id, message, message.prompt_id(), discussion,
                            )?;
                        }
                    }
                }
                if let Some((id, _, outcome)) = receipt {
                    return Ok(crate::exchange::journal::commit_input_command(
                        transaction,
                        &self.root,
                        &self.session_id,
                        id,
                        outcome,
                    )?);
                }
                Ok(None)
            },
        )?;
        // Expose command progress only after its queue transaction commits.
        if let Some(state) = command_state {
            state.publish();
        }
        Ok(prompts)
    }
}

fn is_status_change(message: &super::InputMessage) -> bool {
    use forge_provider_api::forge::{StatusDiffAction, TurnKind};
    matches!(
        message.turn().map(|turn| turn.kind()),
        Some(TurnKind::StatusDiff { action: StatusDiffAction::RequestChanges, context, .. })
            if context.source.is_some()
    )
}
