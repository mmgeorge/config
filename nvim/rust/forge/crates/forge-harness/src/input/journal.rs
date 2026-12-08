use super::{InputSnapshot, InputState, InputUpdate, SteeringTransfer};
use crate::storage::SqliteStore;
use anyhow::{Result, ensure};

/// Persist active input separately from immutable idempotency receipts.
pub(super) struct InputJournal {
    channel: super::InputChannel,
    /// The state root's history writer; every queue statement runs on its connection.
    writer: crate::storage::writer::HistoryWriter,
    root: std::path::PathBuf,
    session_id: String,
}

impl InputJournal {
    /// Select independent tables while reusing the delivery receipt contract.
    pub(super) fn open_channel(
        root: &std::path::Path,
        session_id: &str,
        channel: super::InputChannel,
    ) -> Result<Self> {
        let writer = crate::storage::writer::HistoryWriter::for_root(root)?;
        Ok(Self {
            channel,
            writer,
            root: root.to_owned(),
            session_id: session_id.into(),
        })
    }

    /// Get a table belonging only to this channel; names never contain caller input.
    fn table(&self, suffix: &str) -> String {
        let prefix = match self.channel {
            super::InputChannel::User => "input",
            super::InputChannel::CheckResults => "check_inbox",
        };
        format!("{prefix}_{suffix}")
    }

    /// Load active queue metadata and durable duplicate-detection records for one owner.
    pub(super) fn load(&self) -> Result<(InputState, bool)> {
        let mut connection = self.writer.connection()?;
        {
            let submissions = crate::provider::submission::SubmissionStore::open(
                &self.root,
                std::sync::Arc::new(crate::trace::TraceStore::open(&self.root)?),
            )?;
            let transaction =
                connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            // Keep a random owner-specific starting point within the exact integer range of the editor.
            let bytes = uuid::Uuid::new_v4();
            let owner_revision = (u64::from_le_bytes(bytes.as_bytes()[..8].try_into()?) >> 16) + 1;
            let checks = self.channel == super::InputChannel::CheckResults;
            let mut snapshot = InputSnapshot {
                revision: owner_revision,
                control_revision: owner_revision,
                ..Default::default()
            };
            let restored = if checks {
                SqliteStore::restore_collected_check_queue(
                    &transaction,
                    &self.root,
                    &self.session_id,
                    owner_revision,
                )?
            } else {
                SqliteStore::restore_event_generated_queue(
                    &transaction,
                    &self.session_id,
                    checks,
                    owner_revision,
                    &submissions,
                )?
            };
            snapshot.messages.extend(restored);
            let admissions =
                SqliteStore::event_generated_admissions(&transaction, &self.session_id, checks)?;
            transaction.commit()?;
            let submitted = snapshot
                .messages
                .iter()
                .map(|message| message.id.clone())
                .collect();
            let mut state = InputState {
                snapshot,
                submitted,
                ..InputState::default()
            };
            for (id, mut message) in admissions {
                state.submitted.insert(message.id.clone());
                message.revision = owner_revision;
                // Rebuild the immutable domain receipt for duplicate check batches, without
                // recovering past publication sequence or edit and control state.
                let update = InputUpdate {
                    operation_id: Some(id.clone()),
                    revision: owner_revision,
                    control_revision: owner_revision,
                    upsert: vec![message.clone()],
                    ..Default::default()
                };
                let operation = super::InputOperation {
                    id: id.clone(),
                    control_revision: owner_revision,
                    after_control: None,
                    action: super::InputAction::Submit {
                        message: Box::new(message),
                    },
                };
                state
                    .operation
                    .insert(id, (serde_json::to_string(&operation)?, update));
            }
            return Ok((state, false));
        }
    }

    /// Move ownership from the queue to the parked exchange without a crash window.
    pub(super) fn save_steering_transfer(
        &mut self,
        exchange: &crate::exchange::Exchange,
        transfer: SteeringTransfer<'_>,
    ) -> Result<()> {
        ensure!(
            self.session_id == exchange.session_id && exchange.is_parked(),
            "steering transfer requires this session's parked exchange"
        );
        self.writer
            .exclusive(|store| store.transfer_exchange_inputs(exchange, transfer))?
    }

    pub(super) fn load_transferred_steer(&self, id: &str) -> Result<super::InputMessage> {
        let connection = self.writer.connection()?;
        {
            return SqliteStore::load_event_steer_draft(&connection, &self.session_id, id);
        }
    }

    /// Resolve file selections against this queue's owning workspace.
    pub(super) fn resolve_attachments(
        &self,
        selections: Vec<crate::attachment::AttachmentSelection>,
    ) -> Result<Vec<crate::attachment::InputAttachment>> {
        self.writer
            .exclusive(|store| store.resolve_steering_attachments(&self.session_id, selections))?
    }

    /// Save authored inputs while keeping the live queue on its session owner.
    pub(super) fn save<'input>(
        &mut self,
        snapshot: &InputSnapshot,
        receipt: Option<(&str, &str, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'input str>,
        removed: &std::collections::HashMap<&str, Option<&str>>,
    ) -> Result<Vec<(String, crate::storage::PromptId)>> {
        let mut connection = self.writer.connection()?;

        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let mut prompts = Vec::new();
        {
            let action = match receipt {
                Some((_, request, outcome)) if outcome.error.is_none() => {
                    Some(serde_json::from_str::<super::InputOperation>(request)?.action)
                }
                _ => None,
            };
            let checks = self.channel == super::InputChannel::CheckResults;
            if !checks {
                use crate::{
                    attachment::PromptDraft,
                    storage::{RecallEligibility, authored_insert},
                };
                let session_id = crate::provider::SessionId::from(self.session_id.as_str());
                for logical_id in submitted {
                    let Some(message) = snapshot.messages.iter().find(|message| {
                        message.id == logical_id
                            && matches!(message.purpose, super::InputPurpose::User)
                    }) else {
                        continue;
                    };
                    if message.prompt_id().is_some() {
                        continue;
                    }
                    let authored = match &action {
                        Some(super::InputAction::Submit { message }) => message.authored_draft(),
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
                    let workspace: String = transaction.query_row(
                        "SELECT workspace_path FROM session WHERE id = ?1",
                        [session_id.as_str()],
                        |row| row.get(0),
                    )?;
                    let id = authored_insert(
                        &transaction,
                        &session_id,
                        std::path::Path::new(&workspace),
                        &draft,
                        RecallEligibility::Submitted,
                    )?;
                    prompts.push((logical_id.to_owned(), id));
                }
            }
            let admission = match (receipt, &action) {
                (Some((operation, _, _)), Some(super::InputAction::Submit { message })) => {
                    Some((operation, message.id.as_str()))
                }
                _ => None,
            };
            SqliteStore::save_event_generated_queue(
                &transaction,
                &self.root,
                &self.session_id,
                checks,
                &snapshot.messages,
                admission,
                removed,
            )?;
        }

        // Expose command progress only after its queue transaction commits.
        let command_state = if self.channel == super::InputChannel::User
            && let Some((id, _, outcome)) = receipt
        {
            crate::exchange::journal::commit_input_command(
                &transaction,
                &self.root,
                &self.session_id,
                id,
                outcome,
            )?
        } else {
            None
        };
        transaction.commit()?;
        if let Some(state) = command_state {
            state.publish();
        }
        Ok(prompts)
    }
}
