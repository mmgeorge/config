use super::{InputSnapshot, InputState, InputUpdate, SteeringTransfer};
use crate::storage::SqliteStore;
use anyhow::{Result, ensure};
use rusqlite::{OptionalExtension, params};

/// Persist active input separately from immutable idempotency receipts.
pub(super) struct InputJournal {
    channel: super::InputChannel,
    /// The state root's history writer; every queue statement runs on its connection.
    writer: crate::storage::writer::HistoryWriter,
    root: std::path::PathBuf,
    session_id: String,
}

impl InputJournal {
    /// Delete this owner's active queue and every idempotency record atomically.
    pub(super) fn delete(&mut self) -> Result<()> {
        let mut connection = self.writer.connection()?;
        {
            // The session deletion and retention writer owns the canonical rows.
            return Ok(());
        }
    }

    /// Open the queue journal using the same durable SQLite policy as provider submissions.
    pub(super) fn open(root: &std::path::Path, session_id: &str) -> Result<Self> {
        Self::open_channel(root, session_id, super::InputChannel::User)
    }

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

    /// Commit the accepted steer to its original exchange before recovery drops the queue copy.
    pub(super) fn restore_accepted_steering(
        &self,
        message: &super::InputMessage,
        submission: &crate::provider::submission::Submission,
        scope: &forge_provider_api::InvocationScope,
        delivery: crate::provider::session_execution::AcceptedInputDelivery,
    ) -> Result<()> {
        let owner = crate::provider::ThreadOwner::root(&self.session_id);
        anyhow::ensure!(
            scope.thread_id == owner.into(),
            "steering receipt belongs to another owner"
        );
        {
            let mut connection = self.writer.connection()?;
            {
                let record = submission.record()?;
                ensure!(
                    record.steering_target() == Some((scope, delivery)),
                    "steering receipt belongs to another invocation",
                );
                let input = crate::exchange::command::InputId::new(&message.id)?;
                let transaction = connection
                    .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
                SqliteStore::restore_event_prompt_acceptance(
                    &transaction,
                    &self.root,
                    scope,
                    &record,
                    &input,
                    crate::broker::Clock::now_ms(&crate::broker::SystemClock),
                )?;
                return Ok(transaction.commit()?);
            }
        }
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
            let mut snapshot = if checks {
                InputSnapshot {
                    revision: owner_revision,
                    control_revision: owner_revision,
                    ..Default::default()
                }
            } else {
                SqliteStore::load_event_prompt_queue(
                    &transaction,
                    &self.root,
                    &self.session_id,
                    owner_revision,
                    &submissions,
                )?
            };
            snapshot
                .messages
                .extend(SqliteStore::restore_event_generated_queue(
                    &transaction,
                    &self.session_id,
                    checks,
                    owner_revision,
                    &submissions,
                )?);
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
            return SqliteStore::load_event_steer_draft(
                &connection,
                &self.root,
                &self.session_id,
                id,
            );
        }
    }

    /// Keep Stop recovery in original submission order across overlapping acknowledgments.
    pub(super) fn submission_order(&self, ids: &[&str]) -> Result<Vec<i64>> {
        let connection = self.writer.connection()?;
        let query = { "SELECT recall_order FROM prompt WHERE session_id=?1 AND id=?2" };
        let mut statement = connection.prepare_cached(query)?;
        ids.iter()
            .map(|id| {
                Ok(statement
                    .query_row(params![self.session_id, id], |row| row.get(0))
                    .optional()?
                    .unwrap_or(i64::MAX))
            })
            .collect()
    }

    /// Resolve retained attachments using the same store as the queue.
    pub(super) fn resolve_attachments(
        &self,
        selections: Vec<crate::attachment::AttachmentSelection>,
    ) -> Result<Vec<crate::attachment::InputAttachment>> {
        self.writer
            .exclusive(|store| store.resolve_steering_attachments(selections))?
    }

    /// Acknowledge a committed prompt operation against the current queue.
    ///
    /// Match the admitted submission or the saved removal before validating live queue revisions.
    pub(super) fn replay_prompt_action(
        &self,
        operation_id: &str,
        action: &super::InputAction,
        snapshot: &InputSnapshot,
    ) -> Result<Option<InputUpdate>> {
        if self.channel != super::InputChannel::User {
            return Ok(None);
        }
        let connection = self.writer.connection()?;
        let transaction = connection.unchecked_transaction()?;
        let replay = match action {
            super::InputAction::Submit { message }
                if matches!(message.purpose, super::InputPurpose::User) =>
            {
                let pending = crate::exchange::journal::prompt_intake_is_pending(
                    &self.root,
                    &self.session_id,
                    operation_id,
                    &message.id,
                )?;
                let saved = SqliteStore::event_prompt_is_replay(
                    &transaction,
                    &self.root,
                    &self.session_id,
                    message,
                )?;
                saved && !pending
            }
            super::InputAction::Remove { id, .. } => {
                SqliteStore::event_prompt_is_removed(&transaction, &self.session_id, id)?
            }
            _ => false,
        };
        if !replay {
            return Ok(None);
        }
        let update = InputUpdate {
            operation_id: Some(operation_id.to_owned()),
            ..InputUpdate::default()
        }
        .replay(snapshot);
        let command = crate::exchange::journal::commit_input_command(
            &transaction,
            &self.root,
            &self.session_id,
            operation_id,
            &update,
        )?;
        transaction.commit()?;
        if let Some(command) = command {
            command.publish();
        }
        Ok(Some(update))
    }

    /// Commit only active state and newly admitted receipts, never rewrite historical receipts.
    pub(super) fn save<'input>(
        &mut self,
        snapshot: &InputSnapshot,
        receipt: Option<(&str, &str, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'input str>,
        removed: &std::collections::HashSet<&str>,
    ) -> Result<()> {
        let mut connection = self.writer.connection()?;

        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        // Stage queue and delivery changes together.
        {
            let action = match receipt {
                Some((_, request, outcome)) if outcome.error.is_none() => {
                    Some(serde_json::from_str::<super::InputOperation>(request)?.action)
                }
                _ => None,
            };
            let checks = self.channel == super::InputChannel::CheckResults;
            if !checks {
                let edited_ids = match &action {
                    Some(super::InputAction::Commit { edits, .. }) => {
                        edits.iter().map(|edit| edit.id.as_str()).collect()
                    }
                    _ => Default::default(),
                };
                let authored = match &action {
                    Some(super::InputAction::Submit { message }) => message
                        .authored_draft()
                        .map(|draft| (message.id.as_str(), draft)),
                    _ => None,
                };
                SqliteStore::save_event_prompt_queue(
                    &transaction,
                    &self.root,
                    &self.session_id,
                    snapshot,
                    &edited_ids,
                    authored,
                    removed,
                )?;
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
        Ok(())
    }
}
