use super::{InputSnapshot, InputState, InputUpdate, SteeringTransfer};
use anyhow::{Context, Result, ensure};
use rusqlite::{OptionalExtension, params};
use crate::storage::SqliteStore;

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
        if SqliteStore::uses_event_prompts(&connection)? {
            // The session deletion and retention writer owns the canonical rows.
            return Ok(());
        }
        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        for table in [
            "input_session",
            "input_operation",
            "input_submitted",
            "check_inbox_session",
            "check_inbox_operation",
            "check_inbox_submitted",
        ] {
            transaction.execute(
                &format!("DELETE FROM {table} WHERE session_id=?1"),
                [&self.session_id],
            )?;
        }
        transaction.commit()?;
        Ok(())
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
            if SqliteStore::uses_event_prompts(&connection)? {
                let record = submission.record()?;
                ensure!(
                    record.steering_target() == Some((scope, delivery)),
                    "steering receipt belongs to another invocation",
                );
                let input = crate::exchange::command::InputId::new(&message.id)?;
                let transaction = connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
                SqliteStore::restore_event_prompt_acceptance(
                    &transaction, &self.root, scope, &record, &input,
                    crate::broker::Clock::now_ms(&crate::broker::SystemClock),
                )?;
                return Ok(transaction.commit()?);
            }
        }
        self.writer.exclusive(|store| {
            let mut exchange = store
                .load_exchange(scope.exchange_id.as_str())?
                .ok_or_else(|| anyhow::anyhow!("the accepted steer's exchange is missing"))?;
            anyhow::ensure!(
                exchange.session_id == self.session_id
                    && exchange.agent_id
                        == crate::session::HarnessSession::primary_agent_id(&self.session_id),
                "steering receipt belongs to another exchange"
            );
            let now_ms = crate::broker::Clock::now_ms(&crate::broker::SystemClock);
            exchange.restore_accepted_steering(
                scope,
                message.id.clone(),
                submission.receipt_id().clone(),
                message.text.clone(),
                delivery,
                now_ms,
            )?;
            store.save_exchange(&exchange)
        })?
    }

    /// Get a table belonging only to this channel; names never contain caller input.
    fn table(&self, suffix: &str) -> String {
        let prefix = match self.channel {
            super::InputChannel::User => "input",
            super::InputChannel::CheckResults => "check_inbox",
        };
        format!("{prefix}_{suffix}")
    }

    /// Read an indexed workflow reservation without reloading the live input queue.
    pub(super) fn workflow_reservation(
        &self,
        input: &str,
        revision: u64,
    ) -> Result<(bool, Option<super::InputMessage>)> {
        let connection = self.writer.connection()?;
        if !SqliteStore::uses_event_prompts(&connection)? {
            return Ok((false, None));
        }
        let transaction = connection.unchecked_transaction()?;
        let message = SqliteStore::event_workflow_reservation(&transaction, &self.session_id, input, revision)?;
        transaction.commit()?;
        Ok((true, message))
    }

    /// Load active queue metadata and durable duplicate-detection records for one owner.
    pub(super) fn load(&self) -> Result<(InputState, bool)> {
        let mut connection = self.writer.connection()?;
        if SqliteStore::uses_event_prompts(&connection)? {
            let submissions = crate::provider::submission::SubmissionStore::open(
                &self.root,
                std::sync::Arc::new(crate::trace::TraceStore::open(&self.root)?),
            )?;
            let transaction = connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            // Keep a random owner-specific starting point within the exact integer range of the editor.
            let bytes = uuid::Uuid::new_v4();
            let owner_revision = (u64::from_le_bytes(bytes.as_bytes()[..8].try_into()?) >> 16) + 1;
            let checks = self.channel == super::InputChannel::CheckResults;
            let mut snapshot = if checks {
                InputSnapshot { revision: owner_revision, control_revision: owner_revision, ..Default::default() }
            } else {
                SqliteStore::load_event_prompt_queue(
                    &transaction, &self.root, &self.session_id, owner_revision, &submissions,
                )?
            };
            snapshot.messages.extend(SqliteStore::restore_event_generated_queue(
                &transaction, &self.session_id, checks, owner_revision, &submissions,
            )?);
            let admissions = SqliteStore::event_generated_admissions(&transaction, &self.session_id, checks)?;
            transaction.commit()?;
            let submitted = snapshot.messages.iter().map(|message| message.id.clone()).collect();
            let mut state = InputState { snapshot, submitted, ..InputState::default() };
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
                    action: super::InputAction::Submit { message: Box::new(message) },
                };
                state.operation.insert(id, (serde_json::to_string(&operation)?, update));
            }
            return Ok((state, false));
        }
        let snapshot: Option<String> = connection
            .query_row(
                &format!(
                    "SELECT payload FROM {} WHERE session_id=?1",
                    self.table("session")
                ),
                [&self.session_id],
                |row| row.get(0),
            )
            .optional()?;
        let restored = snapshot.is_some();
        let mut state = InputState {
            snapshot: snapshot
                .map(|payload| serde_json::from_str::<InputSnapshot>(&payload))
                .transpose()?
                .unwrap_or_default(),
            ..Default::default()
        };
        let mut query = connection.prepare(&format!(
            "SELECT id,request,payload FROM {} WHERE session_id=?1",
            self.table("operation")
        ))?;
        for row in query.query_map([&self.session_id], |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, String>(1)?,
                row.get::<_, String>(2)?,
            ))
        })? {
            let (id, request, payload) = row?;
            let operation: super::InputOperation = serde_json::from_str(&request)?;
            let receipt: InputUpdate = serde_json::from_str(&payload)?;
            ensure!(
                !id.is_empty()
                    && operation.id == id
                    && receipt.operation_id.as_deref() == Some(id.as_str()),
                "input receipt identity is corrupt"
            );
            ensure!(
                receipt.snapshot.is_none(),
                "input receipt contains an unexpected snapshot"
            );
            state.operation.insert(id, (request, receipt));
        }
        let mut query = connection.prepare(&format!(
            "SELECT id FROM {} WHERE session_id=?1",
            self.table("submitted")
        ))?;
        for id in query.query_map([&self.session_id], |row| row.get::<_, String>(0))? {
            let id = id?;
            ensure!(!id.is_empty(), "input message identity is corrupt");
            state.submitted.insert(id);
        }
        ensure!(
            restored || state.operation.is_empty() && state.submitted.is_empty(),
            "input journal snapshot is missing"
        );
        let mut identities = std::collections::HashSet::new();
        for message in &state.snapshot.messages {
            ensure!(
                matches!(message.purpose, super::InputPurpose::CheckResult { .. })
                    == (self.channel == super::InputChannel::CheckResults),
                "stored input belongs to another delivery channel"
            );
            if self.channel == super::InputChannel::CheckResults {
                ensure!(
                    message.turn().is_some()
                        && message.config.is_none()
                        && message.attachments.is_empty(),
                    "stored check result is missing typed evidence or contains user settings"
                );
            }
            ensure!(
                !message.id.is_empty() && identities.insert(&message.id),
                "input queue identities are corrupt"
            );
            ensure!(
                state.submitted.contains(&message.id) && message.revision > 0,
                "input queue admission record is missing"
            );
            ensure!(
                !message.text.trim().is_empty() || message.config.is_some(),
                "input queue content is empty"
            );
        }
        for (request, receipt) in state.operation.values() {
            let operation: super::InputOperation = serde_json::from_str(request)?;
            if receipt.error.is_none()
                && let super::InputAction::Submit { message } = operation.action
            {
                ensure!(
                    state.submitted.contains(&message.id),
                    "input receipt has no admission tombstone"
                );
            }
        }
        Ok((state, restored))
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
        self.writer.exclusive(|store| {
            store.transfer_exchange_inputs(exchange, transfer)
        })?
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
        if !SqliteStore::uses_event_prompts(&connection)? {
            return Ok(None);
        }
        let transaction = connection.unchecked_transaction()?;
        let replay = match action {
            super::InputAction::Submit { message }
                if matches!(message.purpose, super::InputPurpose::User) =>
            {
                SqliteStore::event_prompt_is_replay(&transaction, &self.root, &self.session_id, message)?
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
        let event_prompts = SqliteStore::uses_event_prompts(&connection)?;
        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        // Stage queue and delivery changes together.
        if event_prompts {
            let action = match receipt {
                Some((_, request, outcome)) if outcome.error.is_none() => {
                    Some(serde_json::from_str::<super::InputOperation>(request)?.action)
                }
                _ => None,
            };
            let checks = self.channel == super::InputChannel::CheckResults;
            if !checks {
                let edited_ids = match &action {
                    Some(super::InputAction::Commit { edits, .. }) => edits.iter().map(|edit| edit.id.as_str()).collect(),
                    _ => Default::default(),
                };
                let authored = match &action {
                    Some(super::InputAction::Submit { message }) => message
                        .authored_draft()
                        .map(|draft| (message.id.as_str(), draft)),
                    _ => None,
                };
                SqliteStore::save_event_prompt_queue(
                    &transaction, &self.root, &self.session_id, snapshot, &edited_ids, authored,
                )?;
            }
            let admission = match (receipt, &action) {
                (Some((operation, _, _)), Some(super::InputAction::Submit { message })) => {
                    Some((operation, message.id.as_str()))
                }
                _ => None,
            };
            SqliteStore::save_event_generated_queue(
                &transaction, &self.root, &self.session_id, checks, &snapshot.messages, admission, removed,
            )?;
        } else {
            let snapshot = serde_json::to_string(snapshot)?;
            transaction.execute(&format!("INSERT INTO {}(session_id,payload) VALUES(?1,?2) ON CONFLICT(session_id) DO UPDATE SET payload=excluded.payload", self.table("session")),params![self.session_id,snapshot])?;
            if let Some((id, request, outcome)) = receipt {
                transaction.execute(
                    &format!(
                        "INSERT INTO {}(session_id,id,request,payload) VALUES(?1,?2,?3,?4)",
                        self.table("operation")
                    ),
                    params![
                        self.session_id,
                        id,
                        request,
                        serde_json::to_string(outcome)?
                    ],
                )?;
            }
            for id in submitted {
                transaction.execute(
                    &format!(
                        "INSERT INTO {}(session_id,id) VALUES(?1,?2)",
                        self.table("submitted")
                    ),
                    params![self.session_id, id],
                )?;
            }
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

/// Reserve a workflow input in the transaction that commits its source and owner checkpoint.
pub(crate) fn reserve_workflow_input(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    message: &super::InputMessage,
) -> Result<()> {
    if SqliteStore::uses_event_prompts(transaction)? {
        return SqliteStore::reserve_event_workflow_input(transaction, session, message);
    }
    ensure!(
        !message.id.is_empty() && !message.text.trim().is_empty(),
        "workflow input identity and text are required"
    );
    let payload: Option<String> = transaction
        .query_row(
            "SELECT payload FROM input_session WHERE session_id=?1",
            [session],
            |row| row.get(0),
        )
        .optional()?;
    let mut snapshot: super::InputSnapshot = payload
        .map(|payload| serde_json::from_str(&payload))
        .transpose()?
        .unwrap_or_default();
    ensure!(
        !snapshot.messages.iter().any(|input| input.id == message.id),
        "workflow input was already reserved"
    );
    let mut message = message.clone();
    message.revision = 1;
    snapshot.messages.push(message.clone());
    snapshot.revision = snapshot
        .revision
        .checked_add(1)
        .context("input revision exhausted")?;
    transaction.execute("INSERT INTO input_session(session_id,payload) VALUES(?1,?2) ON CONFLICT(session_id) DO UPDATE SET payload=excluded.payload", params![session, serde_json::to_string(&snapshot)?])?;
    let operation = super::InputOperation {
        id: message.id.clone(),
        control_revision: snapshot.control_revision,
        after_control: None,
        action: super::InputAction::Submit {
            message: Box::new(message.clone()),
        },
    };
    let receipt = super::InputUpdate {
        operation_id: Some(operation.id.clone()),
        revision: snapshot.revision,
        upsert: vec![message.clone()],
        suspended: snapshot.suspended,
        control_revision: snapshot.control_revision,
        ..Default::default()
    };
    transaction.execute(
        "INSERT INTO input_operation(session_id,id,request,payload) VALUES(?1,?2,?3,?4)",
        params![
            session,
            operation.id,
            serde_json::to_string(&operation)?,
            serde_json::to_string(&receipt)?
        ],
    )?;
    transaction.execute(
        "INSERT INTO input_submitted(session_id,id) VALUES(?1,?2)",
        params![session, message.id],
    )?;
    Ok(())
}
