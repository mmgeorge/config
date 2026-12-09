use std::{path::Path, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{DeliveryAttemptId, InvocationScope, SubmissionId, forge::TurnKind};
use rusqlite::Connection;

use crate::attachment::PromptDraft;
use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};
use crate::provider::{
    ScopeOwner, SessionId,
    session_execution::AcceptedInputDelivery,
    submission::{SendAttemptState, Submission, SubmissionRecord, SubmissionStore},
};
use crate::storage::{
    SqliteStore, pending_messages,
    writer::{HistoryWriter, WriteScope},
};

use super::super::authored_prompt;

impl SqliteStore {
    /// Load the exact provider receipt that owns a canonical input observation.
    pub(crate) fn event_prompt_receipt(
        root: &Path,
        receipt: &SubmissionId,
    ) -> Result<SubmissionRecord> {
        let trace = Arc::new(crate::trace::TraceStore::open(root)?);
        SubmissionStore::open(root, trace)?
            .submission(receipt.as_str())?
            .record()
    }

    /// Retain an eligible ordinary steer before its adapter can dispatch it.
    ///
    /// The bridge has already admitted the invocation and bound the exact
    /// attempt. Generated inputs are owned by their original producers.
    pub(crate) async fn persist_provider_steering_claim(
        root: &Path,
        scope: InvocationScope,
        submission: Arc<Submission>,
        attempt_id: DeliveryAttemptId,
    ) -> Result<()> {
        let record = submission.record()?;
        let owner = scope.owner();
        ensure!(
            record.request.owner()? == owner
                && record.attempt_id == attempt_id
                && record.delivery == SendAttemptState::Prepared
                && record.steering_target() == Some((&scope, AcceptedInputDelivery::Steering)),
            "steering receipt has no prepared target for this turn"
        );
        let Some(id) = record.input_message_id.filter(|_| {
            matches!(
                record.request.input.turn().kind(),
                TurnKind::UserMessage { .. } | TurnKind::PlanDiscussion { .. }
            )
        }) else {
            return Ok(());
        };
        let session_id = owner.session_id().as_str().to_owned();
        let message = pending_messages::PendingMessage::prepare_steering(
            id,
            session_id.clone(),
            &record.request.input,
            scope.exchange_id.as_str(),
        )?;
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit_scoped(
                WriteScope::Session(session_id),
                move |transaction| {
                    let current = submission.record()?;
                    ensure!(
                        current.attempt_id == attempt_id
                            && current.delivery == SendAttemptState::Prepared
                            && current.steering_target()
                                == Some((&scope, AcceptedInputDelivery::Steering)),
                        "steering claim lost its prepared attempt before commit"
                    );
                    transaction.ensure_pending(message)
                },
            )
        })
        .await?
    }

    /// Load the exact pending draft transferred to a parked exchange.
    pub(crate) fn load_transferred_steer_draft(
        connection: &Connection,
        session: &str,
        id: &str,
    ) -> Result<InputMessage> {
        let pending = pending_messages::load(connection, session, id)?
            .context("replacement steer has no pending input")?;
        Self::decode_transferred_steer_draft(&pending)
    }

    /// Decode the authored input retained by a transferred steer.
    pub(crate) fn decode_transferred_steer_draft(
        pending: &pending_messages::PendingMessage,
    ) -> Result<InputMessage> {
        let (input, source) = pending.decode()?.into_input_and_source()?;
        ensure!(
            matches!(source, pending_messages::PendingSource::Steering { .. }),
            "replacement draft has a different pending input source"
        );
        let mut message = InputMessage::queued(InputDraft {
            id: pending.id.clone(),
            text: input.text(),
            purpose: InputPurpose::User,
            intent: InputIntent::Auto,
            attachments: input
                .attachments()
                .iter()
                .map(|attachment| serde_json::to_value(attachment.path()))
                .collect::<serde_json::Result<_>>()?,
            config: None,
        });
        if let Some(prompt) = input.authored_prompt_id() {
            message.bind_prompt(prompt);
        }
        Ok(message)
    }

    /// Save a composer draft for recall independently of queue ownership.
    pub(in crate::storage) fn remember_event_prompt(
        &mut self,
        session: &str,
        workspace: &Path,
        draft: &PromptDraft,
    ) -> Result<()> {
        let session_id = SessionId::from(session);
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        authored_prompt::insert(&transaction, &session_id, workspace, draft)?;
        Ok(transaction.commit()?)
    }

    /// Read retained user submissions in recall order.
    pub(in crate::storage) fn list_event_prompts(&self) -> Result<Vec<PromptDraft>> {
        let mut drafts = Vec::new();
        let mut cursor = None;
        while let Some((id, draft)) = authored_prompt::recall(&self.connection, cursor)? {
            cursor = Some(id.get());
            drafts.push(draft);
        }
        Ok(drafts)
    }

    /// Read one retained submission using the global exclusive recall cursor.
    pub(crate) fn recall_event_prompt(
        &self,
        before: Option<i64>,
    ) -> Result<Option<(i64, PromptDraft)>> {
        self.read_snapshot(|| {
            Ok(authored_prompt::recall(&self.connection, before)?
                .map(|(id, draft)| (id.get(), draft)))
        })
    }
}
