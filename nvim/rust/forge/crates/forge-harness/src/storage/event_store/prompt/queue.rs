//! Translate user queue operations at the canonical prompt transaction boundary.

use std::{collections::HashSet, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ExchangeId, SubmissionId};
use rusqlite::Connection;

use crate::attachment::{AttachmentSelection, PromptDraft};
use crate::exchange::{
    HistoryDisposition,
    command::{InputId, QueuedModelSettings},
};
use crate::input::{
    InputDelivery, InputDraft, InputIntent, InputMessage, InputPurpose, InputRoute, InputSnapshot,
    SessionInputQueue,
};
use crate::provider::{
    SessionId, ThreadOwner,
    submission::{SubmissionRecord, SubmissionRetirement, SubmissionState, SubmissionStore},
};

use super::super::{exchange::ExchangeOwner, turn::InterruptionCause};
use super::{
    Admission, AdmissionOutcome, Attachment, AttachmentDetails, CopySource, Delivery, Draft,
    Prompt, PromptKey, State, Submission, Transition,
};

/// Bind one session's canonical prompt operations to the caller's SQLite transaction.
pub(crate) struct PromptQueue<'transaction> {
    pub(crate) connection: &'transaction Connection,
    pub(crate) session_id: &'transaction SessionId,
}

/// Report whether the owner should publish a new queue entry after commit.
#[derive(Debug, Eq, PartialEq)]
pub(crate) enum AdmissionResult {
    Inserted,
    Existing,
}

/// Retain original receipt context for writing acceptance to the correct exchange.
pub(crate) struct RecoveredAcceptance<'receipt> {
    pub(crate) input_id: &'receipt InputId,
    pub(crate) exchange_id: &'receipt ExchangeId,
    pub(crate) message: &'receipt InputMessage,
    pub(crate) receipt: &'receipt SubmissionRecord,
}

pub(super) struct AdmissionContent {
    pub(super) draft: Draft,
    pub(super) submission: Submission,
    pub(super) delivery_attachments: Option<Vec<Attachment>>,
}

impl PromptQueue<'_> {
    /// Admit the authored draft and queue delivery in one transaction.
    ///
    /// An exact retry leaves the queue untouched, including after settlement. The attachment
    /// resolver may register metadata in the same transaction. Roll it back on error.
    pub(crate) fn admit(
        &self,
        message: &InputMessage,
        authored: Option<&PromptDraft>,
        ordinal: u64,
        attachment_id: impl FnMut(&AttachmentSelection) -> Result<String>,
    ) -> Result<AdmissionResult> {
        let source = message
            .source_prompt()
            .map(|id| {
                Ok::<_, anyhow::Error>(CopySource {
                    id: InputId::new(id)?,
                    resend_receipt: message.resend_receipt().cloned(),
                })
            })
            .transpose()?;
        ensure!(
            message.delivery() == InputDelivery::Queued
                || source.is_some() && message.delivery() == InputDelivery::Failed,
            "new prompt must be queued or a retracted copy",
        );
        let content = admission_content(message, authored, attachment_id)?;
        let id = InputId::new(&message.id)?;
        let outcome = self.key(&id).admit(
            self.connection,
            &content.draft,
            Some(Admission {
                intent: message.intent.clone(),
                ordinal,
                submission: &content.submission,
                delivery_attachments: content.delivery_attachments.as_deref(),
            }),
        )?;
        if let (AdmissionOutcome::Inserted(_), Some(source)) = (&outcome, source) {
            let key = self.key(&id);
            key.attribute_copy(self.connection, source)?;
            if let Some(error) = message.error() {
                key.transition(self.connection, Transition::Fail(error.to_owned()))?;
            }
        }
        Ok(match outcome {
            AdmissionOutcome::Inserted(_) => AdmissionResult::Inserted,
            AdmissionOutcome::Replayed(_) => AdmissionResult::Existing,
        })
    }

    /// Save a local command or displaced draft for recall using its own stable ID.
    pub(crate) fn remember(
        &self,
        id: &InputId,
        draft: &PromptDraft,
        attachment_id: impl FnMut(&AttachmentSelection) -> Result<String>,
    ) -> Result<()> {
        self.key(id)
            .admit(self.connection, &storage_draft(draft, attachment_id)?, None)?;
        Ok(())
    }

    /// Save a delivery edit without changing the prompt's authored recall entry.
    pub(crate) fn edit(
        &self,
        message: &InputMessage,
        attachment_id: impl FnMut(&AttachmentSelection) -> Result<String>,
    ) -> Result<()> {
        let submission = submission(message)?;
        let draft = PromptDraft {
            text: message.text.clone(),
            attachments: message
                .attachments
                .iter()
                .cloned()
                .map(serde_json::from_value)
                .collect::<serde_json::Result<_>>()?,
        };
        let id = InputId::new(&message.id)?;
        self.key(&id).edit(
            self.connection,
            &storage_draft(&draft, attachment_id)?,
            submission,
        )
    }

    /// Record active prompt positions and current dispatch intent before publishing the queue.
    pub(crate) fn reorder<'prompt>(
        &self,
        order: impl IntoIterator<Item = &'prompt InputMessage>,
    ) -> Result<()> {
        for (ordinal, message) in order.into_iter().enumerate() {
            ensure!(
                matches!(message.purpose, InputPurpose::User),
                "generated input has no prompt row"
            );
            self.key(&InputId::new(&message.id)?).set_queue_order(
                self.connection,
                u64::try_from(ordinal)?,
                Some(&message.intent),
            )?;
        }
        Ok(())
    }

    /// Record an active queue phase under the current exchange and its exact receipt.
    ///
    /// Use the same transaction as the exchange opening or acceptance. Unknown keeps the
    /// sending row and the receipt the owner must reconcile before an explicit retry.
    pub(crate) fn record_delivery(
        &self,
        message: &InputMessage,
        exchange_id: Option<&ExchangeId>,
    ) -> Result<()> {
        ensure!(
            matches!(message.purpose, InputPurpose::User),
            "generated input has no prompt row"
        );
        let id = InputId::new(&message.id)?;
        let receipt = message
            .submission_id()
            .map(SubmissionId::try_from)
            .transpose()?;
        let transition = match message.delivery() {
            InputDelivery::Queued => Transition::Queue,
            InputDelivery::Delivering | InputDelivery::Unknown => Transition::Send {
                exchange_id: exchange_id.context("sending prompt requires an exchange")?,
                delivery: Delivery {
                    route: message.route().context("sending prompt requires a route")?,
                    receipt,
                },
            },
            InputDelivery::Accepted => Transition::Accept {
                exchange_id: exchange_id.context("accepted prompt requires an exchange")?,
                route: message
                    .route()
                    .context("accepted prompt requires a route")?,
                receipt: receipt.context("accepted prompt requires a receipt")?,
            },
            InputDelivery::Failed => Transition::Fail(
                message
                    .error()
                    .context("failed prompt requires a reason")?
                    .to_owned(),
            ),
        };
        self.key(&id).transition(self.connection, transition)
    }

    /// Remove an unsent prompt or settle a send whose exact receipt was discarded.
    pub(crate) fn remove(&self, id: &InputId, discarded: Option<&SubmissionId>) -> Result<()> {
        let transition = discarded.map_or(Transition::Remove, Transition::Discard);
        self.key(id).transition(self.connection, transition)
    }

    /// Reconcile local active rows and construct a fresh queue paused under the caller's revision.
    ///
    /// Supply a nonzero revision reserved for this owner. The acceptance callback commits any
    /// missing exchange evidence in the same transaction. Roll back on any recovery error.
    pub(crate) fn restore(
        &self,
        submissions: &Arc<SubmissionStore>,
        owner_revision: u64,
        mut attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
        mut accept: impl FnMut(RecoveredAcceptance<'_>) -> Result<()>,
    ) -> Result<InputSnapshot> {
        ensure!(
            !self.connection.is_autocommit(),
            "prompt recovery requires an owner transaction"
        );
        ensure!(
            owner_revision > 0,
            "prompt recovery requires a fresh owner revision"
        );
        let owner = ThreadOwner::root(self.session_id.as_str());
        let mut messages = Vec::new();
        let mut automatic = HashSet::new();
        for prompt in super::restore_queue(self.connection, self.session_id)? {
            let was_automatic = prompt.intent == Some(InputIntent::Auto);
            if let Some(message) = self.restore_message(
                prompt,
                submissions,
                &owner,
                owner_revision,
                &mut attachment,
                &mut accept,
            )? {
                if was_automatic {
                    automatic.insert(message.id.clone());
                }
                messages.push(message);
            }
        }
        let order: std::collections::HashMap<_, _> =
            super::restore_queue(self.connection, self.session_id)?
                .into_iter()
                .enumerate()
                .map(|(position, prompt)| (prompt.id.as_str().to_owned(), position))
                .collect();
        messages.sort_by_key(|message| order.get(&message.id).copied());
        let automatic: Vec<_> = messages
            .iter()
            .map(|message| automatic.contains(&message.id))
            .collect();
        let mut snapshot = InputSnapshot {
            suspended: !messages.is_empty(),
            messages,
            revision: owner_revision,
            control_revision: owner_revision,
            control_operation_id: None,
        };
        if SessionInputQueue::restore_stop_order(&mut snapshot, &automatic) {
            self.reorder(&snapshot.messages)?;
        }
        Ok(snapshot)
    }

    fn restore_message(
        &self,
        mut prompt: Prompt,
        submissions: &Arc<SubmissionStore>,
        owner: &ThreadOwner,
        revision: u64,
        mut attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
        mut accept: impl FnMut(RecoveredAcceptance<'_>) -> Result<()>,
    ) -> Result<Option<InputMessage>> {
        if prompt.state == State::Queued
            && let Some(receipt) = prompt
                .submission
                .as_ref()
                .and_then(|submission| submission.source_prompt.as_ref()?.resend_receipt.as_ref())
            && matches!(
                submissions.submission(receipt.as_str())?.record()?.delivery,
                SubmissionState::Accepted { .. }
            )
        {
            self.key(&prompt.id)
                .transition(self.connection, Transition::Remove)?;
            return Ok(None);
        }
        if prompt.state == State::Queued
            && let Some(receipt) =
                submissions.stop_restoration_receipt(owner, prompt.id.as_str())?
        {
            // A prepared receipt can retire before history binds it to an exchange.
            return self
                .recover_copy(&prompt, revision, &receipt, false, attachment)
                .map(Some);
        }
        if prompt.state == State::Sending {
            let key = self.key(&prompt.id);
            let delivery = prompt
                .delivery()
                .context("sending prompt is missing its route")?;
            let transition = if let Some(receipt) = &delivery.receipt {
                let submission = submissions.submission(receipt.as_str())?;
                let record = submission.record()?;
                ensure!(
                    record.request.harness_session_id == self.session_id.as_str()
                        && record.input_message_id.as_deref() == Some(prompt.id.as_str()),
                    "prompt receipt belongs to another input",
                );
                match &record.delivery {
                    SubmissionState::Accepted { .. } => {
                        let exchange_id = prompt
                            .exchange_id
                            .as_ref()
                            .context("sending prompt has no exchange")?;
                        let message = self.message(
                            &prompt,
                            revision,
                            &mut attachment,
                            InputDelivery::Accepted,
                        )?;
                        accept(RecoveredAcceptance {
                            input_id: &prompt.id,
                            exchange_id,
                            message: &message,
                            receipt: &record,
                        })?;
                        key.transition(
                            self.connection,
                            Transition::Accept {
                                exchange_id,
                                route: delivery.route,
                                receipt: receipt.clone(),
                            },
                        )?;
                        return Ok(None);
                    }
                    SubmissionState::Sending { .. } => {
                        return self
                            .message(&prompt, revision, attachment, InputDelivery::Unknown)
                            .map(Some);
                    }
                    SubmissionState::Discarded => {
                        if record.resends_after_stop() {
                            return self
                                .recover_copy(&prompt, revision, receipt, true, attachment)
                                .map(Some);
                        }
                        key.transition(self.connection, Transition::Discard(receipt))?;
                        return Ok(None);
                    }
                    SubmissionState::Cancelled if record.restores_draft_after_stop() => {
                        return self
                            .recover_copy(&prompt, revision, receipt, false, attachment)
                            .map(Some);
                    }
                    SubmissionState::Prepared | SubmissionState::Cancelled
                        if record.returns_to_queue() =>
                    {
                        Transition::Queue
                    }
                    SubmissionState::Prepared | SubmissionState::Cancelled => {
                        let exchange_id = prompt
                            .exchange_id
                            .as_ref()
                            .context("sending prompt has no exchange")?;
                        if delivery.route == InputRoute::Turn
                            && self.interrupted_opening(exchange_id, &prompt.id)?
                        {
                            // The original prompt remains visible on its interrupted exchange.
                            if record.delivery == SubmissionState::Prepared {
                                ensure!(
                                    matches!(
                                        submission.retire_prepared_attempt(&record.attempt_id)?,
                                        SubmissionRetirement::Cancelled
                                    ),
                                    "interrupted prompt no longer owns its prepared receipt",
                                );
                            }
                            key.transition(self.connection, Transition::Discard(receipt))?;
                            return Ok(None);
                        }
                        Transition::Fail(
                            "Interrupted before provider dispatch. Retry explicitly.".into(),
                        )
                    }
                }
            } else {
                Transition::Queue
            };
            key.transition(self.connection, transition)?;
            prompt = key
                .get(self.connection)?
                .context("restored prompt disappeared")?;
        }
        let phase = match prompt.state {
            State::Queued => InputDelivery::Queued,
            State::Failed => InputDelivery::Failed,
            _ => anyhow::bail!("settled prompt entered the restored queue"),
        };
        self.message(&prompt, revision, attachment, phase).map(Some)
    }

    /// Check durable owner-loss evidence for the opening prompt under this exact exchange.
    fn interrupted_opening(&self, exchange_id: &ExchangeId, input_id: &InputId) -> Result<bool> {
        let owner = ExchangeOwner {
            session_id: self.session_id.as_str(),
            exchange_id: exchange_id.as_str(),
        };
        if owner.finalization_cause(self.connection)? != Some(InterruptionCause::OwnerLost)
            || owner.disposition(self.connection, i64::MAX)? != HistoryDisposition::Current
        {
            return Ok(false);
        }
        Ok(self.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened'
               AND json_extract(details, '$.prompt_id') = ?3)",
            (owner.session_id, owner.exchange_id, input_id.as_str()),
            |row| row.get(0),
        )?)
    }

    fn recover_copy(
        &self,
        original: &Prompt,
        revision: u64,
        receipt: &SubmissionId,
        resend: bool,
        attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
    ) -> Result<InputMessage> {
        let draft = original.delivery_draft(self.connection)?;
        let queued = original.state == State::Queued;
        let phase = if queued {
            InputDelivery::Queued
        } else {
            InputDelivery::Delivering
        };
        let mut copy = self.message(original, revision, attachment, phase)?;
        if resend {
            copy.queue_resend(receipt.clone(), false);
        } else {
            copy = copy.retracted_copy(format!("retracted:{}", receipt.as_str()));
        }
        copy.revision = revision;
        let id = InputId::new(&copy.id)?;
        let source = InputId::new(
            copy.source_prompt()
                .context("recovered copy has no source")?,
        )?;
        let key = self.key(&id);
        let submission = submission(&copy)?;
        let ordinal = if !resend && original.intent == Some(crate::input::InputIntent::Auto) {
            let last: i64 = self.connection.query_row(
                "SELECT max(ordinal) FROM prompt WHERE session_id = ?1 AND state IN ('queued', 'sending', 'failed')",
                [self.session_id.as_str()], |row| row.get(0),
            )?;
            u64::try_from(last)?
                .checked_add(1)
                .context("prompt order exhausted")?
        } else {
            original.ordinal.context("sending prompt has no position")?
        };
        key.admit(
            self.connection,
            &draft,
            Some(Admission {
                intent: copy.intent.clone(),
                ordinal,
                submission: &submission,
                delivery_attachments: None,
            }),
        )?;
        key.attribute_copy(
            self.connection,
            CopySource {
                id: source,
                resend_receipt: copy.resend_receipt().cloned(),
            },
        )?;
        if let Some(error) = copy.error() {
            key.transition(self.connection, Transition::Fail(error.to_owned()))?;
        }
        let retirement = if queued {
            Transition::Remove
        } else {
            Transition::Discard(receipt)
        };
        self.key(&original.id)
            .transition(self.connection, retirement)?;
        Ok(copy)
    }

    fn key<'key>(&'key self, id: &'key InputId) -> PromptKey<'key> {
        PromptKey {
            session_id: self.session_id,
            id,
        }
    }

    fn message(
        &self,
        prompt: &Prompt,
        revision: u64,
        attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
        phase: InputDelivery,
    ) -> Result<InputMessage> {
        let input = prompt
            .submission()
            .context("active prompt has no delivery input")?;
        let draft = composer_draft(prompt.delivery_draft(self.connection)?, attachment)?;
        let delivery = prompt.delivery();
        let error = match phase {
            InputDelivery::Unknown => {
                Some("Delivery unconfirmed. Retry may send this prompt again.".into())
            }
            InputDelivery::Failed => Some(
                prompt
                    .failure()
                    .context("failed prompt has no reason")?
                    .to_owned(),
            ),
            _ => None,
        };
        let mut message = InputMessage::restore_prompt(
            InputDraft {
                id: prompt.id.as_str().to_owned(),
                text: draft.text,
                purpose: InputPurpose::User,
                intent: prompt
                    .intent
                    .clone()
                    .context("active prompt has no intent")?,
                attachments: draft
                    .attachments
                    .into_iter()
                    .map(serde_json::to_value)
                    .collect::<serde_json::Result<_>>()?,
                config: input.config.as_ref().map(QueuedModelSettings::encode),
            },
            revision,
            input.turn.clone(),
            phase,
            delivery.map(|delivery| delivery.route),
            delivery.and_then(|delivery| delivery.receipt.clone()),
            error,
        )?;
        if let Some(source) = prompt
            .submission
            .as_ref()
            .and_then(|submission| submission.source_prompt.as_ref())
        {
            message
                .restore_copy_source(source.id.as_str().to_owned(), source.resend_receipt.clone());
        }
        Ok(message)
    }
}

/// Load cross-session authored drafts in reverse recall order for the composer.
///
/// The resolver projects retained metadata into the editor's selection identity and media type.
pub(crate) fn recall(
    connection: &Connection,
    before: Option<i64>,
    limit: usize,
    mut attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
) -> Result<Vec<(i64, PromptDraft)>> {
    super::recall(connection, before, limit)?
        .into_iter()
        .map(|entry| {
            Ok((
                entry.recall_order,
                composer_draft(entry.draft(connection)?, &mut attachment)?,
            ))
        })
        .collect()
}

/// Prepare the exact content used by admission and retries before writing either projection.
pub(super) fn admission_content(
    message: &InputMessage,
    authored: Option<&PromptDraft>,
    mut attachment_id: impl FnMut(&AttachmentSelection) -> Result<String>,
) -> Result<AdmissionContent> {
    let delivery = PromptDraft {
        text: message.text.clone(),
        attachments: message
            .attachments
            .iter()
            .cloned()
            .map(serde_json::from_value)
            .collect::<serde_json::Result<_>>()?,
    };
    if let Some(authored) = authored {
        validate_spans(authored)?;
        validate_spans(&delivery)?;
    }
    let authored = authored.unwrap_or(&delivery);
    let mut submission = submission(message)?;
    if delivery.text != authored.text {
        submission.text = Some(delivery.text.clone());
    }
    let draft = storage_draft(authored, &mut attachment_id)?;
    let delivery_attachments = if delivery.attachments != authored.attachments {
        Some(storage_draft(&delivery, &mut attachment_id)?.attachments)
    } else {
        None
    };
    Ok(AdmissionContent {
        draft,
        submission,
        delivery_attachments,
    })
}

fn validate_spans(draft: &PromptDraft) -> Result<()> {
    for selection in &draft.attachments {
        ensure!(
            !selection.label.is_empty()
                && draft.text.get(selection.start..selection.end) == Some(selection.label.as_str()),
            "prompt attachment span does not address its label"
        );
    }
    Ok(())
}

fn submission(message: &InputMessage) -> Result<Submission> {
    ensure!(
        matches!(message.purpose, InputPurpose::User),
        "generated input has no prompt row"
    );
    Ok(Submission {
        text: None,
        config: message
            .config
            .clone()
            .map(QueuedModelSettings::decode)
            .transpose()?,
        turn: message.turn().cloned().map(Box::new),
    })
}

pub(super) fn storage_draft(
    draft: &PromptDraft,
    mut attachment_id: impl FnMut(&AttachmentSelection) -> Result<String>,
) -> Result<Draft> {
    let attachments = draft
        .attachments
        .iter()
        .map(|selected| {
            Ok(Attachment {
                artifact_id: attachment_id(selected)?,
                details: AttachmentDetails {
                    selection_id: Some(selected.id.clone()),
                    name: selected.name.clone(),
                    label: selected.label.clone(),
                    start: selected.start,
                    end: selected.end,
                },
            })
        })
        .collect::<Result<_>>()?;
    Ok(Draft {
        text: draft.text.clone(),
        attachments,
    })
}

pub(super) fn composer_draft(
    draft: Draft,
    mut attachment: impl FnMut(&str, &str, &str) -> Result<(String, String)>,
) -> Result<PromptDraft> {
    let attachments = draft
        .attachments
        .into_iter()
        .map(|linked| {
            let AttachmentDetails {
                selection_id,
                name,
                label,
                start,
                end,
            } = linked.details;
            let (id, media_type) = attachment(
                &linked.artifact_id,
                selection_id.as_deref().unwrap_or(&linked.artifact_id),
                &name,
            )?;
            Ok(AttachmentSelection {
                id,
                name,
                label,
                media_type,
                start,
                end,
            })
        })
        .collect::<Result<_>>()?;
    Ok(PromptDraft {
        text: draft.text,
        attachments,
    })
}
