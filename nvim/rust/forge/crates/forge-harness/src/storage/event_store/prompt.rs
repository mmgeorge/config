use anyhow::{Context, Result, ensure};
use forge_provider_api::{ExchangeId, SubmissionId, forge::TurnInput};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};

use crate::exchange::command::{InputId, QueuedModelSettings};
use crate::input::{InputIntent, InputRoute};
use crate::provider::SessionId;

use super::{artifact, content};

pub(super) mod generated;
mod live;
pub(crate) mod queue;
pub(super) use live::adoption_attachments;

/// Retain an attachment's composer placement independently of its detected media type.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct AttachmentDetails {
    /// File-backed selection used by the editor to reopen this artifact under its original name.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) selection_id: Option<String>,
    /// Original file name shown by the composer.
    pub(super) name: String,
    /// Literal label in the composer body.
    pub(super) label: String,
    /// Inclusive UTF-8 byte offset of the label.
    pub(super) start: usize,
    /// Exclusive UTF-8 byte offset of the label.
    pub(super) end: usize,
}

/// Reference retained bytes with the metadata needed to reconstruct the authored draft.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub(super) struct Attachment {
    pub(super) artifact_id: String,
    pub(super) details: AttachmentDetails,
}

/// Hold original composer content or a full replacement for delivery.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub(super) struct Draft {
    pub(super) text: String,
    pub(super) attachments: Vec<Attachment>,
}

/// Keep delivery inputs that differ from the authored composer draft.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(super) struct Submission {
    /// Expanded or edited text. Omit to deliver the authored text.
    pub(super) text: Option<String>,
    /// Per-input model choices.
    pub(super) config: Option<QueuedModelSettings>,
    /// Typed user-input context, such as a Status diff request.
    pub(super) turn: Option<Box<TurnInput>>,
}

/// Retain the selected route and the receipt once the provider journal binds it.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct Delivery {
    pub(super) route: InputRoute,
    pub(super) receipt: Option<SubmissionId>,
}

/// Record only durable queue and delivery facts. The owner retains live queue controls.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum State {
    RecallOnly,
    Queued,
    Sending,
    Accepted,
    Failed,
    Removed,
}

/// Describe the initial dispatch intent, ordinal and delivery inputs of a submitted draft.
pub(super) struct Admission<'draft> {
    pub(super) intent: InputIntent,
    pub(super) ordinal: u64,
    pub(super) submission: &'draft Submission,
    pub(super) delivery_attachments: Option<&'draft [Attachment]>,
}

/// Address a prompt in the owning session, independently of a provider receipt.
pub(super) struct PromptKey<'key> {
    pub(super) session_id: &'key SessionId,
    pub(super) id: &'key InputId,
}

/// Expose the current durable state of one saved prompt without reading its body or attachments.
#[derive(Debug)]
pub(super) struct Prompt {
    pub(super) id: InputId,
    pub(super) recall_order: i64,
    pub(super) session_id: SessionId,
    pub(super) state: State,
    pub(super) intent: Option<InputIntent>,
    pub(super) ordinal: Option<u64>,
    pub(super) exchange_id: Option<ExchangeId>,
    body_stream_id: String,
    submission: Option<SavedSubmission>,
}

/// Locate one authored draft in cross-session recall without loading its delivery payload.
#[derive(Debug)]
pub(super) struct RecallEntry {
    pub(super) id: InputId,
    pub(super) session_id: SessionId,
    pub(super) recall_order: i64,
    body_stream_id: String,
}

/// Distinguish a newly saved prompt from a transport retry, which must not dispatch again.
#[derive(Debug)]
pub(super) enum AdmissionOutcome {
    Inserted(Prompt),
    Replayed(Prompt),
}

/// Supply the durable fields of the next delivery phase.
pub(super) enum Transition<'phase> {
    Queue,
    Send {
        exchange_id: &'phase ExchangeId,
        delivery: Delivery,
    },
    Accept {
        exchange_id: &'phase ExchangeId,
        route: InputRoute,
        receipt: SubmissionId,
    },
    Fail(String),
    Remove,
    Discard(&'phase SubmissionId),
    Adopt {
        exchange_id: &'phase ExchangeId,
        discarded: Option<&'phase SubmissionId>,
    },
}

#[derive(Debug, Deserialize, Serialize)]
struct SavedSubmission {
    original_fingerprint: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    source_prompt: Option<CopySource>,
    input: Submission,
    edited_attachments: bool,
    delivery: Option<Delivery>,
    failure: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct CopySource {
    id: InputId,
    resend_receipt: Option<SubmissionId>,
}

const COLUMNS: &str =
    "id, recall_order, session_id, state, intent, ordinal, exchange_id, body_stream_id, submission";
const AUTHORED_ATTACHMENT: &str = "attachment";
const EDITED_ATTACHMENT: &str = "delivery_attachment";

impl PromptKey<'_> {
    /// Save a new draft or replay the exact admission. Roll back the transaction on error.
    ///
    /// Exact retry compares the immutable authored draft, initial intent and delivery inputs.
    /// The caller supplies the current candidate queue position, which can change on retry.
    pub(super) fn admit(
        &self,
        transaction: &Connection,
        draft: &Draft,
        admission: Option<Admission<'_>>,
    ) -> Result<AdmissionOutcome> {
        ensure!(
            !transaction.is_autocommit(),
            "prompt admission requires a write transaction"
        );
        let active: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
            [self.session_id.as_str()],
            |row| row.get(0),
        )?;
        ensure!(active, "prompt session is unavailable");
        // Compare the original request before applying any writes to an existing prompt.
        let fingerprint = admission
            .as_ref()
            .map(|admission| {
                admission_fingerprint(
                    draft,
                    &admission.intent,
                    admission.submission,
                    admission.delivery_attachments,
                )
            })
            .transpose()?;
        if let Some(existing) = by_id(transaction, self.id)? {
            ensure!(
                existing.session_id == *self.session_id,
                "prompt ID belongs to another session"
            );
            let exact = match (&existing.submission, fingerprint.as_deref()) {
                (Some(submission), Some(fingerprint)) => {
                    submission.original_fingerprint == fingerprint
                }
                (None, None) => existing.authored_draft(transaction)? == *draft,
                _ => false,
            };
            ensure!(exact, "prompt ID was already used for another admission");
            return Ok(AdmissionOutcome::Replayed(existing));
        }

        // Retain the authored draft and its initial delivery metadata in one transaction.
        let delivery_attachments = admission
            .as_ref()
            .and_then(|request| request.delivery_attachments);
        let stream_id = format!("prompt:{}", self.id.as_str());
        let (state, intent, ordinal, submission) = match (admission, fingerprint) {
            (Some(admission), Some(original_fingerprint)) => {
                let submission = SavedSubmission {
                    original_fingerprint,
                    source_prompt: None,
                    input: admission.submission.clone(),
                    edited_attachments: delivery_attachments.is_some(),
                    delivery: None,
                    failure: None,
                };
                (
                    State::Queued,
                    Some(intent_name(&admission.intent)),
                    Some(i64::try_from(admission.ordinal)?),
                    Some(serde_json::to_string(&submission)?),
                )
            }
            _ => (State::RecallOnly, None, None, None),
        };
        transaction.execute(
            "INSERT INTO prompt (id, session_id, body_stream_id, state, intent, ordinal, submission)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)",
            params![self.id.as_str(), self.session_id.as_str(), stream_id, state.as_str(), intent, ordinal, submission],
        )?;
        if !draft.text.is_empty() {
            content::append(transaction, &stream_id, 0, &draft.text)?;
        }
        write_attachments(
            transaction,
            self.id,
            AUTHORED_ATTACHMENT,
            &draft.attachments,
        )?;
        if let Some(attachments) = delivery_attachments {
            write_attachments(transaction, self.id, EDITED_ATTACHMENT, attachments)?;
        }
        Ok(AdmissionOutcome::Inserted(self.required(transaction)?))
    }

    /// Look up current state in this session. A globally valid ID owned elsewhere is hidden.
    pub(super) fn get(&self, transaction: &Connection) -> Result<Option<Prompt>> {
        let mut statement = transaction.prepare(&format!(
            "SELECT {COLUMNS} FROM prompt WHERE id = ?1 AND session_id = ?2",
        ))?;
        let mut rows = statement.query(params![self.id.as_str(), self.session_id.as_str()])?;
        rows.next()?.map(decode).transpose()
    }

    fn attribute_copy(&self, transaction: &Connection, source: CopySource) -> Result<()> {
        ensure!(source.id != *self.id, "prompt cannot be a copy of itself");
        ensure!(
            by_id(transaction, &source.id)?
                .is_some_and(|prompt| prompt.session_id == *self.session_id),
            "copy source belongs to another prompt session",
        );
        let prompt = self.required(transaction)?;
        let mut submission = prompt.submission.context("prompt copy has no submission")?;
        ensure!(
            submission
                .source_prompt
                .as_ref()
                .is_none_or(|prior| prior == &source),
            "prompt copy attribution changed",
        );
        submission.source_prompt = Some(source);
        self.save_phase(
            transaction,
            prompt.state,
            prompt.exchange_id.as_ref(),
            &submission,
        )
    }

    /// Replace a waiting prompt's delivery content while preserving the original recall entry.
    ///
    /// Editing a failed prompt makes it queued. Roll back the transaction on error.
    pub(super) fn edit(
        &self,
        transaction: &Connection,
        draft: &Draft,
        mut input: Submission,
    ) -> Result<()> {
        ensure!(
            !transaction.is_autocommit(),
            "prompt editing requires a write transaction"
        );
        let prompt = self.required(transaction)?;
        ensure!(
            matches!(prompt.state, State::Queued | State::Failed),
            "prompt is no longer editable"
        );
        let mut submission = prompt
            .submission
            .context("queued prompt has no submission")?;
        input.text.get_or_insert_with(|| draft.text.clone());
        submission.input = input;
        submission.edited_attachments = true;
        submission.delivery = None;
        submission.failure = None;
        transaction.execute(
            "DELETE FROM artifact_reference WHERE owner_kind = 'prompt' AND owner_id = ?1 AND role = ?2",
            params![self.id.as_str(), EDITED_ATTACHMENT],
        )?;
        write_attachments(transaction, self.id, EDITED_ATTACHMENT, &draft.attachments)?;
        self.save_phase(transaction, State::Queued, None, &submission)
    }

    /// Change position within the active queue. Apply all related positions in one transaction.
    pub(super) fn set_ordinal(&self, transaction: &Connection, ordinal: u64) -> Result<()> {
        self.set_queue_order(transaction, ordinal, None)
    }

    /// Commit queue placement and any new dispatch intent without changing the original admission.
    fn set_queue_order(
        &self,
        transaction: &Connection,
        ordinal: u64,
        intent: Option<&InputIntent>,
    ) -> Result<()> {
        ensure!(
            !transaction.is_autocommit(),
            "prompt reordering requires a write transaction"
        );
        let changed = transaction.execute(
            "UPDATE prompt SET ordinal = ?3, intent = COALESCE(?4, intent)
             WHERE id = ?1 AND session_id = ?2
             AND state IN ('queued', 'sending', 'failed')",
            params![
                self.id.as_str(),
                self.session_id.as_str(),
                i64::try_from(ordinal)?,
                intent.map(intent_name)
            ],
        )?;
        ensure!(changed == 1, "prompt is outside the session's active queue");
        Ok(())
    }

    /// Commit a delivery transition under the session owner, retaining the same prompt identity.
    ///
    /// Recovery can requeue a sending prompt. Failed prompts require a deliberate queue
    /// transition, and accepted or removed prompts cannot reenter the queue.
    pub(super) fn transition(
        &self,
        transaction: &Connection,
        transition: Transition<'_>,
    ) -> Result<()> {
        ensure!(
            !transaction.is_autocommit(),
            "prompt delivery requires a write transaction"
        );
        let prompt = self.required(transaction)?;
        if prompt.state == State::Removed && matches!(transition, Transition::Remove) {
            return Ok(());
        }
        let mut submission = prompt
            .submission
            .context("recall-only prompt has no delivery")?;
        let (state, exchange_id) = match transition {
            Transition::Queue if prompt.state == State::Queued => return Ok(()),
            Transition::Queue if matches!(prompt.state, State::Failed | State::Sending) => {
                submission.delivery = None;
                submission.failure = None;
                (State::Queued, None)
            }
            Transition::Send {
                exchange_id,
                mut delivery,
            } if prompt.state == State::Queued
                || (prompt.state == State::Sending
                    && prompt.exchange_id.as_ref() == Some(exchange_id)) =>
            {
                if let Some(previous) = &submission.delivery {
                    ensure!(
                        delivery.route == previous.route,
                        "prompt send route changed"
                    );
                    if let Some(receipt) = &previous.receipt {
                        ensure!(
                            delivery
                                .receipt
                                .as_ref()
                                .is_none_or(|candidate| candidate == receipt),
                            "prompt send receipt changed",
                        );
                        delivery.receipt = Some(receipt.clone());
                    }
                }
                submission.delivery = Some(delivery);
                (State::Sending, Some(exchange_id))
            }
            Transition::Accept {
                exchange_id,
                route,
                receipt,
            } if prompt.state == State::Sending
                && prompt.exchange_id.as_ref() == Some(exchange_id) =>
            {
                let delivery = submission
                    .delivery
                    .as_ref()
                    .context("sending prompt has no delivery")?;
                ensure!(
                    route == delivery.route
                        && delivery
                            .receipt
                            .as_ref()
                            .is_none_or(|binding| binding == &receipt),
                    "prompt acceptance mismatches the claimed delivery",
                );
                submission.delivery = Some(Delivery {
                    route,
                    receipt: Some(receipt),
                });
                (State::Accepted, Some(exchange_id))
            }
            Transition::Accept {
                exchange_id,
                route,
                receipt,
            } if prompt.state == State::Accepted
                && prompt.exchange_id.as_ref() == Some(exchange_id)
                && submission.delivery.as_ref().is_some_and(|delivery| {
                    route == delivery.route && delivery.receipt.as_ref() == Some(&receipt)
                }) =>
            {
                return Ok(());
            }
            Transition::Fail(reason) if matches!(prompt.state, State::Queued | State::Sending) => {
                ensure!(!reason.is_empty(), "prompt failure requires a reason");
                submission.failure = Some(reason);
                (State::Failed, prompt.exchange_id.as_ref())
            }
            Transition::Fail(reason)
                if prompt.state == State::Failed
                    && submission.failure.as_deref() == Some(reason.as_str()) =>
            {
                return Ok(());
            }
            Transition::Remove if matches!(prompt.state, State::Queued | State::Failed) => {
                (State::Removed, prompt.exchange_id.as_ref())
            }
            Transition::Discard(receipt)
                if matches!(prompt.state, State::Sending | State::Removed)
                    && submission
                        .delivery
                        .as_ref()
                        .and_then(|delivery| delivery.receipt.as_ref())
                        == Some(receipt) =>
            {
                if prompt.state == State::Removed {
                    return Ok(());
                }
                (State::Removed, prompt.exchange_id.as_ref())
            }
            Transition::Adopt {
                exchange_id,
                discarded,
            } if prompt.state == State::Queued && prompt.exchange_id.is_none()
                || prompt.state == State::Sending
                    && prompt.exchange_id.as_ref() == Some(exchange_id)
                    && submission.delivery.as_ref().is_some_and(|delivery| {
                        delivery.route == InputRoute::Steering
                            && delivery.receipt.as_ref() == discarded
                    }) =>
            {
                (State::Removed, Some(exchange_id))
            }
            _ => anyhow::bail!("invalid delivery transition for {:?} prompt", prompt.state),
        };
        self.save_phase(transaction, state, exchange_id, &submission)
    }

    fn required(&self, transaction: &Connection) -> Result<Prompt> {
        self.get(transaction)?
            .context("prompt does not exist in this session")
    }

    fn save_phase(
        &self,
        transaction: &Connection,
        state: State,
        exchange_id: Option<&ExchangeId>,
        submission: &SavedSubmission,
    ) -> Result<()> {
        transaction.execute(
            "UPDATE prompt SET state = ?3, exchange_id = ?4, submission = ?5,
                ordinal = CASE WHEN ?3 IN ('accepted', 'removed') THEN NULL ELSE ordinal END
             WHERE id = ?1 AND session_id = ?2",
            params![
                self.id.as_str(),
                self.session_id.as_str(),
                state.as_str(),
                exchange_id.map(|id| id.as_str()),
                serde_json::to_string(submission)?
            ],
        )?;
        Ok(())
    }
}

/// Match an admission using its immutable authored content and any delivery overrides.
fn admission_fingerprint(
    draft: &Draft,
    intent: &InputIntent,
    submission: &Submission,
    delivery_attachments: Option<&[Attachment]>,
) -> Result<String> {
    let bytes = match delivery_attachments {
        Some(attachments) => serde_json::to_vec(&(draft, intent, submission, attachments))?,
        None => serde_json::to_vec(&(draft, intent, submission))?,
    };
    Ok(crate::plan::digest(&bytes))
}

impl Prompt {
    /// Read the original composer content and its ordered attachment references.
    pub(super) fn authored_draft(&self, transaction: &Connection) -> Result<Draft> {
        read_authored_draft(transaction, &self.id, &self.body_stream_id)
    }

    /// Reuse the immutable composer stream when delivery has no text override.
    pub(super) fn authored_delivery_stream(&self) -> Option<&str> {
        self.submission
            .as_ref()
            .filter(|submission| submission.input.text.is_none())
            .map(|_| self.body_stream_id.as_str())
    }

    /// Read the text and attachments the owner should deliver for the current revision.
    pub(super) fn delivery_draft(&self, transaction: &Connection) -> Result<Draft> {
        let submission = self
            .submission
            .as_ref()
            .context("recall-only prompt has no delivery")?;
        let text = match &submission.input.text {
            Some(text) => text.clone(),
            None => {
                content::read_characters(transaction, &self.body_stream_id, 0, usize::MAX)?.content
            }
        };
        Ok(Draft {
            text,
            attachments: self.delivery_attachments(transaction)?,
        })
    }

    /// Resolve retained attachment references independently of the delivery text.
    pub(super) fn delivery_attachments(&self, transaction: &Connection) -> Result<Vec<Attachment>> {
        let submission = self
            .submission
            .as_ref()
            .context("recall-only prompt has no delivery")?;
        let role = if submission.edited_attachments {
            EDITED_ATTACHMENT
        } else {
            AUTHORED_ATTACHMENT
        };
        read_attachments(transaction, &self.id, role)
    }

    /// Get model settings, content overrides, and typed user input for delivery when submitted.
    pub(super) fn submission(&self) -> Option<&Submission> {
        self.submission.as_ref().map(|submission| &submission.input)
    }

    /// Get provider delivery evidence for the owning exchange, if dispatch was claimed.
    pub(super) fn delivery(&self) -> Option<&Delivery> {
        self.submission.as_ref()?.delivery.as_ref()
    }

    /// Get a failed delivery's reason, if any.
    pub(super) fn failure(&self) -> Option<&str> {
        self.submission.as_ref()?.failure.as_deref()
    }
}

impl RecallEntry {
    /// Read the selected authored draft and attachment metadata in the same snapshot.
    pub(super) fn draft(&self, transaction: &Connection) -> Result<Draft> {
        read_authored_draft(transaction, &self.id, &self.body_stream_id)
    }
}

/// Restore the owning session's active queue in persisted order without reading prompt bodies.
pub(super) fn restore_queue(
    transaction: &Connection,
    session_id: &SessionId,
) -> Result<Vec<Prompt>> {
    let mut statement = transaction.prepare(&format!(
        "SELECT {COLUMNS} FROM prompt
         WHERE session_id = ?1 AND state IN ('queued', 'sending', 'failed')
         ORDER BY ordinal, recall_order",
    ))?;
    let mut rows = statement.query([session_id.as_str()])?;
    let mut queue = Vec::new();
    while let Some(row) = rows.next()? {
        queue.push(decode(row)?);
    }
    Ok(queue)
}

/// Read the next cross-session recall page by exclusive order, newest first.
///
/// Callers can load each selected draft separately. A zero limit produces an empty page.
pub(super) fn recall(
    transaction: &Connection,
    before: Option<i64>,
    limit: usize,
) -> Result<Vec<RecallEntry>> {
    const RECALL_COLUMNS: &str = "id, session_id, recall_order, body_stream_id";
    let query = if before.is_some() {
        format!(
            "SELECT {RECALL_COLUMNS} FROM prompt
             WHERE recall_order < ?2 AND json_extract(submission, '$.source_prompt') IS NULL
             ORDER BY recall_order DESC LIMIT ?1",
        )
    } else {
        format!(
            "SELECT {RECALL_COLUMNS} FROM prompt WHERE json_extract(submission, '$.source_prompt') IS NULL
             ORDER BY recall_order DESC LIMIT ?1",
        )
    };
    let mut statement = transaction.prepare(&query)?;
    let limit = i64::try_from(limit).unwrap_or(i64::MAX);
    let mut rows = match before {
        Some(before) => statement.query(params![limit, before])?,
        None => statement.query([limit])?,
    };
    let mut page = Vec::new();
    while let Some(row) = rows.next()? {
        page.push(RecallEntry {
            id: InputId::new(row.get::<_, String>("id")?)?,
            session_id: SessionId::from(row.get::<_, String>("session_id")?),
            recall_order: row.get("recall_order")?,
            body_stream_id: row.get("body_stream_id")?,
        });
    }
    Ok(page)
}

fn by_id(transaction: &Connection, id: &InputId) -> Result<Option<Prompt>> {
    let mut statement =
        transaction.prepare(&format!("SELECT {COLUMNS} FROM prompt WHERE id = ?1"))?;
    let mut rows = statement.query([id.as_str()])?;
    rows.next()?.map(decode).transpose()
}

fn decode(row: &Row<'_>) -> Result<Prompt> {
    let state = match row.get_ref("state")?.as_str()? {
        "recall_only" => State::RecallOnly,
        "queued" => State::Queued,
        "sending" => State::Sending,
        "accepted" => State::Accepted,
        "failed" => State::Failed,
        "removed" => State::Removed,
        state => anyhow::bail!("unknown prompt state {state}"),
    };
    let intent = match row.get_ref("intent")? {
        rusqlite::types::ValueRef::Null => None,
        value => Some(match value.as_str()? {
            "auto" => InputIntent::Auto,
            "queue" => InputIntent::Queue,
            intent => anyhow::bail!("unknown prompt intent {intent}"),
        }),
    };
    let ordinal = row
        .get::<_, Option<i64>>("ordinal")?
        .map(u64::try_from)
        .transpose()?;
    ensure!(
        ordinal.is_some() == matches!(state, State::Queued | State::Sending | State::Failed),
        "prompt state disagrees with its queue position",
    );
    let submission = row
        .get::<_, Option<String>>("submission")?
        .map(|submission| serde_json::from_str(&submission))
        .transpose()?;
    ensure!(
        intent.is_some() == (state != State::RecallOnly)
            && intent.is_some() == submission.is_some(),
        "prompt state disagrees with its submission",
    );
    Ok(Prompt {
        id: InputId::new(row.get::<_, String>("id")?)?,
        recall_order: row.get("recall_order")?,
        session_id: SessionId::from(row.get::<_, String>("session_id")?),
        state,
        intent,
        ordinal,
        exchange_id: row
            .get::<_, Option<String>>("exchange_id")?
            .map(ExchangeId::from),
        body_stream_id: row.get("body_stream_id")?,
        submission,
    })
}

impl State {
    fn as_str(self) -> &'static str {
        match self {
            Self::RecallOnly => "recall_only",
            Self::Queued => "queued",
            Self::Sending => "sending",
            Self::Accepted => "accepted",
            Self::Failed => "failed",
            Self::Removed => "removed",
        }
    }
}

fn intent_name(intent: &InputIntent) -> &'static str {
    match intent {
        InputIntent::Auto => "auto",
        InputIntent::Queue => "queue",
    }
}

fn read_authored_draft(transaction: &Connection, id: &InputId, stream_id: &str) -> Result<Draft> {
    let body = content::read_characters(transaction, stream_id, 0, usize::MAX)?;
    Ok(Draft {
        text: body.content,
        attachments: read_attachments(transaction, id, AUTHORED_ATTACHMENT)?,
    })
}

fn write_attachments(
    transaction: &Connection,
    id: &InputId,
    role: &str,
    attachments: &[Attachment],
) -> Result<()> {
    let scope = artifact::ReferenceScope {
        owner_kind: "prompt",
        owner_id: id.as_str(),
        role,
    };
    for (ordinal, attachment) in attachments.iter().enumerate() {
        let artifact =
            artifact::artifact_get(transaction, &attachment.artifact_id)?.with_context(|| {
                format!(
                    "missing retained prompt artifact {}",
                    attachment.artifact_id
                )
            })?;
        artifact::reference_insert(
            transaction,
            scope,
            &artifact::ArtifactReference {
                ordinal: u64::try_from(ordinal)?,
                artifact,
                details: Some(serde_json::to_value(&attachment.details)?),
            },
        )?;
    }
    Ok(())
}

fn read_attachments(transaction: &Connection, id: &InputId, role: &str) -> Result<Vec<Attachment>> {
    let scope = artifact::ReferenceScope {
        owner_kind: "prompt",
        owner_id: id.as_str(),
        role,
    };
    artifact::reference_list(transaction, scope)?
        .into_iter()
        .map(|reference| {
            Ok(Attachment {
                artifact_id: reference.artifact.id,
                details: serde_json::from_value(
                    reference
                        .details
                        .context("prompt attachment has no composer details")?,
                )?,
            })
        })
        .collect()
}

#[cfg(test)]
mod tests;
