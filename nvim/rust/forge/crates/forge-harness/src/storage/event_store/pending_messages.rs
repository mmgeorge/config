//! Store prepared inputs until their recipient confirms provider acceptance.

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
};

use anyhow::{Result, ensure};
use forge_provider_api::forge::AgentMessage;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::command::InputSubmissionTarget,
    input::{InputMessage, InputPurpose},
    provider::ProviderInput,
    question::QuestionMessageKind,
    storage::PromptId,
};

/// One prepared input owed to a provider-backed session.
#[derive(Debug, Eq, PartialEq)]
pub(crate) struct PendingMessage {
    /// Local key used to settle this row.
    pub(crate) id: String,
    /// Session whose owner can send the input.
    pub(crate) recipient_session_id: String,
    /// Encoded provider input and source-specific dispatch facts.
    payload: Vec<u8>,
}

/// Prepared input and supplemental facts needed for live delivery routing.
#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum PendingPayload {
    /// Prepared input for foreground turn or root steering.
    Provider(ProviderPayload),
    /// Informational parent input sent through an active managed child or its next assignment.
    ManagedMessage(AgentMessage),
    /// An ordered Status request still waiting for its own exchange.
    StatusChange(Box<QueuedViewInput>),
    /// An inline discussion prompt awaiting admission or a steering claim.
    DiscussionInput(Box<QueuedViewInput>),
}

#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct QueuedViewInput {
    pub(crate) message: InputMessage,
    authored_prompt_id: Option<i64>,
}

/// Prepared provider input retained with its local routing evidence.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct ProviderPayload {
    input: ProviderInput,
    source: PendingSource,
    authored_prompt_id: Option<i64>,
}

/// Route an owed input without reloading its producer's record.
#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum PendingSource {
    /// The prepared input supplies its own route facts.
    Input,
    /// A reply whose live delivery uses question and task ownership.
    Question(QuestionSource),
    /// Informational input whose live dispatch can use its original clarification target.
    Clarification {
        /// Plan, review, or exchange the user originally addressed.
        target: InputSubmissionTarget,
        /// User-facing text displayed by the live clarification intake.
        text: String,
    },
    /// A child result may continue the exchange that assigned it while that exchange lives.
    ChildReport {
        /// Original assigning exchange address.
        assigning_exchange_id: String,
    },
    /// A steer retains the exchange that first admitted the input.
    Steering {
        /// Exchange owning the original steering admission.
        exchange_id: String,
    },
}

/// Supplemental question reply facts used when there is still an active recipient.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct QuestionSource {
    /// Exchange addresses that own the replies in the bundle.
    pub(crate) exchange_ids: Vec<String>,
    /// Task that owned the question, when present.
    pub(crate) task_id: Option<String>,
    /// The initiating question action before provider encoding.
    pub(crate) message_kind: QuestionMessageKind,
    /// Display text to retain when the reply opens an exchange.
    pub(crate) text: String,
}

impl PendingMessage {
    /// Prepare a row from its already admitted provider input.
    pub(crate) fn prepare(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
    ) -> Result<Self> {
        Self::with_source(id, recipient_session_id, input, PendingSource::Input)
    }

    /// Prepare a reply with the question facts the live owner uses for routing.
    pub(crate) fn prepare_question(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
        source: QuestionSource,
    ) -> Result<Self> {
        Self::with_source(
            id,
            recipient_session_id,
            input,
            PendingSource::Question(source),
        )
    }

    /// Prepare a clarification with its validated target for live dispatch.
    pub(crate) fn prepare_clarification(
        id: String,
        recipient_session_id: String,
        message: &InputMessage,
    ) -> Result<Self> {
        let InputPurpose::Clarification { target } = &message.purpose else {
            anyhow::bail!("pending clarification requires a clarification target");
        };
        let source = PendingSource::Clarification {
            target: target.clone(),
            text: message.text.clone(),
        };
        Self::with_source(
            id,
            recipient_session_id,
            &ProviderInput::from_message(message),
            source,
        )
    }

    /// Prepare a child report with its original assigning exchange.
    pub(crate) fn prepare_child_report(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
        assigning_exchange_id: &str,
    ) -> Result<Self> {
        let source = PendingSource::ChildReport {
            assigning_exchange_id: assigning_exchange_id.to_owned(),
        };
        Self::with_source(id, recipient_session_id, input, source)
    }

    /// Prepare an agent message using the provider's typed child-message representation.
    pub(crate) fn prepare_managed_message(
        id: String,
        recipient_session_id: String,
        message: &AgentMessage,
    ) -> Result<Self> {
        Self::encode(
            id,
            recipient_session_id,
            PendingPayload::ManagedMessage(message.clone()),
        )
    }

    /// Prepare user steering under its original exchange for rollback and recovery.
    pub(crate) fn prepare_steering(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
        exchange_id: &str,
    ) -> Result<Self> {
        let source = PendingSource::Steering {
            exchange_id: exchange_id.to_owned(),
        };
        Self::with_source(id, recipient_session_id, input, source)
    }

    /// Decode the prepared provider input and its dispatch attribution.
    pub(crate) fn decode(&self) -> Result<PendingPayload> {
        Ok(serde_json::from_slice(&self.payload)?)
    }

    /// Get the exact queued row an aside's steering claim can replace.
    fn queued_session_message(&self) -> Result<Option<Self>> {
        let PendingPayload::Provider(ProviderPayload {
            input,
            source: PendingSource::Steering { .. },
            authored_prompt_id: Some(_),
        }) = self.decode()?
        else {
            return Ok(None);
        };
        let kind = input.turn().kind();
        if !matches!(kind, forge_provider_api::forge::TurnKind::SessionMessage { .. }) {
            return Ok(None);
        }
        // The journal queues the typed turn before binding the authored prompt.
        // Dispatch may also add current question context to the steering request.
        Self::prepare(
            self.id.clone(),
            self.recipient_session_id.clone(),
            &ProviderInput::kind(kind.clone()),
        )
        .map(Some)
    }

    fn with_source(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
        source: PendingSource,
    ) -> Result<Self> {
        let payload = PendingPayload::Provider(ProviderPayload {
            input: input.clone(),
            source,
            authored_prompt_id: input.authored_prompt_id().map(PromptId::get),
        });
        Self::encode(id, recipient_session_id, payload)
    }

    fn encode(id: String, recipient_session_id: String, payload: PendingPayload) -> Result<Self> {
        ensure!(!id.trim().is_empty(), "pending message identity is empty");
        Ok(Self {
            id,
            recipient_session_id,
            payload: serde_json::to_vec(&payload)?,
        })
    }
}

impl PendingPayload {
    /// Find the owning exchange of a result delivered to its root agent.
    pub(crate) fn deliverable_exchange(&self) -> Option<&str> {
        match self {
            Self::Provider(ProviderPayload {
                source:
                    PendingSource::ChildReport {
                        assigning_exchange_id,
                    },
                ..
            }) => Some(assigning_exchange_id),
            Self::Provider(ProviderPayload { input, .. }) => match input.turn().kind() {
                forge_provider_api::forge::TurnKind::CheckResult { result } => {
                    Some(&result.exchange_id)
                }
                _ => None,
            },
            Self::ManagedMessage(_) | Self::StatusChange(_) | Self::DiscussionInput(_) => None,
        }
    }

    /// Check whether an explicit history restore removes this input's owning exchange.
    pub(crate) fn invalidated_by(
        &self,
        connection: &Connection,
        recipient: &str,
        removed: &std::collections::BTreeSet<&str>,
    ) -> Result<bool> {
        let Self::Provider(ProviderPayload { input, source, .. }) = self else {
            return Ok(false);
        };
        Ok(match source {
            PendingSource::Input => matches!(
                input.turn().kind(),
                forge_provider_api::forge::TurnKind::CheckResult { result }
                    if removed.contains(result.exchange_id.as_str())
            ),
            PendingSource::ChildReport {
                assigning_exchange_id,
            } => removed.contains(assigning_exchange_id.as_str()),
            PendingSource::Steering { exchange_id } => removed.contains(exchange_id.as_str()),
            PendingSource::Question(source) => source
                .exchange_ids
                .iter()
                .any(|exchange| removed.contains(exchange.as_str())),
            PendingSource::Clarification { target, .. } => match target {
                InputSubmissionTarget::Interaction { id, .. } => removed.contains(id.as_str()),
                InputSubmissionTarget::Question { question_id, .. }
                | InputSubmissionTarget::Plan { question_id, .. }
                | InputSubmissionTarget::PlanReview { question_id, .. } => connection
                    .prepare_cached("SELECT exchange_id FROM question WHERE id = ?1")?
                    .query_row(
                        [super::question::display::stored_id(recipient, question_id)],
                        |row| super::admission::read_id(row, 0),
                    )
                    .optional()?
                    .as_deref()
                    .is_some_and(|exchange_id| removed.contains(exchange_id)),
                InputSubmissionTarget::Conversation | InputSubmissionTarget::StatusDiff { .. } => {
                    false
                }
            },
        })
    }

    /// Recover the exact provider input and its original authored prompt reference.
    pub(crate) fn into_input_and_source(self) -> Result<(ProviderInput, PendingSource)> {
        let Self::Provider(ProviderPayload {
            input,
            source,
            authored_prompt_id,
        }) = self
        else {
            anyhow::bail!("managed child message cannot dispatch as a root provider input");
        };
        let authored_prompt_id = authored_prompt_id.map(PromptId::new).transpose()?;
        Ok((input.with_authored_prompt_id(authored_prompt_id), source))
    }
}

/// Keep a confirmed view input in its recipient's ordered editor queue.
pub(crate) fn save_view_input(
    connection: &Connection,
    session_id: &str,
    message: &InputMessage,
    prompt_id: Option<PromptId>,
    discussion: bool,
) -> Result<()> {
    let mut queued = InputMessage::queued(crate::input::InputDraft {
        id: message.id.clone(),
        text: message.text.clone(),
        purpose: InputPurpose::User,
        attachments: message.attachments.clone(),
        config: message.config.clone(),
        intent: crate::input::InputIntent::Queue,
    });
    if let Some(turn) = message.turn() {
        queued = queued.with_turn(turn.clone());
    }
    let queued = Box::new(QueuedViewInput {
        message: queued,
        authored_prompt_id: prompt_id.map(PromptId::get),
    });
    let payload = if discussion {
        PendingPayload::DiscussionInput(queued)
    } else {
        PendingPayload::StatusChange(queued)
    };
    let payload = serde_json::to_vec(&payload)?;
    let count = connection.execute(
        "INSERT INTO pending_messages (id, recipient_session_id, payload) VALUES (?1, ?2, ?3)
         ON CONFLICT (id) DO UPDATE SET payload = excluded.payload
         WHERE recipient_session_id = excluded.recipient_session_id
           AND CASE WHEN json_valid(CAST(pending_messages.payload AS TEXT))
               THEN json_type(CAST(pending_messages.payload AS TEXT), ?4) END = 'object'",
        params![message.id, session_id, payload,
            if discussion { "$.discussion_input" } else { "$.status_change" }],
    )?;
    ensure!(count == 1, "view input conflicts with another pending input");
    Ok(())
}

impl crate::storage::SqliteStore {
    /// Restore the confirmed view inputs in their original submission order.
    pub(crate) fn load_view_inputs(&self, session_id: &str) -> Result<Vec<InputMessage>> {
        load_view_inputs(&self.connection, session_id)
    }
}

fn load_view_inputs(connection: &Connection, session_id: &str) -> Result<Vec<InputMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT payload FROM pending_messages WHERE recipient_session_id = ?1
           AND CASE WHEN json_valid(CAST(payload AS TEXT))
               THEN coalesce(json_type(CAST(payload AS TEXT), '$.status_change'),
                             json_type(CAST(payload AS TEXT), '$.discussion_input')) END = 'object'
         ORDER BY rowid",
    )?;
    let mut rows = statement.query([session_id])?;
    let mut messages = Vec::new();
    while let Some(row) = rows.next()? {
        let payload = serde_json::from_slice::<PendingPayload>(&row.get::<_, Vec<u8>>(0)?)?;
        let (PendingPayload::StatusChange(change) | PendingPayload::DiscussionInput(change)) = payload else {
            anyhow::bail!("pending view input has a different payload kind");
        };
        let mut message = change.message;
        if let Some(prompt_id) = change.authored_prompt_id {
            message.bind_prompt(PromptId::new(prompt_id)?);
        }
        messages.push(message);
    }
    Ok(messages)
}

/// Transfer a confirmed view input from the editor queue to its admitted exchange.
pub(crate) fn admit_view_input(connection: &Connection, session_id: &str, id: &str) -> Result<()> {
    connection.execute(
        "DELETE FROM pending_messages WHERE id = ?1 AND recipient_session_id = ?2
           AND CASE WHEN json_valid(CAST(payload AS TEXT))
               THEN coalesce(json_type(CAST(payload AS TEXT), '$.status_change'),
                             json_type(CAST(payload AS TEXT), '$.discussion_input')) END = 'object'",
        params![id, session_id],
    )?;
    Ok(())
}

/// Get authored prompts still addressed by a recipient's pending inputs.
pub(in crate::storage::event_store) fn authored_prompt_ids(
    connection: &Connection,
    recipient_session_id: &str,
) -> Result<Vec<i64>> {
    let mut statement = connection.prepare_cached(
        "SELECT coalesce(json_extract(CAST(payload AS TEXT), '$.provider.authored_prompt_id'),
                         json_extract(CAST(payload AS TEXT), '$.status_change.authored_prompt_id'),
                         json_extract(CAST(payload AS TEXT), '$.discussion_input.authored_prompt_id'))
         FROM pending_messages WHERE recipient_session_id = ?1",
    )?;
    let prompts = statement
        .query_map([recipient_session_id], |row| row.get::<_, Option<i64>>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(prompts.into_iter().flatten().collect())
}

/// Track the attached recipient owners for one root's serialized history writer.
#[derive(Default)]
pub(crate) struct PendingInboxes {
    owners: Mutex<HashMap<String, Weak<PendingInbox>>>,
}

/// Keep the committed pending inputs available to their active owner.
pub(crate) struct PendingInbox {
    messages: Mutex<PendingQueue>,
    changed: Arc<tokio::sync::Notify>,
}

#[derive(Default)]
struct PendingQueue {
    next_order: u64,
    by_id: HashMap<String, u64>,
    by_order: BTreeMap<u64, Arc<PendingMessage>>,
    check_results_by_exchange: HashMap<String, BTreeMap<u64, PendingCheck>>,
    check_exchange_by_order: HashMap<u64, String>,
    steering_by_exchange: HashMap<String, BTreeMap<u64, String>>,
    steering_exchange_by_order: HashMap<u64, String>,
    held_by_tool: HashMap<(String, String), Vec<String>>,
    held_ids: HashSet<String>,
}

struct PendingCheck {
    run_id: String,
    complete: bool,
}

impl PendingInboxes {
    /// Get the live recipient if its owner has already attached.
    pub(crate) fn owner(&self, session_id: &str) -> Option<Arc<PendingInbox>> {
        self.owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(session_id)
            .and_then(Weak::upgrade)
    }

    /// Load the recipient's committed queue and begin receiving live updates.
    ///
    /// The caller holds the session lease and the writer lease spanning the load.
    /// A replacement registers its inbox even while a previous observer retains
    /// an Arc to its old committed view.
    pub(crate) fn attach(
        &self,
        connection: &Connection,
        session_id: &str,
        changed: Arc<tokio::sync::Notify>,
    ) -> Result<Arc<PendingInbox>> {
        let mut owners = self
            .owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let mut messages = PendingQueue::default();
        for message in load_for_recipient(connection, session_id)? {
            messages.insert(message);
        }
        let inbox = Arc::new(PendingInbox {
            messages: Mutex::new(messages),
            changed,
        });
        owners.retain(|_, owner| owner.strong_count() > 0);
        owners.insert(session_id.to_owned(), Arc::downgrade(&inbox));
        Ok(inbox)
    }

    /// Wake an attached owner after the row commits.
    ///
    /// A later owner loads the committed row if no owner is attached yet.
    pub(crate) fn publish(&self, message: PendingMessage) {
        if let Some(owner) = self.owner(&message.recipient_session_id) {
            let inserted = owner
                .messages
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .insert(message);
            if inserted {
                owner.changed.notify_one();
            }
        }
    }

    /// Retire an attached owner's copy after the row deletion commits.
    pub(crate) fn publish_removed(&self, recipient_session_id: &str, id: &str) {
        if let Some(owner) = self.owner(recipient_session_id) {
            owner.remove(id);
        }
    }
}

impl PendingInbox {
    /// Check whether the attached recipient still has owed inputs.
    pub(crate) fn is_empty(&self) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_id
            .is_empty()
    }

    /// Take shared references to the current committed pending entries in admission order.
    pub(crate) fn snapshot(&self) -> Vec<Arc<PendingMessage>> {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_order
            .values()
            .cloned()
            .collect()
    }

    /// Check the front of the child inbox without copying its queued messages.
    pub(crate) fn first_managed_message_is(&self, id: &str) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_order
            .values()
            .find(|message| message.id.starts_with("managed-message:"))
            .is_some_and(|message| message.id == id)
    }

    /// Check an input's residency while staging dispatch or receiving acceptance.
    pub(crate) fn contains(&self, id: &str) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_id
            .contains_key(id)
    }

    /// Get one resident input by its queue ID.
    pub(crate) fn get(&self, id: &str) -> Option<Arc<PendingMessage>> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let order = messages.by_id.get(id)?;
        messages.by_order.get(order).cloned()
    }

    /// Get the prepared check-result rows and run IDs for this exact originating exchange.
    pub(crate) fn pending_check_results(
        &self,
        exchange_id: &str,
    ) -> Vec<(Arc<PendingMessage>, String)> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        messages
            .check_results_by_exchange
            .get(exchange_id)
            .into_iter()
            .flatten()
            .filter_map(|(order, result)| {
                Some((messages.by_order.get(order)?.clone(), result.run_id.clone()))
            })
            .collect()
    }

    /// Get runs whose complete result still awaits acceptance for the originating exchange.
    pub(crate) fn pending_complete_check_ids(&self, exchange_id: &str) -> Vec<String> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        messages
            .check_results_by_exchange
            .get(exchange_id)
            .into_iter()
            .flat_map(|results| results.values())
            .filter(|result| result.complete)
            .map(|result| result.run_id.clone())
            .collect()
    }

    /// Get pending steering keys owned by the explicitly stopped exchange.
    pub(crate) fn pending_steer_ids(&self, exchange_id: &str) -> Vec<String> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        messages
            .steering_by_exchange
            .get(exchange_id)
            .into_iter()
            .flat_map(|steers| steers.values())
            .cloned()
            .collect()
    }

    /// Keep observed answers on their live tool until the provider confirms that tool.
    pub(crate) fn hold_for_tool_confirmation(&self, turn: &str, item: &str, ids: Vec<String>) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let new_ids: Vec<_> = ids
            .into_iter()
            .filter(|id| messages.held_ids.insert(id.clone()))
            .collect();
        messages
            .held_by_tool
            .entry((turn.to_owned(), item.to_owned()))
            .or_default()
            .extend(new_ids);
    }

    /// Get the prepared rows owed to this exact live tool confirmation.
    pub(crate) fn tool_confirmation_ids(&self, turn: &str, item: &str) -> Vec<String> {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .held_by_tool
            .get(&(turn.to_owned(), item.to_owned()))
            .cloned()
            .unwrap_or_default()
    }

    /// Release the tool route when its observation ends or the owner collects it.
    pub(crate) fn release_tool_confirmation(&self, turn: &str, item: &str) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(ids) = messages
            .held_by_tool
            .remove(&(turn.to_owned(), item.to_owned()))
        {
            for id in ids {
                messages.held_ids.remove(&id);
            }
            self.changed.notify_one();
        }
    }

    /// Check whether a live tool already owns this input's dispatch.
    pub(crate) fn awaits_tool_confirmation(&self, id: &str) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .held_ids
            .contains(id)
    }

    fn remove(&self, id: &str) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(order) = messages.by_id.remove(id) {
            messages.by_order.remove(&order);
            if let Some(exchange_id) = messages.check_exchange_by_order.remove(&order)
                && let std::collections::hash_map::Entry::Occupied(mut exchange) =
                    messages.check_results_by_exchange.entry(exchange_id)
            {
                exchange.get_mut().remove(&order);
                if exchange.get().is_empty() {
                    exchange.remove();
                }
            }
            if let Some(exchange_id) = messages.steering_exchange_by_order.remove(&order)
                && let std::collections::hash_map::Entry::Occupied(mut exchange) =
                    messages.steering_by_exchange.entry(exchange_id)
            {
                exchange.get_mut().remove(&order);
                if exchange.get().is_empty() {
                    exchange.remove();
                }
            }
            self.changed.notify_one();
        }
    }
}

impl PendingQueue {
    fn insert(&mut self, message: PendingMessage) -> bool {
        use std::collections::hash_map::Entry;

        let order = match self.by_id.entry(message.id.clone()) {
            Entry::Vacant(entry) => {
                let order = self.next_order;
                self.next_order += 1;
                entry.insert(order);
                order
            }
            Entry::Occupied(entry) => {
                let order = *entry.get();
                // Only a committed aside steering claim changes an existing payload.
                // Keep its queue position and index the exchange that now owns it.
                let current = self.by_order[&order].as_ref();
                if current == &message {
                    return false;
                }
                let Ok(Some(queued)) = message.queued_session_message() else {
                    return false;
                };
                if current != &queued {
                    return false;
                }
                order
            }
        };
        if let Ok(PendingPayload::Provider(payload)) = message.decode() {
            if let forge_provider_api::forge::TurnKind::CheckResult { result } =
                payload.input.turn().kind()
            {
                self.check_exchange_by_order
                    .insert(order, result.exchange_id.clone());
                self.check_results_by_exchange
                    .entry(result.exchange_id.clone())
                    .or_default()
                    .insert(
                        order,
                        PendingCheck {
                            run_id: result.run_id.clone(),
                            complete: result.complete,
                        },
                    );
            }
            if let PendingSource::Steering { exchange_id } = payload.source {
                self.steering_exchange_by_order
                    .insert(order, exchange_id.clone());
                self.steering_by_exchange
                    .entry(exchange_id)
                    .or_default()
                    .insert(order, message.id.clone());
            }
        }
        self.by_order.insert(order, Arc::new(message));
        true
    }
}

/// Insert the owed input in the transaction that records its source.
///
/// A duplicate ID fails. The caller rolls back the transaction on failure so
/// the source and its pending message become visible together.
pub(crate) fn enqueue(connection: &Connection, message: &PendingMessage) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "enqueueing a pending message requires a source transaction"
    );
    connection.execute(
        "INSERT INTO pending_messages (id, recipient_session_id, payload) VALUES (?1, ?2, ?3)",
        params![message.id, message.recipient_session_id, message.payload],
    )?;
    Ok(())
}

/// Retain an earlier submission of these exact bytes when a live admission retries.
///
/// An aside can claim its original queued message for steering. Other changes fail.
pub(crate) fn ensure_pending(connection: &Connection, message: &PendingMessage) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "ensuring a pending message requires a source transaction"
    );
    let mut changed = connection.execute(
        "INSERT INTO pending_messages (id, recipient_session_id, payload) VALUES (?1, ?2, ?3)
         ON CONFLICT(id) DO UPDATE SET payload = excluded.payload
         WHERE pending_messages.recipient_session_id = excluded.recipient_session_id
           AND pending_messages.payload = excluded.payload",
        params![message.id, message.recipient_session_id, message.payload],
    )?;
    if changed == 0 && let Some(queued) = message.queued_session_message()? {
        changed = connection.execute(
            "UPDATE pending_messages SET payload = ?1
             WHERE id = ?2 AND recipient_session_id = ?3 AND payload = ?4",
            params![message.payload, message.id, message.recipient_session_id, queued.payload],
        )?;
    }
    ensure!(
        changed == 1,
        "pending message ID {:?} has different content",
        message.id
    );
    Ok(())
}

/// Load one recipient's pending inputs in insertion order at attachment or explicit inspection.
pub(crate) fn load_for_recipient(
    connection: &Connection,
    recipient_session_id: &str,
) -> Result<Vec<PendingMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, recipient_session_id, payload FROM pending_messages
         WHERE recipient_session_id = ?1
           AND CASE WHEN json_valid(CAST(payload AS TEXT))
               THEN coalesce(json_type(CAST(payload AS TEXT), '$.status_change'),
                             json_type(CAST(payload AS TEXT), '$.discussion_input')) END IS NULL ORDER BY rowid",
    )?;
    let messages = statement.query_map([recipient_session_id], |row| {
        Ok(PendingMessage {
            id: row.get(0)?,
            recipient_session_id: row.get(1)?,
            payload: row.get(2)?,
        })
    })?;
    Ok(messages.collect::<rusqlite::Result<_>>()?)
}

/// Load an evicted pending input by recipient and queue ID for addressed inspection.
pub(crate) fn load(
    connection: &Connection,
    recipient_session_id: &str,
    id: &str,
) -> Result<Option<PendingMessage>> {
    Ok(connection
        .prepare_cached(
            "SELECT id, recipient_session_id, payload FROM pending_messages
         WHERE id = ?1 AND recipient_session_id = ?2",
        )?
        .query_row(params![id, recipient_session_id], |row| {
            Ok(PendingMessage {
                id: row.get(0)?,
                recipient_session_id: row.get(1)?,
                payload: row.get(2)?,
            })
        })
        .optional()?)
}

/// Delete the recipient's row after provider acceptance or explicit cancellation.
///
/// An absent row is already settled. The recipient key protects another
/// session's row even if the caller supplies its ID.
pub(crate) fn remove(connection: &Connection, recipient_session_id: &str, id: &str) -> Result<()> {
    connection.execute(
        "DELETE FROM pending_messages WHERE id = ?1 AND recipient_session_id = ?2",
        params![id, recipient_session_id],
    )?;
    Ok(())
}

#[cfg(test)]
mod tests;
