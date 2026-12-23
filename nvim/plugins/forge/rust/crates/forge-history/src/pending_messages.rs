//! Keep prepared inputs for the lifetime of the recipient that can deliver them.

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
};

use crate::Result;
use crate::ensure;
use rusqlite::{Connection, OptionalExtension};
use serde::{Deserialize, Serialize};

use forge_exchange::input::{
    InputMessage, InputPurpose, InputSubmissionTarget, PromptId, ProviderInput, QuestionMessageKind,
};

/// One prepared input owed to a provider-backed session.
#[derive(Debug, Eq, PartialEq)]
pub struct PendingMessage {
    /// Local key used to settle this row.
    pub id: String,
    /// Session whose owner can send the input.
    pub recipient_session_id: String,
    /// Encoded provider input and source-specific dispatch facts.
    payload: Vec<u8>,
}

/// Prepared input and supplemental facts needed for live delivery routing.
#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingPayload {
    /// Prepared input for foreground turn or root steering.
    Provider(ProviderPayload),
    /// An ordered Status request still waiting for its own exchange.
    StatusChange(Box<QueuedViewInput>),
    /// An inline discussion prompt awaiting admission or a steering claim.
    DiscussionInput(Box<QueuedViewInput>),
}

#[derive(Debug, Deserialize, Serialize)]
pub struct QueuedViewInput {
    pub message: InputMessage,
    authored_prompt_id: Option<i64>,
}

/// Prepared provider input retained with its local routing evidence.
#[derive(Debug, Deserialize, Serialize)]
pub struct ProviderPayload {
    input: ProviderInput,
    source: PendingSource,
    authored_prompt_id: Option<i64>,
}

/// Route an owed input without reloading its producer's record.
#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingSource {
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
    /// A steer retains the exchange that first admitted the input.
    Steering {
        /// Exchange owning the original steering admission.
        exchange_id: String,
    },
}

/// Supplemental question reply facts used when there is still an active recipient.
#[derive(Debug, Deserialize, Serialize)]
pub struct QuestionSource {
    /// Exchange addresses that own the replies in the bundle.
    pub exchange_ids: Vec<String>,
    /// Task that owned the question, when present.
    pub task_id: Option<String>,
    /// The initiating question action before provider encoding.
    pub message_kind: QuestionMessageKind,
    /// Display text to retain when the reply opens an exchange.
    pub text: String,
}

impl PendingMessage {
    /// Prepare a row from its already admitted provider input.
    pub fn prepare(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
    ) -> Result<Self> {
        Self::with_source(id, recipient_session_id, input, PendingSource::Input)
    }

    /// Prepare a reply with the question facts the live owner uses for routing.
    pub fn prepare_question(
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
    pub fn prepare_clarification(
        id: String,
        recipient_session_id: String,
        message: &InputMessage,
    ) -> Result<Self> {
        let InputPurpose::Clarification { target } = &message.purpose else {
            crate::bail!("pending clarification requires a clarification target");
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

    /// Prepare user steering under its original exchange for rollback and recovery.
    pub fn prepare_steering(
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
    pub fn decode(&self) -> Result<PendingPayload> {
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
        if !matches!(
            kind,
            forge_provider_api::forge::TurnKind::SessionMessage { .. }
        ) {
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
    pub fn deliverable_exchange(&self) -> Option<&str> {
        match self {
            Self::Provider(ProviderPayload { input, .. }) => match input.turn().kind() {
                forge_provider_api::forge::TurnKind::CheckResult { result } => {
                    Some(&result.exchange_id)
                }
                _ => None,
            },
            Self::StatusChange(_) | Self::DiscussionInput(_) => None,
        }
    }

    /// Check whether an explicit history restore removes this input's owning exchange.
    pub fn invalidated_by(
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
                        [crate::identity::question_id(
                            recipient,
                            question_id.as_str(),
                        )],
                        |row| crate::identity::read_id(row, 0),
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
    pub fn into_input_and_source(self) -> Result<(ProviderInput, PendingSource)> {
        let Self::Provider(ProviderPayload {
            input,
            source,
            authored_prompt_id,
        }) = self
        else {
            crate::bail!("managed child message cannot dispatch as a root provider input");
        };
        let authored_prompt_id = authored_prompt_id.map(PromptId::new).transpose()?;
        Ok((input.with_authored_prompt_id(authored_prompt_id), source))
    }
}

impl PendingMessage {
    /// Prepare a view-only reservation for an input whose opening is still queued.
    pub fn view(
        session_id: &str,
        message: &InputMessage,
        prompt_id: Option<PromptId>,
        discussion: bool,
    ) -> Result<Self> {
        let queued = Box::new(QueuedViewInput {
            message: message.clone(),
            authored_prompt_id: prompt_id.map(PromptId::get),
        });
        let payload = if discussion {
            PendingPayload::DiscussionInput(queued)
        } else {
            PendingPayload::StatusChange(queued)
        };
        Self::encode(message.id.clone(), session_id.to_owned(), payload)
    }

    pub(crate) fn replaces(&self, previous: &Self) -> Result<bool> {
        Ok(previous == self || self.queued_session_message()?.as_ref() == Some(previous))
    }

    fn view_input(&self) -> Option<PendingPayload> {
        self.decode().ok().filter(|payload| {
            matches!(
                payload,
                PendingPayload::DiscussionInput(_) | PendingPayload::StatusChange(_)
            )
        })
    }

    /// Find the retained authored prompt without loading the exchange.
    pub fn authored_prompt_id(&self) -> Option<i64> {
        match self.decode().ok()? {
            PendingPayload::Provider(payload) => payload.authored_prompt_id,
            PendingPayload::DiscussionInput(input) | PendingPayload::StatusChange(input) => {
                input.authored_prompt_id
            }
        }
    }
}

/// Track the attached recipient owners for one root's serialized history writer.
#[derive(Default)]
pub struct PendingInboxes {
    owners: Mutex<HashMap<String, Weak<PendingInbox>>>,
}

/// Keep the pending inputs of a single owner generation.
pub struct PendingInbox {
    messages: Mutex<PendingQueue>,
    changed: Arc<tokio::sync::Notify>,
}

#[derive(Default)]
struct PendingQueue {
    retired: bool,
    view_inputs: BTreeMap<String, PendingMessage>,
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
    pub fn owner(&self, session_id: &str) -> Option<Arc<PendingInbox>> {
        self.owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(session_id)
            .and_then(Weak::upgrade)
            .filter(|inbox| inbox.is_live())
    }

    /// Start an empty recipient generation. Detach the prior generation before
    /// replacing its address so late effects cannot enter the replacement.
    pub fn attach(&self, session_id: &str, changed: Arc<tokio::sync::Notify>) -> Arc<PendingInbox> {
        let mut owners = self
            .owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(previous) = owners.get(session_id).and_then(Weak::upgrade) {
            previous.retire();
        }
        let inbox = Arc::new(PendingInbox {
            messages: Mutex::new(PendingQueue::default()),
            changed,
        });
        owners.retain(|_, owner| owner.strong_count() > 0);
        owners.insert(session_id.to_owned(), Arc::downgrade(&inbox));
        inbox
    }

    /// Close one recipient generation and discard its unsent input.
    pub fn retire(&self, session_id: &str, inbox: &Arc<PendingInbox>) {
        let mut owners = self
            .owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        inbox.retire();
        if owners
            .get(session_id)
            .is_some_and(|owner| owner.ptr_eq(&Arc::downgrade(inbox)))
        {
            owners.remove(session_id);
        }
    }

    /// Capture the live view reservations across attached recipients.
    pub fn view_inputs(&self) -> Vec<(String, PendingPayload)> {
        let owners = self
            .owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        owners
            .iter()
            .filter_map(|(session, owner)| Some((session, owner.upgrade()?)))
            .flat_map(|(session, inbox)| {
                let messages = inbox
                    .messages
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                messages
                    .view_inputs
                    .values()
                    .filter_map(|message| Some((session.clone(), message.view_input()?)))
                    .collect::<Vec<_>>()
            })
            .collect()
    }
}

impl PendingInbox {
    /// Publish a committed input only to the originally captured owner.
    pub fn publish(&self, message: PendingMessage) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !messages.retired && messages.insert(message) {
            self.changed.notify_one();
        }
    }

    /// Publish a committed view reservation to this owner.
    pub fn publish_view(&self, message: PendingMessage) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !messages.retired {
            messages.view_inputs.insert(message.id.clone(), message);
        }
    }

    /// Retire only the view reservation when provider admission commits.
    pub fn remove_view(&self, id: &str) {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .view_inputs
            .remove(id);
    }

    /// Close this generation and drop pending delivery and view reservations.
    pub fn retire(&self) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *messages = PendingQueue {
            retired: true,
            ..PendingQueue::default()
        };
        self.changed.notify_one();
    }

    /// Snapshot prompt references while a writer lease prevents new admissions.
    pub fn authored_prompt_ids(&self) -> Vec<i64> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        messages
            .by_order
            .values()
            .map(AsRef::as_ref)
            .chain(messages.view_inputs.values())
            .filter_map(PendingMessage::authored_prompt_id)
            .collect()
    }

    /// Determine whether new input can still be staged for this recipient.
    pub fn is_live(&self) -> bool {
        !self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retired
    }

    /// Check whether the attached recipient still has owed inputs.
    pub fn is_empty(&self) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_id
            .is_empty()
    }

    /// Take shared references to the current committed pending entries in admission order.
    pub fn snapshot(&self) -> Vec<Arc<PendingMessage>> {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_order
            .values()
            .cloned()
            .collect()
    }

    /// Check an input's residency while staging dispatch or receiving acceptance.
    pub fn contains(&self, id: &str) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .by_id
            .contains_key(id)
    }

    /// Get one resident input by its queue ID.
    pub fn get(&self, id: &str) -> Option<Arc<PendingMessage>> {
        let messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let order = messages.by_id.get(id)?;
        messages.by_order.get(order).cloned()
    }

    /// Get the prepared check-result rows and run IDs for this exact originating exchange.
    pub fn pending_check_results(&self, exchange_id: &str) -> Vec<(Arc<PendingMessage>, String)> {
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
    pub fn pending_complete_check_ids(&self, exchange_id: &str) -> Vec<String> {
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
    pub fn pending_steer_ids(&self, exchange_id: &str) -> Vec<String> {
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
    pub fn hold_for_tool_confirmation(&self, turn: &str, item: &str, ids: Vec<String>) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if messages.retired {
            return;
        }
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

    /// Consume pending inputs when the provider confirms their tool.
    pub fn confirm_tool(&self, turn: &str, item: &str) {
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
                messages.remove(&id);
            }
            self.changed.notify_one();
        }
    }

    /// Release the tool route when its observation ends or the owner collects it.
    pub fn release_tool_confirmation(&self, turn: &str, item: &str) {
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
    pub fn awaits_tool_confirmation(&self, id: &str) -> bool {
        self.messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .held_ids
            .contains(id)
    }

    /// Retire an accepted or cancelled entry in this generation.
    pub fn remove(&self, id: &str) {
        let mut messages = self
            .messages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if messages.remove(id) {
            self.changed.notify_one();
        }
    }
}

impl PendingQueue {
    fn remove(&mut self, id: &str) -> bool {
        let Some(order) = self.by_id.remove(id) else {
            return false;
        };
        self.by_order.remove(&order);
        if let Some(exchange_id) = self.check_exchange_by_order.remove(&order)
            && let std::collections::hash_map::Entry::Occupied(mut exchange) =
                self.check_results_by_exchange.entry(exchange_id)
        {
            exchange.get_mut().remove(&order);
            if exchange.get().is_empty() {
                exchange.remove();
            }
        }
        if let Some(exchange_id) = self.steering_exchange_by_order.remove(&order)
            && let std::collections::hash_map::Entry::Occupied(mut exchange) =
                self.steering_by_exchange.entry(exchange_id)
        {
            exchange.get_mut().remove(&order);
            if exchange.get().is_empty() {
                exchange.remove();
            }
        }
        true
    }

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

#[cfg(test)]
mod tests;
