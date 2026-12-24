//! Keep prepared inputs for the lifetime of the recipient that can deliver them.

use std::{
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
};

use forge_exchange::input::{
    AttachmentSelection, InputKind, InputMessage, InputSubmissionTarget, ProviderInput,
    QuestionMessageKind,
};
use forge_provider_api::forge::TurnKind;
use rusqlite::{Connection, OptionalExtension};

use crate::{Result, ensure};

/// A queued input visible before the provider admits it to an exchange.
#[derive(Clone, Debug)]
pub enum PendingView {
    /// An ordered Status request still waiting for its own exchange.
    StatusChange(Arc<InputMessage>),
    /// An inline discussion prompt awaiting admission or a steering claim.
    DiscussionInput(Arc<InputMessage>),
}

/// Route an owed input without reloading its producer's record.
#[derive(Clone, Debug, Eq, PartialEq)]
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
        /// Attachment selections from the original input.
        attachments: Vec<AttachmentSelection>,
    },
    /// A steer retains the exchange that first admitted the input.
    Steering {
        /// Exchange owning the original steering admission.
        exchange_id: String,
    },
}

/// One prepared input owed to a provider-backed session.
#[derive(Debug, Eq, PartialEq)]
pub struct PendingMessage {
    /// Local key used to settle this entry.
    pub id: String,
    /// Session whose owner can send the input.
    pub recipient_session_id: String,
    /// Prepared provider input, including its authored prompt reference.
    pub input: ProviderInput,
    /// Source-specific dispatch facts.
    pub source: PendingSource,
}

impl PendingMessage {
    /// Prepare an entry from its already admitted provider input.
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

    /// Queue a clarification with its input ID and validated question target.
    pub fn prepare_clarification(
        recipient_session_id: String,
        message: &InputMessage,
    ) -> Result<Self> {
        let InputKind::Clarification { target } = &message.kind else {
            crate::bail!("pending clarification requires a clarification target");
        };
        let source = PendingSource::Clarification {
            target: target.clone(),
            text: message.text.clone(),
            attachments: message.attachments.clone(),
        };
        Self::with_source(
            message.id.as_str().to_owned(),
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

    /// Get the originating exchange of a check result.
    pub fn result_exchange_id(&self) -> Option<&str> {
        self.check_result().map(|result| result.exchange_id.as_str())
    }

    fn check_result(&self) -> Option<&forge_provider_api::forge::CheckResult> {
        let TurnKind::CheckResult { result } = self.input.turn().kind() else {
            return None;
        };
        Some(result)
    }

    /// Check whether an explicit history restore removes this input's owning exchange.
    pub fn invalidated_by(
        &self,
        connection: &Connection,
        recipient: &str,
        removed: &BTreeSet<&str>,
    ) -> Result<bool> {
        Ok(match &self.source {
            PendingSource::Input => self
                .result_exchange_id()
                .is_some_and(|exchange_id| removed.contains(exchange_id)),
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
                InputSubmissionTarget::Chat | InputSubmissionTarget::StatusDiff { .. } => {
                    false
                }
            },
        })
    }

    fn with_source(
        id: String,
        recipient_session_id: String,
        input: &ProviderInput,
        source: PendingSource,
    ) -> Result<Self> {
        ensure!(!id.trim().is_empty(), "pending message identity is empty");
        Ok(Self {
            id,
            recipient_session_id,
            input: input.clone(),
            source,
        })
    }
}

/// Supplemental question reply facts used when there is still an active recipient.
#[derive(Clone, Debug, Eq, PartialEq)]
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

/// Find the pending inputs of a live session in this history root.
#[derive(Default)]
pub struct PendingInputRegistry {
    sessions: Mutex<HashMap<String, Weak<PendingInputs>>>,
}

impl PendingInputRegistry {
    /// Get the inputs of the current live session.
    pub fn get(&self, session_id: &str) -> Option<Arc<PendingInputs>> {
        self.sessions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(session_id)
            .and_then(Weak::upgrade)
            .filter(|pending| pending.is_live())
    }

    /// Replace the session's pending inputs after its new queue has opened.
    pub fn attach(&self, session_id: &str, pending: &Arc<PendingInputs>) {
        let mut sessions = self
            .sessions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(previous) = sessions.get(session_id).and_then(Weak::upgrade) {
            previous.retire();
        }
        pending.lock().live = true;
        sessions.retain(|_, pending| pending.strong_count() > 0);
        sessions.insert(session_id.to_owned(), Arc::downgrade(pending));
    }

    /// Capture the live view reservations across attached recipients.
    pub fn view_inputs(&self) -> Vec<(String, PendingView)> {
        let sessions = self
            .sessions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let mut views = Vec::new();
        for (session, pending) in sessions.iter() {
            if let Some(pending) = pending.upgrade() {
                let queue = pending.lock();
                views.extend(queue.view_inputs.values().map(|view| (session.clone(), view.clone())));
            }
        }
        views
    }
}

/// Keep unsent inputs and view reservations for one live session.
#[derive(Default)]
pub struct PendingInputs {
    queue: Mutex<PendingQueue>,
    changed: Arc<tokio::sync::Notify>,
}

impl PendingInputs {
    /// Share the wake signal with the session's editor queue.
    pub fn new(changed: Arc<tokio::sync::Notify>) -> Self {
        Self { queue: Mutex::default(), changed }
    }

    /// Queue saved input while its session is live.
    pub fn publish(&self, message: PendingMessage) {
        let mut queue = self.lock();
        if queue.live && queue.insert(message) {
            self.changed.notify_one();
        }
    }

    /// Publish a committed view reservation to this session.
    pub fn publish_view(&self, view: PendingView) {
        let message = match &view {
            PendingView::StatusChange(message) | PendingView::DiscussionInput(message) => message,
        };
        let mut queue = self.lock();
        if queue.live {
            queue.view_inputs.insert(message.id.as_str().to_owned(), view);
        }
    }

    /// Retire only the view reservation when provider admission commits.
    pub fn remove_view(&self, id: &str) {
        self.lock().view_inputs.remove(id);
    }

    /// Close this queue and discard its inputs and view reservations.
    pub fn retire(&self) {
        let mut queue = self.lock();
        *queue = PendingQueue::default();
        self.changed.notify_one();
    }

    /// Determine whether new input can still be staged for this recipient.
    pub fn is_live(&self) -> bool {
        self.lock().live
    }

    /// Check whether the attached recipient still has owed inputs.
    pub fn is_empty(&self) -> bool {
        self.lock().by_id.is_empty()
    }

    /// Take shared references to the current committed pending entries in admission order.
    pub fn snapshot(&self) -> Vec<Arc<PendingMessage>> {
        self.lock().by_order.values().cloned().collect()
    }

    /// Check whether the session still has this input.
    pub fn contains(&self, id: &str) -> bool {
        self.lock().by_id.contains_key(id)
    }

    /// Get one cached input by its queue ID.
    pub fn get(&self, id: &str) -> Option<Arc<PendingMessage>> {
        let queue = self.lock();
        let order = queue.by_id.get(id)?;
        queue.by_order.get(order).cloned()
    }

    /// Check whether any result still awaits acceptance for the originating exchange.
    pub fn has_check_result(&self, exchange_id: &str) -> bool {
        self.lock().check_results_by_exchange.contains_key(exchange_id)
    }

    /// Get the check-result inputs and run IDs in queue order for the selected exchange.
    pub fn check_results(&self, exchange_id: &str) -> Vec<(Arc<PendingMessage>, String)> {
        self.lock()
            .check_results_by_exchange
            .get(exchange_id)
            .into_iter()
            .flat_map(|results| results.values())
            .filter_map(|message| {
                Some((message.clone(), message.check_result()?.run_id.clone()))
            })
            .collect()
    }

    /// Get finished runs that still have a result queued for the selected exchange.
    pub fn finished_check_ids(&self, exchange_id: &str) -> Vec<String> {
        self.lock()
            .check_results_by_exchange
            .get(exchange_id)
            .into_iter()
            .flat_map(|results| results.values())
            .filter_map(|message| message.check_result())
            .filter(|result| result.complete)
            .map(|result| result.run_id.clone())
            .collect()
    }

    /// Get pending steering inputs for the selected exchange in queue order.
    pub fn steering_ids(&self, exchange_id: &str) -> Vec<String> {
        self.lock()
            .steering_by_exchange
            .get(exchange_id)
            .into_iter()
            .flat_map(|steers| steers.values())
            .map(|message| message.id.clone())
            .collect()
    }

    /// Keep answers with the tool until the provider confirms its reply.
    pub fn hold_for_tool_confirmation(&self, turn: &str, item: &str, ids: Vec<String>) {
        let mut queue = self.lock();
        if !queue.live {
            return;
        }
        let new_ids: Vec<_> = ids
            .into_iter()
            .filter(|id| queue.held_ids.insert(id.clone()))
            .collect();
        queue
            .held_by_tool
            .entry((turn.to_owned(), item.to_owned()))
            .or_default()
            .extend(new_ids);
    }

    /// Consume pending inputs when the provider confirms their tool.
    pub fn confirm_tool(&self, turn: &str, item: &str) {
        let mut queue = self.lock();
        if let Some(ids) = queue
            .held_by_tool
            .remove(&(turn.to_owned(), item.to_owned()))
        {
            for id in ids {
                queue.held_ids.remove(&id);
                queue.remove(&id);
            }
            self.changed.notify_one();
        }
    }

    /// Release pending answers from a tool that can no longer consume them.
    pub fn release_tool_confirmation(&self, turn: &str, item: &str) {
        let mut queue = self.lock();
        if let Some(ids) = queue
            .held_by_tool
            .remove(&(turn.to_owned(), item.to_owned()))
        {
            for id in ids {
                queue.held_ids.remove(&id);
            }
            self.changed.notify_one();
        }
    }

    /// Check whether the session is waiting for a tool to consume this input.
    pub fn awaits_tool_confirmation(&self, id: &str) -> bool {
        self.lock().held_ids.contains(id)
    }

    /// Remove an accepted or cancelled input.
    pub fn remove(&self, id: &str) {
        let mut queue = self.lock();
        if queue.remove(id) {
            self.changed.notify_one();
        }
    }

    /// Remove the queued input and its view reservation before waking the session.
    pub fn remove_with_view(&self, id: &str) {
        let mut queue = self.lock();
        queue.view_inputs.remove(id);
        if queue.remove(id) {
            self.changed.notify_one();
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, PendingQueue> {
        self.queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

#[derive(Default)]
struct PendingQueue {
    live: bool,
    view_inputs: BTreeMap<String, PendingView>,
    next_order: u64,
    by_id: HashMap<String, u64>,
    by_order: BTreeMap<u64, Arc<PendingMessage>>,
    check_results_by_exchange: HashMap<String, BTreeMap<u64, Arc<PendingMessage>>>,
    steering_by_exchange: HashMap<String, BTreeMap<u64, Arc<PendingMessage>>>,
    held_by_tool: HashMap<(String, String), Vec<String>>,
    held_ids: HashSet<String>,
}

impl PendingQueue {
    fn remove(&mut self, id: &str) -> bool {
        let Some(order) = self.by_id.remove(id) else {
            return false;
        };
        let message = self.by_order.remove(&order).expect("indexed pending input");
        if let Some(exchange) = message.result_exchange_id() {
            Self::remove_index(&mut self.check_results_by_exchange, exchange, order);
        }
        if let PendingSource::Steering { exchange_id } = &message.source {
            Self::remove_index(&mut self.steering_by_exchange, exchange_id, order);
        }
        true
    }

    fn remove_index(
        index: &mut HashMap<String, BTreeMap<u64, Arc<PendingMessage>>>,
        exchange: &str,
        order: u64,
    ) {
        if let Some(pending) = index.get_mut(exchange) {
            pending.remove(&order);
            if pending.is_empty() {
                index.remove(exchange);
            }
        }
    }

    fn insert(&mut self, message: PendingMessage) -> bool {
        use std::collections::hash_map::Entry;

        let Entry::Vacant(entry) = self.by_id.entry(message.id.clone()) else {
            return false;
        };
        let order = self.next_order;
        self.next_order += 1;
        entry.insert(order);
        let message = Arc::new(message);
        self.index_exchange(order, &message);
        self.by_order.insert(order, message);
        true
    }

    fn index_exchange(&mut self, order: u64, message: &Arc<PendingMessage>) {
        if let Some(exchange) = message.result_exchange_id() {
            self.check_results_by_exchange
                .entry(exchange.to_owned())
                .or_default()
                .insert(order, message.clone());
        }
        if let PendingSource::Steering { exchange_id } = &message.source {
            self.steering_by_exchange
                .entry(exchange_id.clone())
                .or_default()
                .insert(order, message.clone());
        }
    }
}
