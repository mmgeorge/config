//! Keep prepared inputs for the lifetime of the recipient that can deliver
//! them.

use {
  crate::error::{Result, ensure},
  forge_exchange::input::{
    AttachmentSelection, InputKind, InputMessage, InputSubmissionTarget, ProviderInput,
    QuestionMessageKind,
  },
  forge_provider_api::forge::TurnKind,
  rusqlite::Connection,
  std::{
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
  },
};

/// Route an owed input without reloading its producer's record.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum PendingSource {
  /// The prepared input supplies its own route facts.
  Input,
  /// A reply whose live delivery uses question and task ownership.
  Question(QuestionSource),
  /// Informational input whose live dispatch can use its original clarification
  /// target.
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

/// Decide whether a tool consumes the inputs it held.
#[derive(Clone, Copy, Eq, PartialEq)]
pub(crate) enum ToolResolution {
  /// Consume the held inputs after provider confirmation.
  Confirmed,
  /// Make the held inputs available for delivery.
  Released,
}

/// Select which state to retire for a pending input.
#[derive(Clone, Copy, Eq, PartialEq)]
pub(crate) enum PendingRemoval {
  /// Retire only the pending input.
  Input,
  /// Retire only the view reservation.
  Reservation,
  /// Retire the pending input and view reservation together.
  Both,
}

/// One prepared input owed to a provider-backed session.
#[derive(Debug, Eq, PartialEq)]
pub(crate) struct PendingMessage {
  /// Local key used to settle this entry.
  pub(crate) id: String,
  /// Session whose owner can send the input.
  pub(crate) recipient_session_id: String,
  /// Prepared provider input, including its authored prompt reference.
  pub(crate) input: ProviderInput,
  /// Source-specific dispatch facts.
  pub(crate) source: PendingSource,
}

impl PendingMessage {
  /// Prepare an entry from its already admitted provider input.
  pub(crate) fn prepare(id: String, recipient_session_id: String, input: &ProviderInput) -> Result<Self> {
    Self::with_source(id, recipient_session_id, input, PendingSource::Input)
  }

  /// Prepare a reply with the question facts the live owner uses for routing.
  pub(crate) fn prepare_question(
    id: String,
    recipient_session_id: String,
    input: &ProviderInput,
    source: QuestionSource,
  ) -> Result<Self> {
    Self::with_source(id, recipient_session_id, input, PendingSource::Question(source))
  }

  /// Queue a clarification with its input ID and validated question target.
  pub(crate) fn prepare_clarification(
    recipient_session_id: String,
    message: &InputMessage,
  ) -> Result<Self> {
    let InputKind::Clarification { target } = &message.kind
    else {
      crate::error::bail!("pending clarification requires a clarification target");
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

  /// Prepare user steering under its original exchange for rollback and
  /// recovery.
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

  /// Get the originating exchange of a check result.
  pub(crate) fn result_exchange_id(&self) -> Option<&str> {
    self
      .check_result()
      .map(|result| result.exchange_id.as_str())
  }

  /// Check whether an explicit history restore removes this input's owning
  /// exchange.
  pub(super) fn invalidated_by(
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
        InputSubmissionTarget::Question { question_id, .. }
        | InputSubmissionTarget::PlanReview { question_id, .. } => {
          forge_history::question::exchange_id(connection, recipient, question_id.as_str())?
            .as_deref()
            .is_some_and(|exchange_id| removed.contains(exchange_id))
        },
        InputSubmissionTarget::Chat | InputSubmissionTarget::StatusDiff { .. } => false,
      },
    })
  }

  fn check_result(&self) -> Option<&forge_provider_api::forge::CheckResult> {
    let TurnKind::CheckResult { result } = self.input.turn().kind()
    else {
      return None;
    };
    Some(result)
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

/// Supplemental question reply facts used when there is still an active
/// recipient.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct QuestionSource {
  /// Operation identity within the recipient session.
  pub(crate) operation_id: String,
  /// Exchange addresses that own the replies in the bundle.
  pub(crate) exchange_ids: Vec<String>,
  /// Task that owned the question, when present.
  pub(crate) task_id: Option<String>,
  /// The initiating question action before provider encoding.
  pub(crate) message_kind: QuestionMessageKind,
  /// Display text to retain when the reply opens an exchange.
  pub(crate) text: String,
}

/// Find the pending inputs of a live session in this history root.
#[derive(Default)]
pub(super) struct PendingInputRegistry {
  sessions: Mutex<HashMap<String, Weak<PendingInputs>>>,
}

impl PendingInputRegistry {
  /// Get the inputs of the current live session.
  pub(super) fn get(&self, session_id: &str) -> Option<Arc<PendingInputs>> {
    self
      .sessions
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .get(session_id)
      .and_then(Weak::upgrade)
      .filter(|pending| pending.is_live())
  }

  /// Replace the session's pending inputs after its new queue has opened.
  pub(super) fn attach(&self, session_id: &str, pending: &Arc<PendingInputs>) {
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
}

/// Keep unsent inputs and view reservations for one live session.
#[derive(Default)]
pub(crate) struct PendingInputs {
  queue: Mutex<PendingQueue>,
  changed: Arc<tokio::sync::Notify>,
}

impl PendingInputs {
  /// Share one wake signal for pending messages and editable drafts.
  pub(crate) fn changed(&self) -> &Arc<tokio::sync::Notify> {
    &self.changed
  }

  /// Queue saved input while its session is live.
  pub(crate) fn publish(&self, message: PendingMessage) {
    let mut queue = self.lock();
    if queue.live && queue.insert(message) {
      self.changed.notify_one();
    }
  }

  /// Publish a committed discussion opening to this session.
  pub(super) fn publish_view(&self, input_id: String) {
    let mut queue = self.lock();
    if queue.live {
      queue.view_inputs.insert(input_id);
    }
  }

  /// Capture the reserved input IDs for this recipient.
  pub(super) fn view_inputs(&self) -> Vec<String> {
    self.lock().view_inputs.iter().cloned().collect()
  }

  /// Close this queue and discard its inputs and view reservations.
  pub(crate) fn retire(&self) {
    let mut queue = self.lock();
    if !queue.live {
      return;
    }
    *queue = PendingQueue::default();
    self.changed.notify_one();
  }

  /// Determine whether new input can still be staged for this recipient.
  pub(crate) fn is_live(&self) -> bool {
    self.lock().live
  }

  /// Check whether the attached recipient still has owed inputs.
  pub(crate) fn is_empty(&self) -> bool {
    self.lock().by_id.is_empty()
  }

  /// Take shared references to the current committed pending entries in
  /// admission order, cloning only the matching references.
  pub(crate) fn snapshot(&self, include: impl Fn(&PendingMessage) -> bool) -> Vec<Arc<PendingMessage>> {
    self
      .lock()
      .by_order
      .values()
      .filter(|message| include(message))
      .cloned()
      .collect()
  }

  /// Check whether the session still has this input.
  pub(crate) fn contains(&self, id: &str) -> bool {
    self.lock().by_id.contains_key(id)
  }

  /// Get one cached input by its queue ID.
  pub(crate) fn get(&self, id: &str) -> Option<Arc<PendingMessage>> {
    let queue = self.lock();
    let order = queue.by_id.get(id)?;
    queue.by_order.get(order).cloned()
  }

  /// Check whether any result still awaits acceptance for the originating
  /// exchange.
  pub(crate) fn has_check_result(&self, exchange_id: &str) -> bool {
    self
      .lock()
      .check_results_by_exchange
      .contains_key(exchange_id)
  }

  /// Get the check-result inputs and run IDs in queue order for the selected
  /// exchange.
  pub(crate) fn check_results(&self, exchange_id: &str) -> Vec<(Arc<PendingMessage>, String)> {
    self
      .lock()
      .check_results_by_exchange
      .get(exchange_id)
      .into_iter()
      .flat_map(|results| results.values())
      .filter_map(|message| Some((message.clone(), message.check_result()?.run_id.clone())))
      .collect()
  }

  /// Get finished runs that still have a result queued for the selected
  /// exchange.
  pub(crate) fn finished_check_ids(&self, exchange_id: &str) -> Vec<String> {
    self
      .lock()
      .check_results_by_exchange
      .get(exchange_id)
      .into_iter()
      .flat_map(|results| results.values())
      .filter_map(|message| message.check_result())
      .map(|result| result.run_id.clone())
      .collect()
  }

  /// Get pending steering inputs for the selected exchange in queue order.
  pub(crate) fn steering_ids(&self, exchange_id: &str) -> Vec<String> {
    self
      .lock()
      .steering_by_exchange
      .get(exchange_id)
      .into_iter()
      .flat_map(|steers| steers.values())
      .map(|message| message.id.clone())
      .collect()
  }

  /// Keep answers with the tool until the provider confirms its reply.
  pub(crate) fn hold_for_tool_confirmation(&self, turn: &str, item: &str, ids: Vec<String>) {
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

  /// Release a tool's hold and consume its inputs only on confirmation.
  pub(crate) fn resolve_tool(&self, turn: &str, item: &str, resolution: ToolResolution) {
    let mut queue = self.lock();
    let Some(ids) = queue.held_by_tool.remove(&(turn.to_owned(), item.to_owned())) else {
      return;
    };
    for id in ids {
      queue.held_ids.remove(&id);
      if resolution == ToolResolution::Confirmed {
        queue.remove(&id);
      }
    }
    self.changed.notify_one();
  }

  /// Check whether the session is waiting for a tool to consume this input.
  pub(crate) fn awaits_tool_confirmation(&self, id: &str) -> bool {
    self.lock().held_ids.contains(id)
  }

  /// Remove input, a view reservation, or both. Wake only for removed input.
  pub(crate) fn remove(&self, id: &str, removal: PendingRemoval) {
    let mut queue = self.lock();
    if removal != PendingRemoval::Input {
      queue.view_inputs.remove(id);
    }
    if removal != PendingRemoval::Reservation && queue.remove(id) {
      self.changed.notify_one();
    }
  }

  fn lock(&self) -> std::sync::MutexGuard<'_, PendingQueue> {
    self
      .queue
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
  }
}

#[derive(Default)]
struct PendingQueue {
  live: bool,
  view_inputs: BTreeSet<String>,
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
    let Some(order) = self.by_id.remove(id)
    else {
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

    let Entry::Vacant(entry) = self.by_id.entry(message.id.clone())
    else {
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
      self
        .check_results_by_exchange
        .entry(exchange.to_owned())
        .or_default()
        .insert(order, message.clone());
    }
    if let PendingSource::Steering { exchange_id } = &message.source {
      self
        .steering_by_exchange
        .entry(exchange_id.clone())
        .or_default()
        .insert(order, message.clone());
    }
  }
}

#[cfg(test)]
mod tests;
