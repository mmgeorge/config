mod message;
#[cfg(any(test, feature = "test-fixtures"))]
pub mod test_support;
mod tool;

pub use forge_output::ToolOutputText;
pub use forge_provider_api::turn::TurnOutcome;
pub use tool::{ToolCall, ToolExecution, ToolInstant, ToolState, ToolStore};
pub use tool::{ToolFinishUndo, ToolTurnFinish};
pub use tool::{ToolKind, ToolStoreLoadError};
pub use tool::{ToolLifecycle, native_outcome_line};

pub use message::{Message, MessageDisplay, MessageKind, MessageState, TurnItem};
pub use message::{MessageAppendUndo, MessageContent, MessageLifecycleUndo, SavedMessage};

use crate::error::{Result, ensure};
use forge_provider_api::{AgentMessageRole, MessageClassification};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use forge_provider_api::TurnAddress;

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Separates an active provider turn from its permanent outcome.
pub enum TurnState {
    /// Provider events may still extend the execution.
    Running,
    /// Execution timing and outcome are fixed; correlated late output may still arrive.
    Finished {
        /// The provider or cancellation boundary that settled execution.
        outcome: TurnOutcome,
    },
}

/// Report which metadata changed on a turn.
#[derive(Clone, Copy, Debug)]
pub enum TurnMetadataChange {
    /// The provider confirmed a new model.
    ModelResolved,
    /// The provider reported a new failure diagnostic.
    Diagnostic,
}

/// Retain the native result and the exact turn records it changes.
#[derive(Debug)]
pub struct TurnUpdate {
    pub address: TurnAddress,
    pub turn_id: String,
    pub previous_state: TurnState,
    pub started_at_ms: i64,
    pub previous_completed_at_ms: Option<i64>,
    pub previous_settled_reported_duration_ms: Option<u64>,
    pub completed: forge_provider_api::CompletedTurn,
    pub reported_duration_ms: Option<u64>,
    previous_measured_duration_ms: Option<u128>,
    reports: BTreeMap<forge_provider_api::identity::UsageReportId, UsageReportUpdate>,
    streaming: Vec<StreamingMessageFinish>,
}

#[derive(Debug)]
struct UsageReportUpdate {
    previous: Option<forge_provider_api::TurnUsageReport>,
    merged: Option<forge_provider_api::TurnUsageReport>,
}

#[derive(Debug)]
pub struct StreamingMessageFinish {
    pub id: String,
    pub provider_id: forge_provider_api::ItemId,
    pub kind: MessageKind,
    pub classification: MessageClassification,
    pub bytes: usize,
    pub body: Option<String>,
    pub append_sequence: u64,
    pub settled_role: Option<AgentMessageRole>,
    pub awaiting_child: bool,
    visible: bool,
    layout_changed: bool,
}

impl StreamingMessageFinish {
    /// Apply the prepared role and interrupted state to the original message metadata.
    pub fn apply_to(&self, message: &mut Message) {
        debug_assert!(self.matches_metadata(message));
        finish_streaming_message(message, self.settled_role);
        if self.body.is_some() {
            message.state = MessageState::Completed;
        }
    }

    fn matches_metadata(&self, message: &Message) -> bool {
        message.id() == self.id
            && message.provider_id == self.provider_id
            && message.kind() == self.kind
            && message.state == MessageState::Streaming
            && message.classification() == self.classification
            && message.append_sequence == self.append_sequence
            && message.has_visible_text == self.visible
    }
}

impl TurnUpdate {
    pub fn streaming_message_ids(&self) -> impl Iterator<Item = &str> {
        self.streaming_messages().map(|message| message.id.as_str())
    }

    pub fn streaming_messages(&self) -> impl Iterator<Item = &StreamingMessageFinish> {
        self.streaming.iter().rev()
    }

    pub fn changed_usage_reports(
        &self,
    ) -> impl Iterator<
        Item = (
            &forge_provider_api::TurnUsageReport,
            Option<&forge_provider_api::TurnUsageReport>,
        ),
    > {
        self.reports
            .values()
            .filter_map(|edit| Some((edit.merged.as_ref()?, edit.previous.as_ref())))
    }

    pub fn changes_message_layout(&self) -> bool {
        self.streaming.iter().any(|message| message.layout_changed)
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "TurnWire")]
/// Owns the identity and lifecycle of one provider turn within an exchange.
pub struct Turn {
    id: String,
    provider: TurnAddress,
    state: TurnState,
    #[serde(default)]
    completed: Option<forge_provider_api::CompletedTurn>,
    #[serde(skip)]
    retained_provider_boundary: Option<forge_provider_api::CheckpointId>,
    #[serde(default)]
    resolved_model: Option<forge_provider_api::ResolvedModel>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    access_label: Option<String>,
    started_at_ms: i64,
    completed_at_ms: Option<i64>,
    reported_duration_ms: Option<u64>,
    /// Measurement retained at settlement, even when later observations amend the live total.
    #[serde(skip)]
    settled_reported_duration_ms: Option<u64>,
    #[serde(skip)]
    measured_duration_ms: Option<u128>,
    #[serde(skip)]
    pub model_activity: Option<crate::metrics::timing::ModelActivity>,
    /// Settled duration retained without the in-memory monotonic spans.
    #[serde(skip)]
    pub estimated_model_active_ms: u64,
    /// Model-active intervals from native wait boundaries on the live turn clock.
    #[serde(skip)]
    pub native_model_active_spans: Option<Vec<(std::time::Instant, std::time::Instant)>>,
    #[serde(default)]
    errors: Vec<forge_provider_api::ProviderOperationError>,
    #[serde(default)]
    usage_reports: std::collections::BTreeMap<
        forge_provider_api::identity::UsageReportId,
        forge_provider_api::TurnUsageReport,
    >,
    #[serde(default)]
    usage: Option<forge_provider_api::usage::TokenUsage>,
    message: Vec<Message>,
    item: Vec<TurnItem>,
    #[serde(skip)]
    message_by_provider: HashMap<forge_provider_api::ItemId, usize>,
    #[serde(skip)]
    message_by_id: HashMap<String, usize>,
    #[serde(skip)]
    tool_id: HashSet<String>,
    #[serde(skip)]
    reasoning_summary: BTreeSet<usize>,
    #[serde(skip)]
    streaming_message: BTreeSet<usize>,
}

impl PartialEq for Turn {
    /// Compare published fields independently of cached state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            id,
            provider,
            state,
            completed,
            retained_provider_boundary: _,
            resolved_model,
            access_label,
            started_at_ms,
            completed_at_ms,
            reported_duration_ms,
            settled_reported_duration_ms: _,
            measured_duration_ms: _,
            model_activity: _,
            estimated_model_active_ms: _,
            native_model_active_spans: _,
            errors,
            usage_reports,
            usage,
            message,
            item,
            message_by_provider: _,
            message_by_id: _,
            tool_id: _,
            reasoning_summary: _,
            streaming_message: _,
        } = self;
        *state == other.state
            && *completed_at_ms == other.completed_at_ms
            && *id == other.id
            && *provider == other.provider
            && *completed == other.completed
            && *resolved_model == other.resolved_model
            && *access_label == other.access_label
            && *started_at_ms == other.started_at_ms
            && *reported_duration_ms == other.reported_duration_ms
            && *errors == other.errors
            && *usage_reports == other.usage_reports
            && *usage == other.usage
            && *message == other.message
            && *item == other.item
    }
}

/// Restore the lifecycle fields changed by synthetic terminal settlement.
pub struct TurnFinishUndo {
    streaming: BTreeSet<usize>,
    unclassified: Vec<usize>,
}

#[derive(Deserialize)]
struct TurnWire {
    id: String,
    provider: TurnAddress,
    state: TurnState,
    #[serde(default)]
    completed: Option<forge_provider_api::CompletedTurn>,
    #[serde(default)]
    resolved_model: Option<forge_provider_api::ResolvedModel>,
    #[serde(default)]
    access_label: Option<String>,
    started_at_ms: i64,
    completed_at_ms: Option<i64>,
    reported_duration_ms: Option<u64>,
    #[serde(default)]
    errors: Vec<forge_provider_api::ProviderOperationError>,
    #[serde(default)]
    usage_reports: std::collections::BTreeMap<
        forge_provider_api::identity::UsageReportId,
        forge_provider_api::TurnUsageReport,
    >,
    #[serde(default)]
    usage: Option<forge_provider_api::usage::TokenUsage>,
    message: Vec<Message>,
    item: Vec<TurnItem>,
}

/// Reject persisted state that contradicts canonical native result evidence.
#[derive(Debug, thiserror::Error)]
enum TurnLoadError {
    #[error("persisted turn identity disagrees with its original invocation owner")]
    TurnIdentity,
    #[error("persisted turn contradicts its admitted item identities or content families")]
    Content,
    /// The retained outcome or native result timestamp differs from the turn state.
    #[error("persisted turn contradicts its collected native result")]
    FinalState,
    /// Retained accounting omits or misidentifies a final usage report.
    #[error("persisted turn contradicts its final native accounting")]
    Accounting,
    /// Reported measurements changed across persistence.
    #[error(transparent)]
    Usage(#[from] forge_provider_api::UsageReportError),
}

impl Turn {
    /// Admit one provider start event into the owning exchange.
    pub fn new(id: String, provider: TurnAddress, now_ms: i64) -> Self {
        Self {
            id,
            provider,
            state: TurnState::Running,
            completed: None,
            retained_provider_boundary: None,
            resolved_model: None,
            access_label: None,
            started_at_ms: now_ms,
            model_activity: None,
            estimated_model_active_ms: 0,
            native_model_active_spans: None,
            completed_at_ms: None,
            reported_duration_ms: None,
            settled_reported_duration_ms: None,
            measured_duration_ms: None,
            errors: Vec::new(),
            usage_reports: Default::default(),
            usage: None,
            message: Vec::new(),
            item: Vec::new(),
            message_by_provider: HashMap::new(),
            message_by_id: HashMap::new(),
            tool_id: HashSet::new(),
            reasoning_summary: BTreeSet::new(),
            streaming_message: BTreeSet::new(),
        }
    }

    /// Return the local identity independently of provider naming.
    pub fn id(&self) -> &str {
        &self.id
    }

    /// Return the provider address used for event and control admission.
    pub fn provider(&self) -> &TurnAddress {
        &self.provider
    }

    /// Return the immutable native start evidence.
    pub fn started_at_ms(&self) -> i64 {
        self.started_at_ms
    }

    /// Get the effective filesystem access recorded at dispatch.
    pub fn access_label(&self) -> Option<&str> {
        self.access_label.as_deref()
    }

    /// Attach dispatch metadata to a newly admitted turn before saving its header.
    pub fn record_access_label(&mut self, label: Option<&str>) {
        debug_assert!(self.access_label.is_none());
        self.access_label = label.map(str::to_owned);
    }

    /// Return when the turn ended, or `None` while it runs.
    pub fn completed_at_ms(&self) -> Option<i64> {
        self.completed_at_ms
    }

    /// Return the current execution state.
    pub fn state(&self) -> TurnState {
        self.state
    }

    /// Report whether the provider completed this turn without a limiting stop reason.
    pub fn completed_normally(&self) -> bool {
        matches!(
            self.state(),
            TurnState::Finished {
                outcome: TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
            }
        )
    }

    /// Get the immutable native result and its successful provider collection boundary.
    pub fn completed(&self) -> Option<&forge_provider_api::CompletedTurn> {
        self.completed.as_ref()
    }

    /// Get the native boundary committed for this provider turn.
    pub fn provider_boundary(&self) -> Option<&forge_provider_api::CheckpointId> {
        self.completed()
            .and_then(|completed| completed.result().checkpoint_id())
            .or(self.retained_provider_boundary.as_ref())
    }

    /// Return only native confirmation for this original turn.
    pub fn resolved_model(&self) -> Option<&forge_provider_api::ResolvedModel> {
        self.resolved_model.as_ref()
    }

    /// Record a model confirmation or diagnostic, ignoring duplicates.
    pub(crate) fn update_metadata(
        &mut self,
        event: &forge_provider_api::TurnEvent,
    ) -> Result<Option<TurnMetadataChange>> {
        match event {
            forge_provider_api::TurnEvent::ModelResolved(model) => {
                if self
                    .resolved_model()
                    .is_some_and(|previous| previous.model_id == model.model_id)
                {
                    return Ok(None);
                }
                ensure!(
                    self.state == TurnState::Running || self.resolved_model.is_none(),
                    "completed turn rejects model changes"
                );
                self.resolved_model = Some(model.clone());
                Ok(Some(TurnMetadataChange::ModelResolved))
            }
            forge_provider_api::TurnEvent::Error { error, .. } if !self.errors.contains(error) => {
                self.errors.push(*error);
                Ok(Some(TurnMetadataChange::Diagnostic))
            }
            _ => Ok(None),
        }
    }

    /// Validate a native result and prepare its bounded edits without changing the turn.
    pub fn prepare_finish(
        &self,
        completed: &forge_provider_api::CompletedTurn,
    ) -> Result<Option<TurnUpdate>> {
        self.prepare_finish_with_streaming(
            completed,
            self.streaming_message.iter().rev().map(|&position| {
                let message = &self.message[position];
                (message, message.text().len())
            }),
        )
    }

    /// Prepare native result using streaming message metadata in reverse admission order.
    pub fn prepare_finish_with_streaming<'message>(
        &self,
        completed: &forge_provider_api::CompletedTurn,
        streaming: impl Iterator<Item = (&'message Message, usize)>,
    ) -> Result<Option<TurnUpdate>> {
        if let Some(retained) = &self.completed {
            ensure!(retained == completed, "collected turn result cannot change");
            return Ok(None);
        }
        ensure!(
            completed.result().completed_at_ms() >= self.started_at_ms,
            "native result precedes its start"
        );
        let result = completed.result();
        self.validate_outcome(result.outcome())?;
        let mut reports = BTreeMap::new();
        for report in result.final_usage() {
            let edit = reports
                .entry(report.report_id().clone())
                .or_insert_with(|| UsageReportUpdate {
                    previous: self.usage_reports.get(report.report_id()).cloned(),
                    merged: None,
                });
            if let Some(merged) =
                Self::merge_report(edit.merged.as_ref().or(edit.previous.as_ref()), report)?
            {
                edit.merged = Some(merged);
            }
        }
        let mut measured_duration_ms = self.measured_duration_ms;
        for edit in reports.values() {
            if let Some(duration) = edit
                .merged
                .as_ref()
                .and_then(|report| *report.reported_duration_ms())
                && edit
                    .previous
                    .as_ref()
                    .is_none_or(|previous| previous.reported_duration_ms().is_none())
            {
                *measured_duration_ms.get_or_insert(0) += u128::from(duration);
            }
        }
        let reported_duration_ms =
            result
                .reported_duration_ms()
                .or_else(|| match measured_duration_ms {
                    Some(duration) => u64::try_from(duration).ok(),
                    None => self.reported_duration_ms,
                });
        let mut pending_role = AgentMessageRole::Response;
        let mut finishes = Vec::new();
        for (message, bytes) in streaming {
            ensure!(
                self.state == TurnState::Running && message.state() == MessageState::Streaming,
                "native result has conflicting streaming message evidence"
            );
            let settled_role = settled_message_role(message, &mut pending_role);
            finishes.push(StreamingMessageFinish {
                id: message.id().to_owned(),
                provider_id: message.provider_id.clone(),
                kind: message.kind(),
                classification: message.classification(),
                bytes,
                body: (matches!(
                    result.outcome(),
                    forge_provider_api::turn::TurnOutcome::Completed { .. }
                ) && message.kind() != MessageKind::User)
                    .then(|| message.text().to_owned()),
                append_sequence: message.append_sequence,
                settled_role,
                awaiting_child: message.awaits_child(),
                visible: message.has_visible_text,
                layout_changed: message.has_visible_text
                    && (settled_role.is_some()
                        || message.role() == Some(AgentMessageRole::Response)),
            });
        }
        Ok(Some(TurnUpdate {
            address: self.provider.clone(),
            turn_id: self.id.clone(),
            previous_state: self.state,
            started_at_ms: self.started_at_ms,
            previous_completed_at_ms: self.completed_at_ms,
            previous_settled_reported_duration_ms: self.settled_reported_duration_ms,
            completed: completed.clone(),
            reported_duration_ms,
            previous_measured_duration_ms: self.measured_duration_ms,
            reports,
            streaming: finishes,
        }))
    }

    /// Check that the update still names the original turn and affected records.
    pub fn can_apply_finish(&self, update: &TurnUpdate) -> bool {
        self.can_apply_finish_header(update)
            && self.streaming_message.len() == update.streaming.len()
            && self
                .streaming_message
                .iter()
                .rev()
                .zip(&update.streaming)
                .all(|(&position, edit)| {
                    let message = &self.message[position];
                    edit.matches_metadata(message)
                        && message.text().len() == edit.bytes
                        && self.message_by_id.get(&edit.id) == Some(&position)
                        && self.message_by_provider.get(&edit.provider_id) == Some(&position)
                })
    }

    fn can_apply_finish_header(&self, update: &TurnUpdate) -> bool {
        self.provider == update.address
            && self.id == update.turn_id
            && self.state == update.previous_state
            && self.started_at_ms == update.started_at_ms
            && self.completed_at_ms == update.previous_completed_at_ms
            && self.settled_reported_duration_ms == update.previous_settled_reported_duration_ms
            && self.measured_duration_ms == update.previous_measured_duration_ms
            && self.completed.is_none()
            && update
                .reports
                .iter()
                .all(|(id, edit)| self.usage_reports.get(id) == edit.previous.as_ref())
    }

    /// Install the validated update after accepting its accounting.
    pub fn apply_finish(&mut self, update: &TurnUpdate) {
        debug_assert!(self.can_apply_finish(update));
        if self.state == TurnState::Running {
            for edit in &update.streaming {
                let position = self.message_by_id[&edit.id];
                edit.apply_to(&mut self.message[position]);
            }
            self.streaming_message.clear();
        }
        self.apply_finish_header(update);
    }

    /// Apply the native outcome and reports after item metadata settles.
    pub fn apply_finish_header(&mut self, update: &TurnUpdate) {
        debug_assert!(self.can_apply_finish_header(update));
        debug_assert!(self.streaming_message.is_empty());
        let result = update.completed.result();
        if self.state == TurnState::Running {
            self.state = TurnState::Finished {
                outcome: result.outcome(),
            };
        }
        for (report, _) in update.changed_usage_reports() {
            self.retain_usage_report(report.clone());
        }
        self.completed_at_ms = Some(result.completed_at_ms());
        self.completed = Some(update.completed.clone());
        self.reported_duration_ms = update.reported_duration_ms;
        self.settled_reported_duration_ms = update.reported_duration_ms;
    }

    /// Get failures natively attributed to this turn without changing its outcome.
    pub fn errors(&self) -> &[forge_provider_api::ProviderOperationError] {
        &self.errors
    }

    /// Load the latest resolved model and ordered diagnostics from a committed history read.
    pub fn restore_metadata_history(
        &mut self,
        model: Option<forge_provider_api::ResolvedModel>,
        errors: Vec<forge_provider_api::ProviderOperationError>,
    ) {
        self.resolved_model = model;
        self.errors = errors;
    }

    /// Block automatic follow-up when a native terminal reason requires explicit user action.
    pub fn requires_explicit_continuation(&self) -> bool {
        match self.state {
            TurnState::Finished {
                outcome: outcome @ TurnOutcome::Completed { .. },
            } => !outcome.permits_automatic_continuation(),
            TurnState::Finished {
                outcome: TurnOutcome::Unknown,
            } => true,
            TurnState::Running
            | TurnState::Finished {
                outcome: TurnOutcome::Failed { .. } | TurnOutcome::Interrupted,
            } => false,
        }
    }

    /// Return usage attributed to this provider turn.
    pub fn usage(&self) -> Option<&forge_provider_api::usage::TokenUsage> {
        self.usage.as_ref()
    }

    /// Return reported native duration without substituting host or collection elapsed time.
    pub fn duration_ms(&self) -> Option<u64> {
        self.reported_duration_ms
    }

    pub fn apply_usage_report(&mut self, retained: forge_provider_api::TurnUsageReport) {
        self.retain_usage_report(retained);
        self.update_reported_duration();
    }

    fn merge_report(
        retained: Option<&forge_provider_api::TurnUsageReport>,
        report: &forge_provider_api::TurnUsageReport,
    ) -> Result<Option<forge_provider_api::TurnUsageReport>, forge_provider_api::UsageReportError>
    {
        let Some(mut merged) = retained.cloned() else {
            return Ok(Some(report.clone()));
        };
        Ok(merged.merge(report)?.then_some(merged))
    }

    /// Reports can supply a missing duration, and their existing measurements are immutable.
    fn retain_usage_report(&mut self, report: forge_provider_api::TurnUsageReport) {
        let duration = *report.reported_duration_ms();
        let previous = self
            .usage_reports
            .insert(report.report_id().clone(), report);
        if let Some(duration) = duration
            && previous.is_none_or(|previous| previous.reported_duration_ms().is_none())
        {
            *self.measured_duration_ms.get_or_insert(0) += u128::from(duration);
        }
    }

    fn update_reported_duration(&mut self) {
        if let Some(duration) = self
            .completed
            .as_ref()
            .and_then(|completed| completed.result().reported_duration_ms())
        {
            self.reported_duration_ms = Some(duration);
        } else if let Some(duration) = self.measured_duration_ms {
            self.reported_duration_ms = u64::try_from(duration).ok();
        }
    }

    /// Replace derived totals from the single canonical accounting ledger.
    pub fn set_usage(&mut self, usage: Option<forge_provider_api::usage::TokenUsage>) {
        self.usage = usage;
    }

    /// Add a new tool item while this turn is running.
    pub(crate) fn admit_tool(&mut self, id: &str) -> Result<()> {
        ensure!(
            self.state == TurnState::Running,
            "completed turn rejects tool events"
        );
        self.install_tool_item(id);
        Ok(())
    }

    /// Install an item at its saved position, including on a finished turn.
    pub(crate) fn install_tool_item(&mut self, id: &str) {
        if self.tool_id.insert(id.to_owned()) {
            self.item.push(TurnItem::Tool { id: id.to_owned() });
        }
    }

    /// Remove the last message admission after its owning transaction failed.
    pub fn restore_message_admission(&mut self, item: &forge_provider_api::ItemId) {
        let message = self.message.pop().expect("staged message admission");
        let index = self.message.len();
        assert_eq!(message.provider_id(), item);
        assert!(matches!(self.item.pop(), Some(TurnItem::Message { id }) if id == message.id()));
        assert_eq!(self.message_by_id.remove(message.id()), Some(index));
        assert_eq!(self.message_by_provider.remove(item), Some(index));
        self.streaming_message.remove(&index);
        self.reasoning_summary.remove(&index);
    }

    /// Borrow the ordered content positions owned by this execution.
    pub fn items(&self) -> &[TurnItem] {
        &self.item
    }

    /// Borrow messages without exposing mutation of terminal history.
    pub fn messages(&self) -> &[Message] {
        &self.message
    }

    /// Resolve a native item within this turn's scope.
    pub fn provider_message(&self, item_id: &forge_provider_api::ItemId) -> Option<&Message> {
        self.message_by_provider
            .get(item_id)
            .map(|&index| &self.message[index])
    }

    /// Install the message retained under this turn for explicit saved inspection.
    pub fn restore_message(&mut self, message: Message) -> crate::error::Result<()> {
        crate::error::ensure!(
            !self.message_by_provider.contains_key(message.provider_id())
                && !self.message_by_id.contains_key(message.id())
                && !self.has_tool(message.provider_id().as_str()),
            "duplicate saved message identity"
        );
        self.install_message(message);
        Ok(())
    }

    fn append_text(&mut self, index: usize, text: &str) {
        let message = &mut self.message[index];
        if !text.is_empty() {
            message.append_sequence += 1;
        }
        if !message.has_visible_text && !text.trim().is_empty() {
            message.has_visible_text = true;
            if message.kind() == MessageKind::ReasoningSummary {
                self.reasoning_summary.insert(index);
            }
        }
        message.push_text(text);
    }

    fn install_message(&mut self, message: Message) {
        let index = self.message.len();
        self.message_by_provider
            .insert(message.provider_id().clone(), index);
        self.message_by_id.insert(message.id.clone(), index);
        if message.has_visible_text && message.kind() == MessageKind::ReasoningSummary {
            self.reasoning_summary.insert(index);
        }
        self.item.push(TurnItem::Message {
            id: message.id.clone(),
        });
        if message.state == MessageState::Streaming {
            self.streaming_message.insert(index);
        }
        self.message.push(message);
    }

    /// Resolve an admitted message by its local identity.
    pub fn message(&self, id: &str) -> Option<&Message> {
        self.message_by_id
            .get(id)
            .map(|&index| &self.message[index])
    }

    /// Restore an admitted message after its append transaction rolls back.
    pub fn restore_message_append(&mut self, id: &str, previous: MessageAppendUndo) -> bool {
        let position = self.message_by_id[id];
        let message = &mut self.message[position];
        let layout_changed = message.restore_append(previous);
        if layout_changed && message.kind() == MessageKind::ReasoningSummary {
            if message.has_visible_text {
                self.reasoning_summary.insert(position);
            } else {
                self.reasoning_summary.remove(&position);
            }
        }
        layout_changed
    }

    /// Restore a rejected addressed message transition and its turn membership.
    pub fn restore_message_lifecycle(&mut self, id: &str, previous: MessageLifecycleUndo) {
        let position = self.message_by_id[id];
        let message = &mut self.message[position];
        message.restore_lifecycle(previous);
        if message.state == MessageState::Streaming {
            self.streaming_message.insert(position);
        }
        if message.kind() == MessageKind::ReasoningSummary {
            if message.has_visible_text {
                self.reasoning_summary.insert(position);
            } else {
                self.reasoning_summary.remove(&position);
            }
        }
    }

    /// Check whether this turn admitted the native item as a tool.
    pub fn has_tool(&self, id: &str) -> bool {
        self.tool_id.contains(id)
    }

    /// Return the latest readable reasoning summary section for this execution.
    pub fn latest_reasoning_summary(&self) -> Option<&str> {
        self.reasoning_summary
            .last()
            .map(|&index| self.message[index].text())
    }

    fn index_items(&mut self) {
        self.message_by_provider.clear();
        self.message_by_id.clear();
        self.reasoning_summary.clear();
        self.streaming_message.clear();
        self.tool_id.clear();
        for (index, message) in self.message.iter_mut().enumerate() {
            self.message_by_provider
                .insert(message.provider_id.clone(), index);
            self.message_by_id.insert(message.id.clone(), index);
            message.has_visible_text = !message.text.trim().is_empty();
            if message.has_visible_text && message.kind() == MessageKind::ReasoningSummary {
                self.reasoning_summary.insert(index);
            }
            if message.state == MessageState::Streaming {
                self.streaming_message.insert(index);
            }
        }
        self.tool_id
            .extend(self.item.iter().filter_map(|item| match item {
                TurnItem::Message { .. } => None,
                TurnItem::Tool { id } => Some(id.clone()),
            }));
    }

    /// Apply typed message or reasoning activity to its original item atomically.
    pub fn record_item_message(
        &mut self,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
        pending_check_results: Vec<String>,
        received_at_ms: i64,
    ) -> Result<bool, forge_provider_api::ProviderError> {
        use forge_provider_api::{ItemEvent, MessageItemEvent};
        let protocol = Message::provider_protocol_error;
        let existing = self.message_by_provider.get(item_id).copied();
        if let ItemEvent::Started(start) = event {
            if let Some(index) = existing {
                self.message[index].replay_provider_start(start)?;
                return Ok(false);
            }
            if self.state != TurnState::Running || self.has_tool(item_id.as_str()) {
                return Err(protocol());
            }
            let message = Message::from_provider_start(
                &self.id,
                self.message.len() + 1,
                item_id,
                start,
                pending_check_results,
                received_at_ms,
            )?;
            self.install_message(message);
            return Ok(true);
        }
        let index = existing.ok_or_else(protocol)?;
        let message = &mut self.message[index];
        let had_visible_text = message.has_visible_text;
        if self.state != TurnState::Running {
            match event {
                ItemEvent::Completed(_) if message.state != MessageState::Streaming => {}
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(classification),
                } if message.classification() == *classification => {}
                _ => return Err(protocol()),
            }
        }
        if let ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } = event
        {
            if message.state != MessageState::Streaming {
                return Err(protocol());
            }
            if text.is_empty() {
                return Ok(false);
            }
            self.append_text(index, text);
            return Ok(true);
        }
        if !message.record_provider_lifecycle(event, pending_check_results)? {
            return Ok(false);
        }
        self.refresh_message_state(index, had_visible_text);
        Ok(true)
    }

    fn refresh_message_state(&mut self, index: usize, had_visible_text: bool) {
        let message = &self.message[index];
        if message.state != MessageState::Streaming {
            self.streaming_message.remove(&index);
        }
        if had_visible_text != message.has_visible_text
            && message.kind() == MessageKind::ReasoningSummary
        {
            if message.has_visible_text {
                self.reasoning_summary.insert(index);
            } else {
                self.reasoning_summary.remove(&index);
            }
        }
    }

    /// Get the local IDs of items a terminal turn observation may still reclassify.
    pub fn streaming_message_ids(&self) -> impl Iterator<Item = &str> {
        self.streaming_message
            .iter()
            .map(|&index| self.message[index].id())
    }

    /// Permanently settle execution while accepting an identical result replay.
    ///
    /// Settlement also fixes the role of prose that is still streaming without one. An adapter
    /// that learns a role late, as Claude Code and ACP do, assigns it when its own turn ends:
    /// the last pending prose is the response and earlier pending prose is commentary. A turn
    /// the host settles, such as one whose provider a stop killed, never receives that event,
    /// so the same rule applies here. Without it an interrupted reply kept no role, and the
    /// transcript, which hides only an interrupted response, kept showing it.
    pub fn finish(&mut self, outcome: TurnOutcome, now_ms: i64) -> Result<()> {
        self.validate_outcome(outcome)?;
        if self.state == TurnState::Running {
            self.settle(outcome, now_ms);
        }
        Ok(())
    }

    /// Restore committed terminal evidence and the provider's reported duration.
    pub fn restore_retained_finish(
        &mut self,
        outcome: TurnOutcome,
        completed_at_ms: i64,
        reported_duration_ms: Option<u64>,
        boundary: Option<forge_provider_api::CheckpointId>,
    ) -> Result<()> {
        self.finish(outcome, completed_at_ms)?;
        self.completed_at_ms = Some(completed_at_ms);
        self.reported_duration_ms = reported_duration_ms.or(self.reported_duration_ms);
        self.settled_reported_duration_ms = reported_duration_ms;
        self.retained_provider_boundary = boundary;
        Ok(())
    }

    fn validate_outcome(&self, outcome: TurnOutcome) -> Result<()> {
        if let TurnState::Finished { outcome: previous } = self.state {
            ensure!(previous == outcome, "completed turn outcome cannot change");
        }
        Ok(())
    }

    fn settle(&mut self, outcome: TurnOutcome, now_ms: i64) {
        let streaming = std::mem::take(&mut self.streaming_message);
        self.settle_streaming(outcome, now_ms, &streaming);
    }

    /// Settle a running turn provisionally for a checkpoint commit.
    pub fn stage_finish(&mut self, outcome: TurnOutcome, now_ms: i64) -> TurnFinishUndo {
        assert_eq!(self.state, TurnState::Running);
        let streaming = std::mem::take(&mut self.streaming_message);
        let unclassified = streaming
            .iter()
            .copied()
            .filter(|&index| {
                matches!(
                    self.message[index].content,
                    MessageContent::Agent {
                        classification: forge_provider_api::MessageClassification::Unclassified,
                        ..
                    }
                )
            })
            .collect();
        self.settle_streaming(outcome, now_ms, &streaming);
        TurnFinishUndo {
            streaming,
            unclassified,
        }
    }

    /// Reinstate the streaming items and elapsed-time boundary from before settlement.
    pub fn restore_finish(&mut self, undo: TurnFinishUndo) {
        self.state = TurnState::Running;
        self.completed_at_ms = None;
        self.settled_reported_duration_ms = None;
        for &index in &undo.streaming {
            self.message[index].state = MessageState::Streaming;
        }
        for index in undo.unclassified {
            if let MessageContent::Agent { classification, .. } =
                &mut self.message[index].content
            {
                *classification = MessageClassification::Unclassified;
            }
        }
        self.streaming_message = undo.streaming;
    }

    fn settle_streaming(&mut self, outcome: TurnOutcome, now_ms: i64, streaming: &BTreeSet<usize>) {
        let mut pending_role = AgentMessageRole::Response;
        for &index in streaming.iter().rev() {
            let message = &mut self.message[index];
            let role = settled_message_role(message, &mut pending_role);
            finish_streaming_message(message, role);
        }
        self.state = TurnState::Finished { outcome };
        self.completed_at_ms = Some(now_ms.max(self.started_at_ms));
        self.settled_reported_duration_ms = self.reported_duration_ms;
    }
}

fn settled_message_role(
    message: &Message,
    pending: &mut AgentMessageRole,
) -> Option<AgentMessageRole> {
    if matches!(
        message.content,
        MessageContent::Agent {
            classification: MessageClassification::Unclassified,
            ..
        }
    ) {
        Some(std::mem::replace(pending, AgentMessageRole::Commentary))
    } else {
        None
    }
}

fn finish_streaming_message(message: &mut Message, role: Option<AgentMessageRole>) {
    if let Some(role) = role
        && let MessageContent::Agent { classification, .. } = &mut message.content
    {
        *classification = MessageClassification::Known(role);
    }
    message.state = MessageState::Interrupted;
}

impl TryFrom<TurnWire> for Turn {
    type Error = TurnLoadError;

    /// Validate the final result and report identities after loading history.
    fn try_from(wire: TurnWire) -> Result<Self, Self::Error> {
        let TurnWire {
            id,
            provider,
            state,
            completed,
            resolved_model,
            access_label,
            started_at_ms,
            completed_at_ms,
            reported_duration_ms,
            errors,
            usage_reports,
            usage,
            message,
            item,
        } = wire;
        if !provider.scope.matches_turn(&provider.thread_id, &provider.turn_id) {
            return Err(TurnLoadError::TurnIdentity);
        }
        match state {
            TurnState::Running if completed.is_some() || completed_at_ms.is_some() => {
                return Err(TurnLoadError::FinalState);
            }
            TurnState::Finished { .. }
                if completed_at_ms.is_none_or(|at| at < started_at_ms)
                    || message
                        .iter()
                        .any(|entry| entry.state == MessageState::Streaming) =>
            {
                return Err(TurnLoadError::FinalState);
            }
            _ => {}
        }
        let mut local_ids = std::collections::HashSet::new();
        let mut native_ids = std::collections::HashSet::new();
        for entry in &message {
            if entry.id.trim().is_empty()
                || !local_ids.insert(entry.id.as_str())
                || !native_ids.insert(entry.provider_id.as_str())
            {
                return Err(TurnLoadError::Content);
            }
            let consistent = match (&entry.start.content, &entry.content) {
                (
                    MessageContent::User {
                        submission_id: before,
                    },
                    MessageContent::User {
                        submission_id: after,
                    },
                ) => before == after,
                (
                    MessageContent::Reasoning { kind: before },
                    MessageContent::Reasoning { kind: after },
                ) => before == after,
                (
                    MessageContent::Agent {
                        classification: before,
                        ..
                    },
                    MessageContent::Agent {
                        classification: after,
                        ..
                    },
                ) => {
                    *before == forge_provider_api::MessageClassification::Unclassified
                        || before == after
                }
                _ => false,
            };
            if !consistent {
                return Err(TurnLoadError::Content);
            }
        }
        let mut referenced = std::collections::HashSet::new();
        for entry in &item {
            match entry {
                TurnItem::Message { id } => {
                    if !local_ids.contains(id.as_str()) || !referenced.insert(id.as_str()) {
                        return Err(TurnLoadError::Content);
                    }
                }
                TurnItem::Tool { id } => {
                    if id.trim().is_empty() || !native_ids.insert(id.as_str()) {
                        return Err(TurnLoadError::Content);
                    }
                }
            }
        }
        if referenced.len() != message.len() {
            return Err(TurnLoadError::Content);
        }
        if usage_reports
            .iter()
            .any(|(id, report)| id != report.report_id())
        {
            return Err(TurnLoadError::Accounting);
        }
        if let Some(completed) = &completed {
            if state
                != (TurnState::Finished {
                    outcome: completed.result().outcome(),
                })
                || completed_at_ms != Some(completed.result().completed_at_ms())
                || completed
                    .result()
                    .reported_duration_ms()
                    .is_some_and(|duration| reported_duration_ms != Some(duration))
            {
                return Err(TurnLoadError::FinalState);
            }
            for report in completed.result().final_usage() {
                let mut retained = usage_reports
                    .get(report.report_id())
                    .cloned()
                    .ok_or(TurnLoadError::Accounting)?;
                if retained.merge(report)? {
                    return Err(TurnLoadError::Accounting);
                }
            }
        }
        let mut turn = Self {
            id,
            provider,
            state,
            completed,
            retained_provider_boundary: None,
            resolved_model,
            access_label,
            started_at_ms,
            completed_at_ms,
            reported_duration_ms,
            settled_reported_duration_ms: completed_at_ms.and(reported_duration_ms),
            model_activity: None,
            estimated_model_active_ms: 0,
            native_model_active_spans: None,
            measured_duration_ms: usage_reports
                .values()
                .filter_map(|report| report.reported_duration_ms().map(u128::from))
                .reduce(|left, right| left + right),
            errors,
            usage_reports,
            usage,
            message,
            item,
            message_by_provider: HashMap::new(),
            message_by_id: HashMap::new(),
            tool_id: HashSet::new(),
            reasoning_summary: BTreeSet::new(),
            streaming_message: BTreeSet::new(),
        };
        turn.index_items();
        turn.update_reported_duration();
        Ok(turn)
    }
}

/// Identify a tool item under its original normalized turn without concatenating IDs.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct ToolAddress {
    /// Preserve the original host-resolved turn identity.
    pub turn: forge_provider_api::TurnAddress,
    /// Preserve the normalized item identity.
    pub item_id: forge_provider_api::ItemId,
}
