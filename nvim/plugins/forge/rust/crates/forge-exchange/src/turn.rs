mod message;
#[cfg(any(test, feature = "test-fixtures"))]
pub mod test_support;
mod tool;

pub use forge_output::ToolOutputText;
pub use forge_provider_api::turn::TurnOutcome;
pub use tool::ToolCall;
pub use tool::ToolExecution;
pub use tool::ToolInstant;
pub use tool::ToolKind;
pub use tool::ToolLifecycle;
pub use tool::ToolState;
pub(crate) use tool::ToolStore;
pub(crate) use tool::ToolStoreLoadError;
pub(crate) use tool::ToolTurnFinish;
pub use tool::native_outcome_line;

pub use message::Message;
pub(crate) use message::MessageContent;
pub use message::MessageDisplay;
pub use message::MessageKind;
pub use message::MessageState;
pub use message::SavedMessage;
pub use message::TurnItem;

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
    pub(crate) turn_id: String,
    pub previous_state: TurnState,
    pub completed: forge_provider_api::CompletedTurn,
    pub(crate) reported_duration_ms: Option<u64>,
    reports: Vec<forge_provider_api::TurnUsageReport>,
    streaming: Vec<StreamingMessageFinish>,
}

struct UsageReportUpdate {
    previous: Option<forge_provider_api::TurnUsageReport>,
    merged: Option<forge_provider_api::TurnUsageReport>,
}

#[derive(Debug)]
struct StreamingMessageFinish {
    id: String,
    settled_role: Option<AgentMessageRole>,
    completes_message: bool,
    layout_changed: bool,
}

impl StreamingMessageFinish {
    /// Apply the prepared role and interrupted state to the original message metadata.
    fn apply_to(&self, message: &mut Message) {
        finish_streaming_message(message, self.settled_role);
        if self.completes_message {
            message.state = MessageState::Completed;
        }
    }
}

impl TurnUpdate {
    pub fn streaming_message_ids(&self) -> impl Iterator<Item = &str> {
        self.streaming
            .iter()
            .rev()
            .map(|message| message.id.as_str())
    }

    pub fn changed_usage_reports(&self) -> &[forge_provider_api::TurnUsageReport] {
        &self.reports
    }

    pub fn changes_message_layout(&self) -> bool {
        self.streaming.iter().any(|message| message.layout_changed)
    }
}

#[derive(Clone, Debug)]
/// Owns the identity and lifecycle of one provider turn within an exchange.
pub struct Turn {
    id: String,
    provider: TurnAddress,
    state: TurnState,
    completed: Option<forge_provider_api::CompletedTurn>,
    retained_provider_boundary: Option<forge_provider_api::CheckpointId>,
    resolved_model: Option<forge_provider_api::ResolvedModel>,
    access_label: Option<String>,
    started_at_ms: i64,
    completed_at_ms: Option<i64>,
    reported_duration_ms: Option<u64>,
    /// Sum of the durations in the usage reports, used when the provider reports none for the turn.
    measured_duration_ms: Option<u128>,
    pub model_activity: Option<crate::metrics::timing::ModelActivity>,
    /// Settled duration retained without the in-memory monotonic spans.
    pub estimated_model_active_ms: u64,
    /// Model-active intervals from native wait boundaries on the live turn clock.
    pub native_model_active_spans: Option<Vec<(std::time::Instant, std::time::Instant)>>,
    errors: Vec<forge_provider_api::ProviderOperationError>,
    usage_reports: std::collections::BTreeMap<
        forge_provider_api::identity::UsageReportId,
        forge_provider_api::TurnUsageReport,
    >,
    usage: Option<forge_provider_api::usage::TokenUsage>,
    message: Vec<Message>,
    item: Vec<TurnItem>,
    message_by_provider: HashMap<forge_provider_api::ItemId, usize>,
    message_by_id: HashMap<String, usize>,
    tool_id: HashSet<String>,
    reasoning_summary: BTreeSet<usize>,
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
        for &position in self.streaming_message.iter().rev() {
            let message = &self.message[position];
            ensure!(
                self.state == TurnState::Running && message.state() == MessageState::Streaming,
                "native result has conflicting streaming message evidence"
            );
            let settled_role = settled_message_role(message, &mut pending_role);
            finishes.push(StreamingMessageFinish {
                id: message.id().to_owned(),
                completes_message: matches!(
                    result.outcome(),
                    forge_provider_api::turn::TurnOutcome::Completed { .. }
                ) && message.kind() != MessageKind::User,
                settled_role,
                layout_changed: message.has_visible_text
                    && (settled_role.is_some()
                        || message.role() == Some(AgentMessageRole::Response)),
            });
        }
        Ok(Some(TurnUpdate {
            address: self.provider.clone(),
            turn_id: self.id.clone(),
            previous_state: self.state,
            completed: completed.clone(),
            reported_duration_ms,
            reports: reports
                .into_values()
                .filter_map(|edit| edit.merged)
                .collect(),
            streaming: finishes,
        }))
    }

    /// Install the validated update after accepting its accounting.
    pub fn apply_finish(&mut self, update: &TurnUpdate) {
        if self.state == TurnState::Running {
            for edit in &update.streaming {
                let position = self.message_by_id[&edit.id];
                edit.apply_to(&mut self.message[position]);
            }
            self.streaming_message.clear();
        }
        let result = update.completed.result();
        if self.state == TurnState::Running {
            self.state = TurnState::Finished {
                outcome: result.outcome(),
            };
        }
        for report in update.changed_usage_reports() {
            self.retain_usage_report(report.clone());
        }
        self.completed_at_ms = Some(result.completed_at_ms());
        self.completed = Some(update.completed.clone());
        self.reported_duration_ms = update.reported_duration_ms;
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
    pub fn requires_user_input(&self) -> bool {
        match self.state {
            TurnState::Finished {
                outcome: outcome @ TurnOutcome::Completed { .. },
            } => !outcome.allows_follow_up(),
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
    pub(crate) fn restore_message(&mut self, message: Message) -> crate::error::Result<()> {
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

    /// Check whether this turn admitted the native item as a tool.
    pub(crate) fn has_tool(&self, id: &str) -> bool {
        self.tool_id.contains(id)
    }

    /// Return the latest readable reasoning summary section for this execution.
    pub fn latest_reasoning_summary(&self) -> Option<&str> {
        self.reasoning_summary
            .last()
            .map(|&index| self.message[index].text())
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
        let mut pending_role = AgentMessageRole::Response;
        for index in streaming.into_iter().rev() {
            let message = &mut self.message[index];
            let role = settled_message_role(message, &mut pending_role);
            finish_streaming_message(message, role);
        }
        self.state = TurnState::Finished { outcome };
        self.completed_at_ms = Some(now_ms.max(self.started_at_ms));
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

/// Identify a tool item under its original normalized turn without concatenating IDs.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct ToolAddress {
    /// Preserve the original host-resolved turn identity.
    pub turn: forge_provider_api::TurnAddress,
    /// Preserve the normalized item identity.
    pub item_id: forge_provider_api::ItemId,
}
