use serde::{Deserialize, Serialize};

#[derive(Clone, Debug)]
/// Carries the timeline identity through a manually requested provider operation.
pub struct ProviderCompactionRequest<Request> {
    /// Timeline operation identity shared by RPC results and native notifications.
    pub id: String,
    /// Provider session configuration and thread identity.
    pub request: Request,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Distinguishes active compaction from provider-confirmed terminal outcomes.
pub enum CompactionState {
    /// The provider has begun replacing thread context.
    Running,
    /// The provider has completed context replacement.
    Completed,
    /// The provider rejected or failed context replacement.
    Failed,
    /// Provider execution ended without confirming context replacement.
    Unconfirmed,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, Eq, PartialEq)]
/// Describes the compaction evidence available through the provider protocol.
pub struct CompactionCapability {
    /// Publishes compaction start and completion notifications.
    pub lifecycle: bool,
    /// Compaction can continue after the assistant provider turn completes.
    pub background: bool,
    /// Returns the actual generated summary when the provider supplies one.
    pub summary: bool,
    /// Returns compaction token or message counts when available.
    pub metrics: bool,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(default)]
/// Retains reported token categories for the compaction model request.
pub struct CompactionUsage {
    /// Provider-reported billing measurements, when available.
    pub billing: Option<CompactionCost>,
    /// Submitted prompt tokens.
    pub input: Option<u64>,
    /// Generated tokens.
    pub output: Option<u64>,
    /// Prompt tokens served from cache.
    pub cached_input: Option<u64>,
    /// Prompt tokens written to cache.
    pub cache_write_tokens: Option<u64>,
    /// Provider-measured compaction request duration.
    pub duration_ms: Option<u64>,
    /// Model used for the compaction request.
    pub model: Option<String>,
}

/// Retains labeled, explicitly denominated provider billing observations.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct CompactionCost {
    pub measurements: Vec<ReportedMeasurement>,
}

/// Preserves a provider-reported measurement without converting currency or precision.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReportedMeasurement {
    pub label: String,
    pub value: String,
    pub unit: String,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(default)]
/// Retains reported context composition after compaction.
pub struct CompactionContext {
    /// Total retained tokens.
    pub current_tokens: Option<u64>,
    /// Model context capacity.
    pub token_limit: Option<u64>,
    /// Retained message count.
    pub messages_length: Option<u64>,
    /// Tokens belonging to thread messages.
    #[serde(rename = "conversation_tokens")]
    pub message_tokens: Option<u64>,
    /// Tokens belonging to system instructions.
    pub system_tokens: Option<u64>,
    /// Tokens belonging to tool definitions.
    pub tool_definitions_tokens: Option<u64>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(default)]
/// Retains provider results and observed context usage without inventing absent values.
pub struct CompactionResult {
    /// Context meter tokens captured when compaction starts.
    pub context_tokens_before: Option<u64>,
    /// First context meter tokens observed after confirmed completion.
    pub context_tokens_after: Option<u64>,
    /// Compaction model reported at operation start.
    pub model: Option<String>,
    /// Provider-reported context composition at operation start.
    pub before_context: Option<CompactionContext>,
    /// User focus text supplied to provider compaction when reported.
    pub custom_instructions: Option<String>,
    /// Generated context summary, distinct from the complete retained model context.
    pub summary_content: Option<String>,
    /// Normalized failure information; native diagnostics remain inside the adapter.
    pub error: Option<crate::ProviderOperationError>,
    /// Message tokens before context replacement.
    pub pre_compaction_tokens: Option<u64>,
    /// Message tokens after context replacement.
    pub post_compaction_tokens: Option<u64>,
    /// Tokens removed by context replacement.
    pub tokens_removed: Option<u64>,
    /// Messages present before context replacement.
    pub pre_compaction_messages_length: Option<u64>,
    /// Messages removed by context replacement.
    pub messages_removed: Option<u64>,
    /// Provider-reported input, output, and cached input for the compaction request.
    pub compaction_tokens_used: Option<CompactionUsage>,
    /// Provider-reported context composition after manual compaction.
    pub context_window: Option<CompactionContext>,
    /// Message tokens after automatic compaction.
    #[serde(rename = "conversation_tokens")]
    pub message_tokens: Option<u64>,
    /// System instruction tokens after automatic compaction.
    pub system_tokens: Option<u64>,
    /// Tool definition tokens after automatic compaction.
    pub tool_definitions_tokens: Option<u64>,
    /// The provider's own sanitized words when it declined or failed the request, such as
    /// "Nothing to compact.", shown instead of a normalized transport category.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider_explanation: Option<crate::SanitizedMessage>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Owns one compaction lifecycle at its original timeline position.
pub struct Compaction {
    /// Provider operation identity, shared by start and completion.
    pub id: String,
    /// Provider thread whose context changed.
    pub thread_id: String,
    /// Current provider-confirmed lifecycle state.
    pub state: CompactionState,
    /// Identifies an explicitly requested operation without guessing automatic triggers.
    pub manual: bool,
    /// First observed start, absent when only completion was received.
    pub started_at_ms: Option<i64>,
    /// First observed completion.
    pub completed_at_ms: Option<i64>,
    /// Optional provider evidence accompanying completion.
    pub result: CompactionResult,
}

impl Compaction {
    /// Record the first context usage reading after confirmed completion.
    pub fn observe_context_usage(&mut self, used: u64) -> bool {
        if self.result.context_tokens_before.is_none()
            || self.state != CompactionState::Completed
            || self.result.context_tokens_after.is_some()
        {
            return false;
        }
        self.result.context_tokens_after = Some(used);
        true
    }

    /// Merge lifecycle replays without moving the row or reopening terminal history.
    pub fn observe(&mut self, mut update: Self, now_ms: i64) {
        if self.id != update.id || self.thread_id != update.thread_id {
            return;
        }
        if !matches!(
            self.state,
            CompactionState::Running | CompactionState::Unconfirmed
        ) || (self.state == CompactionState::Unconfirmed
            && update.state == CompactionState::Running)
        {
            if self.state == update.state || update.state == CompactionState::Running {
                if update.state == CompactionState::Running {
                    update.result.context_tokens_before = self.result.context_tokens_before;
                    update.result.context_tokens_after = self.result.context_tokens_after;
                }
                self.result.retain_missing(update.result);
            }
            return;
        }
        update.started_at_ms = self.started_at_ms.or(update.started_at_ms);
        update.result.context_tokens_before = self
            .result
            .context_tokens_before
            .or(update.result.context_tokens_before);
        update.result.context_tokens_after = update
            .result
            .context_tokens_after
            .or(self.result.context_tokens_after);
        update.result.before_context = self
            .result
            .before_context
            .clone()
            .or(update.result.before_context);
        update.result.model = update.result.model.or_else(|| self.result.model.clone());
        update.manual |= self.manual;
        if update.state == CompactionState::Running {
            update.started_at_ms.get_or_insert(now_ms);
        } else {
            update.completed_at_ms.get_or_insert(now_ms);
        }
        *self = update;
    }

    /// Initialize timing from the first accepted notification.
    pub fn with_event_time(mut self, now_ms: i64) -> Self {
        if self.state == CompactionState::Running {
            self.started_at_ms.get_or_insert(now_ms);
        } else {
            self.completed_at_ms.get_or_insert(now_ms);
        }
        self
    }
}

/// Accept a later observation only if the provider omitted the original field.
fn fill_missing<T>(existing: &mut Option<T>, update: Option<T>) {
    if existing.is_none() {
        *existing = update;
    }
}

impl CompactionContext {
    /// Preserve confirmed evidence while filling fields supplied by later notifications.
    fn retain_missing(&mut self, update: Self) {
        let Self {
            current_tokens,
            token_limit,
            messages_length,
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
        } = update;
        fill_missing(&mut self.current_tokens, current_tokens);
        fill_missing(&mut self.token_limit, token_limit);
        fill_missing(&mut self.messages_length, messages_length);
        fill_missing(&mut self.message_tokens, message_tokens);
        fill_missing(&mut self.system_tokens, system_tokens);
        fill_missing(&mut self.tool_definitions_tokens, tool_definitions_tokens);
    }
}

impl CompactionUsage {
    /// Preserve confirmed evidence while filling fields supplied by later notifications.
    fn retain_missing(&mut self, update: Self) {
        let Self {
            billing,
            input,
            output,
            cached_input,
            cache_write_tokens,
            duration_ms,
            model,
        } = update;
        fill_missing(&mut self.billing, billing);
        fill_missing(&mut self.input, input);
        fill_missing(&mut self.output, output);
        fill_missing(&mut self.cached_input, cached_input);
        fill_missing(&mut self.cache_write_tokens, cache_write_tokens);
        fill_missing(&mut self.duration_ms, duration_ms);
        fill_missing(&mut self.model, model);
    }
}

impl CompactionResult {
    /// Preserve confirmed evidence while filling fields supplied by later notifications.
    pub fn retain_missing(&mut self, update: Self) {
        let Self {
            context_tokens_before,
            context_tokens_after,
            model,
            before_context,
            custom_instructions,
            summary_content,
            error,
            pre_compaction_tokens,
            post_compaction_tokens,
            tokens_removed,
            pre_compaction_messages_length,
            messages_removed,
            compaction_tokens_used,
            context_window,
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
            provider_explanation,
        } = update;
        fill_missing(&mut self.context_tokens_before, context_tokens_before);
        fill_missing(&mut self.context_tokens_after, context_tokens_after);
        fill_missing(&mut self.model, model);
        if let Some(value) = before_context {
            self.before_context
                .get_or_insert_default()
                .retain_missing(value);
        }
        fill_missing(&mut self.custom_instructions, custom_instructions);
        fill_missing(&mut self.summary_content, summary_content);
        if let Some(failure) = error {
            self.error.get_or_insert(failure).retain_missing(failure);
        }
        fill_missing(&mut self.pre_compaction_tokens, pre_compaction_tokens);
        fill_missing(&mut self.post_compaction_tokens, post_compaction_tokens);
        fill_missing(&mut self.tokens_removed, tokens_removed);
        fill_missing(
            &mut self.pre_compaction_messages_length,
            pre_compaction_messages_length,
        );
        fill_missing(&mut self.messages_removed, messages_removed);
        if let Some(value) = compaction_tokens_used {
            self.compaction_tokens_used
                .get_or_insert_default()
                .retain_missing(value);
        }
        if let Some(value) = context_window {
            self.context_window
                .get_or_insert_default()
                .retain_missing(value);
        }
        fill_missing(&mut self.message_tokens, message_tokens);
        fill_missing(&mut self.system_tokens, system_tokens);
        fill_missing(&mut self.tool_definitions_tokens, tool_definitions_tokens);
        fill_missing(&mut self.provider_explanation, provider_explanation);
    }
}
