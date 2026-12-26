use serde::{Deserialize, Serialize};
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, rename_all = "camelCase")]
/// Retains reported token categories for the compaction model request.
pub(crate) struct NativeCompactionUsage {
    /// Provider billing totals and token categories when included in the native event.
    #[serde(alias = "copilotUsage")]
    pub(crate) billing: Option<NativeCompactionCost>,
    /// Submitted prompt tokens.
    #[serde(alias = "inputTokens")]
    pub(crate) input: Option<u64>,
    /// Generated tokens.
    #[serde(alias = "outputTokens")]
    pub(crate) output: Option<u64>,
    /// Prompt tokens served from cache.
    #[serde(alias = "cacheReadTokens")]
    pub(crate) cached_input: Option<u64>,
    /// Prompt tokens written to cache.
    pub(crate) cache_write_tokens: Option<u64>,
    /// Provider-measured compaction request duration.
    #[serde(alias = "duration")]
    pub(crate) duration_ms: Option<u64>,
    /// Model used for the compaction request.
    pub(crate) model: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, rename_all = "camelCase")]
/// Retains provider billing evidence in its reported AI-unit denomination.
pub(crate) struct NativeCompactionCost {
    /// Provider-reported request cost in nano-AI units.
    pub(crate) total_nano_aiu: Option<f64>,
    /// Provider billing categories, absent when no itemized cost was reported.
    pub(crate) token_details: Option<Vec<NativeCompactionTokenCost>>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, rename_all = "camelCase")]
/// Retains one billing category without deriving monetary prices.
pub(crate) struct NativeCompactionTokenCost {
    /// Number of tokens in one billing batch.
    pub(crate) batch_size: Option<u64>,
    /// Reported cost of one batch.
    pub(crate) cost_per_batch: Option<u64>,
    /// Token count charged to the category.
    pub(crate) token_count: Option<u64>,
    /// Provider billing category name.
    pub(crate) token_type: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, rename_all = "camelCase")]
/// Retains reported context composition after compaction.
pub(crate) struct NativeCompactionContext {
    /// Total retained tokens.
    pub(crate) current_tokens: Option<u64>,
    /// Model context capacity.
    pub(crate) token_limit: Option<u64>,
    /// Retained message count.
    pub(crate) messages_length: Option<u64>,
    /// Tokens belonging to thread messages.
    #[serde(rename = "conversationTokens")]
    pub(crate) message_tokens: Option<u64>,
    /// Tokens belonging to system instructions.
    pub(crate) system_tokens: Option<u64>,
    /// Tokens belonging to tool definitions.
    pub(crate) tool_definitions_tokens: Option<u64>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, rename_all = "camelCase")]
/// Retains provider results and observed context usage without inventing absent values.
pub(crate) struct NativeCompactionResult {
    /// Context meter tokens captured when compaction starts.
    pub(crate) context_tokens_before: Option<u64>,
    /// First context meter tokens observed after confirmed completion.
    pub(crate) context_tokens_after: Option<u64>,
    /// Compaction model reported at operation start.
    pub(crate) model: Option<String>,
    /// Provider-reported context composition at operation start.
    pub(crate) before_context: Option<NativeCompactionContext>,
    /// User focus text supplied to provider compaction when reported.
    pub(crate) custom_instructions: Option<String>,
    /// Provider request correlation identity.
    pub(crate) request_id: Option<String>,
    /// Provider service correlation identity.
    pub(crate) service_request_id: Option<String>,
    /// Provider HTTP status accompanying a failed compaction request.
    pub(crate) status_code: Option<u16>,
    /// Generated context summary, distinct from the complete retained model context.
    pub(crate) summary_content: Option<String>,
    /// Failure details supplied by the provider.
    pub(crate) error: Option<String>,
    /// Message tokens before context replacement.
    pub(crate) pre_compaction_tokens: Option<u64>,
    /// Message tokens after context replacement.
    pub(crate) post_compaction_tokens: Option<u64>,
    /// Tokens removed by context replacement.
    pub(crate) tokens_removed: Option<u64>,
    /// Messages present before context replacement.
    pub(crate) pre_compaction_messages_length: Option<u64>,
    /// Messages removed by context replacement.
    pub(crate) messages_removed: Option<u64>,
    /// Provider checkpoint ordinal created by compaction.
    pub(crate) checkpoint_number: Option<u64>,
    /// Provider checkpoint location, retained as metadata rather than an editor target.
    pub(crate) checkpoint_path: Option<String>,
    /// Provider-reported input, output, and cached input for the compaction request.
    pub(crate) compaction_tokens_used: Option<NativeCompactionUsage>,
    /// Provider-reported context composition after manual compaction.
    pub(crate) context_window: Option<NativeCompactionContext>,
    /// Message tokens after automatic compaction.
    #[serde(rename = "conversationTokens")]
    pub(crate) message_tokens: Option<u64>,
    /// System instruction tokens after automatic compaction.
    pub(crate) system_tokens: Option<u64>,
    /// Tool definition tokens after automatic compaction.
    pub(crate) tool_definitions_tokens: Option<u64>,
}

impl From<NativeCompactionUsage> for forge_provider_api::compaction::CompactionUsage {
    fn from(native: NativeCompactionUsage) -> Self {
        let NativeCompactionUsage {
            billing,
            input,
            output,
            cached_input,
            cache_write_tokens,
            duration_ms,
            model,
        } = native;
        Self {
            billing: billing.map(Into::into),
            input,
            output,
            cached_input,
            cache_write_tokens,
            duration_ms,
            model,
        }
    }
}

impl From<NativeCompactionContext> for forge_provider_api::compaction::CompactionContext {
    fn from(native: NativeCompactionContext) -> Self {
        let NativeCompactionContext {
            current_tokens,
            token_limit,
            messages_length,
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
        } = native;
        Self {
            current_tokens,
            token_limit,
            messages_length,
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
        }
    }
}

impl From<NativeCompactionResult> for forge_provider_api::compaction::CompactionResult {
    fn from(native: NativeCompactionResult) -> Self {
        let NativeCompactionResult {
            context_tokens_before,
            context_tokens_after,
            model,
            before_context,
            custom_instructions,
            request_id: _,
            service_request_id: _,
            status_code,
            summary_content,
            error,
            pre_compaction_tokens,
            post_compaction_tokens,
            tokens_removed,
            pre_compaction_messages_length,
            messages_removed,
            checkpoint_number: _,
            checkpoint_path: _,
            compaction_tokens_used,
            context_window,
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
        } = native;
        let normalized_error = (error.is_some() || status_code.is_some_and(|status| status >= 400))
            .then(|| {
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    match status_code {
                        Some(401) => forge_provider_api::ProviderErrorKind::Authentication,
                        Some(403) => forge_provider_api::ProviderErrorKind::Authorization,
                        Some(408 | 504) => forge_provider_api::ProviderErrorKind::Timeout,
                        Some(429) => forge_provider_api::ProviderErrorKind::RateLimited,
                        Some(400 | 422) => forge_provider_api::ProviderErrorKind::Rejected,
                        Some(500 | 502 | 503) => forge_provider_api::ProviderErrorKind::Transport,
                        _ => forge_provider_api::ProviderErrorKind::Unknown,
                    },
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::ReadingResult,
                    forge_provider_api::FailureDisposition::Uncertain,
                )
            });
        Self {
            context_tokens_before,
            context_tokens_after,
            model,
            before_context: before_context.map(Into::into),
            custom_instructions,
            summary_content,
            error: normalized_error,
            pre_compaction_tokens,
            post_compaction_tokens,
            tokens_removed,
            pre_compaction_messages_length,
            messages_removed,
            compaction_tokens_used: compaction_tokens_used.map(Into::into),
            context_window: context_window.map(Into::into),
            message_tokens,
            system_tokens,
            tool_definitions_tokens,
            provider_explanation: None,
        }
    }
}

impl From<NativeCompactionCost> for forge_provider_api::compaction::CompactionCost {
    fn from(native: NativeCompactionCost) -> Self {
        let NativeCompactionCost {
            total_nano_aiu,
            token_details,
        } = native;
        use forge_provider_api::compaction::ReportedMeasurement;
        let mut measurements = Vec::new();
        if let Some(value) = total_nano_aiu {
            measurements.push(ReportedMeasurement {
                label: "Provider cost".into(),
                value: value.to_string(),
                unit: "nano-AI units".into(),
            });
        }
        for category in token_details.unwrap_or_default() {
            let name = category.token_type.as_deref().unwrap_or("unspecified");
            for (label, value, unit) in [
                (
                    format!("Billed {name} tokens"),
                    category.token_count,
                    "tokens",
                ),
                (
                    format!("Billing {name} batch size"),
                    category.batch_size,
                    "tokens",
                ),
                (
                    format!("Billing {name} cost per batch"),
                    category.cost_per_batch,
                    "nano-AI units",
                ),
            ] {
                if let Some(value) = value {
                    measurements.push(ReportedMeasurement {
                        label,
                        value: value.to_string(),
                        unit: unit.into(),
                    });
                }
            }
        }
        Self { measurements }
    }
}
