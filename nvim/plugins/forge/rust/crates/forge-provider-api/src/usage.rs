use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
/// Stores inclusive provider token counts. Absent fields remain unavailable.
pub struct TokenUsage {
    /// All submitted input tokens, including cache hits.
    pub input: Option<u64>,
    /// Input tokens served from the prompt cache.
    pub cached_input: Option<u64>,
    /// Generated tokens attributed to internal reasoning.
    pub reasoning: Option<u64>,
    /// All generated tokens, including reasoning and tool arguments.
    pub output: Option<u64>,
}

impl TokenUsage {
    /// Sum matching reported fields without treating unavailable counts as zero.
    pub fn accumulate(&mut self, incoming: &Self) {
        self.input = self
            .input
            .zip(incoming.input)
            .and_then(|(current, added)| current.checked_add(added));
        self.cached_input = self
            .cached_input
            .zip(incoming.cached_input)
            .and_then(|(current, added)| current.checked_add(added));
        self.reasoning = self
            .reasoning
            .zip(incoming.reasoning)
            .and_then(|(current, added)| current.checked_add(added));
        self.output = self
            .output
            .zip(incoming.output)
            .and_then(|(current, added)| current.checked_add(added));
    }

    /// Return a cumulative increment only when every supplied counter remains monotonic.
    pub fn difference(&self, previous: &Self) -> Option<Self> {
        fn difference(current: Option<u64>, previous: Option<u64>) -> Option<Option<u64>> {
            match (current, previous) {
                (Some(current), Some(previous)) => current.checked_sub(previous).map(Some),
                (None, None) => Some(None),
                _ => None,
            }
        }
        Some(Self {
            input: difference(self.input, previous.input)?,
            cached_input: difference(self.cached_input, previous.cached_input)?,
            reasoning: difference(self.reasoning, previous.reasoning)?,
            output: difference(self.output, previous.output)?,
        })
    }

    /// Return generated output excluding reasoning, without inventing missing breakdowns.
    pub fn non_reasoning_output(&self) -> Option<u64> {
        self.output
            .zip(self.reasoning)
            .and_then(|(output, reasoning)| output.checked_sub(reasoning))
    }

    /// Return the weighted cache-hit percentage when input accounting is complete and valid.
    pub fn cached_percent(&self) -> Option<u64> {
        let (input, cached) = self.input.zip(self.cached_input)?;
        (input > 0 && cached <= input)
            .then(|| ((cached as f64 / input as f64) * 100.0).round() as u64)
    }
}

/// Account quota exposed through an exact, open provider thread.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct ProviderUsage {
    /// Display name of the reported subscription tier or authentication mode.
    pub plan: Option<String>,
    /// Amounts reported for the active native thread.
    pub session_usage: Vec<SessionUsageAmount>,
    /// Origin of the values in this reading.
    pub source: UsageSource,
    /// Time of the newest known quota observation in Unix seconds.
    #[serde(rename = "observed_at")]
    pub reported_at: Option<i64>,
    /// Provider quota groups and their windows in display order.
    pub groups: Vec<UsageGroup>,
    /// Available earned reset credits when the provider exposes them.
    pub earned_resets: Option<EarnedResets>,
}

/// Billing readings from one provider thread, not from the account quota.
#[derive(Clone, Debug, Default, Serialize)]
pub struct NativeUsageBreakdown {
    /// Session-wide reported AI credits.
    pub credits: CreditSubtotal,
    /// Per-model reported AI credits, keyed by provider model ID.
    pub models: std::collections::BTreeMap<String, CreditSubtotal>,
    /// Prompt cache writes reported by the provider.
    pub cache_writes: Option<u64>,
    /// Credits attributed to input and output by itemized billing receipts.
    pub token_credits: Option<[f64; 2]>,
}

/// Reported AI credits and their coverage.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct CreditSubtotal {
    /// Reported numeric subtotal in AI credits.
    pub amount: Option<f64>,
    /// Whether the amount covers the entire group.
    pub complete: bool,
}

/// Identify the provider denomination of a session usage amount.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SessionUsageUnit {
    /// Codex credits.
    Credits,
    /// GitHub Copilot AI credits.
    AiCredits,
    /// US dollars.
    Usd,
    /// GitHub Copilot legacy premium-request equivalents.
    PremiumRequests,
}

/// One provider-reported amount scoped to the active native thread.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionUsageAmount {
    /// Decimal amount encoded in its original unit.
    pub amount: String,
    /// Provider denomination.
    pub unit: SessionUsageUnit,
    /// Whether the provider describes the amount as an estimate.
    pub estimated: bool,
    /// Time of the read or emitted observation in Unix seconds.
    #[serde(rename = "observed_at")]
    pub reported_at: Option<i64>,
}

/// Distinguish provider reads from session observations and cache fallbacks.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum UsageSource {
    /// Report values fetched by the current quota query.
    Queried,
    /// Report the latest quota event seen by the active thread.
    #[default]
    #[serde(rename = "observed")]
    Reported,
    /// Report runtime-cached data whose observation time may be unknown.
    Cached,
}

/// Account or model group sharing provider quota.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct UsageGroup {
    /// Optional provider label displayed for the shared quota group.
    pub label: Option<String>,
    /// Whether this group is confirmed to apply to the selected model.
    pub active: bool,
    /// Quota or spend windows that apply to this group.
    pub windows: Vec<UsageWindow>,
}

/// An observed quota bucket, including partially reported or unlimited buckets.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct UsageWindow {
    /// Stable native bucket identifier within the group.
    pub id: String,
    /// Human-readable window or allowance label.
    pub label: String,
    /// Window duration in minutes when known.
    pub duration_minutes: Option<u64>,
    /// Validated fraction of included quota remaining.
    pub remaining_fraction: Option<f64>,
    /// Absolute balance where the provider reports compatible units.
    pub balance: Option<UsageBalance>,
    /// Provider-confirmed admission status for the bucket.
    pub status: Option<UsageStatus>,
    /// Next valid quota reset in Unix seconds.
    pub resets_at: Option<i64>,
    /// Whether the provider explicitly marks the reset as estimated.
    pub reset_estimated: bool,
    /// Observation time of this bucket in Unix seconds when known.
    #[serde(rename = "observed_at")]
    pub reported_at: Option<i64>,
    /// Overage state and amount where applicable.
    pub additional_usage: Option<AdditionalUsage>,
}

/// Exact decimal amounts and their provider-reported unit.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct UsageBalance {
    /// Retain the supplied remaining quantity when known.
    pub remaining: Option<String>,
    /// Retain the supplied entitlement when known.
    pub allowance: Option<String>,
    /// Retain the supplied consumed quantity when known.
    pub used: Option<String>,
    /// Display unit, for example AI credits, requests, or USD.
    pub unit: String,
}

/// Explain provider-confirmed quota availability.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum UsageStatus {
    /// The provider reports that requests can use this allowance.
    Available,
    /// The provider issued a warning for this allowance.
    NearLimit,
    /// The provider reports the allowance reached its limit.
    Exhausted,
    /// The provider disabled this allowance.
    Disabled,
    /// The provider reports an unlimited entitlement.
    Unlimited,
}

/// Report the provider's policy and usage after included quota runs out.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AdditionalUsage {
    /// Whether the provider permits additional usage.
    pub allowed: Option<bool>,
    /// Whether the provider reports that additional usage is active.
    pub in_use: Option<bool>,
    /// The provider's reported additional amount used or budget.
    pub balance: Option<UsageBalance>,
    /// The additional-usage window's reported reset in Unix seconds.
    pub resets_at: Option<i64>,
}

/// Available reset credits with optional detail supplied by the provider.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct EarnedResets {
    /// Authoritative count of available reset credits.
    pub available_count: u64,
    /// Optional expiry for each supplied credit detail, in Unix seconds.
    pub expiries: Option<Vec<Option<i64>>>,
}
