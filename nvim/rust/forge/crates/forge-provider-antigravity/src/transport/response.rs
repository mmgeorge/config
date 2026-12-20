use serde::Deserialize;
use serde_json::Value;

#[derive(Deserialize)]
struct Report {
    usage: Option<Counts>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Counts {
    #[serde(deserialize_with = "count")]
    input_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cached_read_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    output_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    thought_tokens: Option<u64>,
}

/// Ignore a malformed individual count without losing other measurements.
fn count<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<u64>, D::Error> {
    Ok(u64::deserialize(input).ok())
}

/// Classify a schema-valid ACP prompt terminal response.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum PromptOutcome {
    /// The agent reported a non-cancelled terminal reason.
    Completed(forge_provider_api::turn::TurnCompletionReason),
    /// The agent acknowledged native cancellation.
    Cancelled,
}

/// Token counts Antigravity reports on the reply that ends a turn.
///
/// A steer hands the turn from the request it interrupts to the steer's own request, so the
/// reply that closes the whole turn carries the counts for all of it. The reply that hands the
/// turn over reports none.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct NativePromptUsage {
    input: Option<u64>,
    cached_input: Option<u64>,
    output: Option<u64>,
    reasoning: Option<u64>,
}

impl NativePromptUsage {
    /// Read the reply's `usage` object, or nothing when it reports no count.
    fn parse(usage: Counts) -> Option<Self> {
        // Antigravity 1.5 reports uncached input, but already includes thoughts in output.
        // Keep an unreported or unrepresentable total unknown.
        let cached_input = usage.cached_read_tokens;
        let input = usage
            .input_tokens
            .and_then(|fresh| fresh.checked_add(cached_input.unwrap_or_default()));
        let reasoning = usage.thought_tokens.filter(|thought| {
            usage.output_tokens.is_none_or(|output| *thought <= output)
        });
        if reasoning != usage.thought_tokens {
            tracing::warn!("Antigravity reported more thought tokens than output tokens");
        }
        let parsed = Self {
            input,
            cached_input,
            output: usage.output_tokens,
            reasoning,
        };
        (parsed != Self::default()).then_some(parsed)
    }

    /// Convert to the normalized counts, keeping unreported counts unavailable.
    pub(crate) fn tokens(self) -> forge_provider_api::usage::TokenUsage {
        forge_provider_api::usage::TokenUsage {
            input: self.input,
            cached_input: self.cached_input,
            reasoning: self.reasoning,
            output: self.output,
        }
    }
}

/// Retain a parsed native terminal fact before host receipt persistence or collection waits.
#[derive(Clone, Copy, Debug)]
pub(crate) struct NativePromptEnd {
    outcome: PromptOutcome,
    completed_at_ms: i64,
    observed_order: u64,
    usage: Option<NativePromptUsage>,
}

impl NativePromptEnd {
    /// Decode exactly one native stop reason and its token counts at the response boundary.
    pub(crate) fn parse(
        value: &Value,
        completed_at_ms: i64,
        observed_order: u64,
    ) -> Result<Self, serde_json::Error> {
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Terminal {
            stop_reason: agent_client_protocol::v1::schema::StopReason,
        }
        Ok(Self {
            outcome: prompt_outcome(Terminal::deserialize(value)?.stop_reason)?,
            completed_at_ms,
            observed_order,
            usage: Report::deserialize(value)
                .ok()
                .and_then(|report| report.usage)
                .and_then(NativePromptUsage::parse),
        })
    }

    /// Get the token counts this reply reported, if any.
    pub(crate) fn usage(self) -> Option<NativePromptUsage> {
        self.usage
    }

    /// Select the later observed response on the same connection.
    pub(crate) fn latest(self, other: Self) -> Self {
        if other.observed_order > self.observed_order {
            other
        } else {
            self
        }
    }
    /// Get the once-parsed native terminal outcome.
    pub(crate) fn outcome(self) -> PromptOutcome {
        self.outcome
    }
    /// Get native response time independently of later receipt persistence and collection.
    pub(crate) fn completed_at_ms(self) -> i64 {
        self.completed_at_ms
    }
}

/// Decode known ACP stop reasons without treating missing or unknown values as success.
fn prompt_outcome(
    reason: agent_client_protocol::v1::schema::StopReason,
) -> Result<PromptOutcome, serde_json::Error> {
    use agent_client_protocol::v1::schema::StopReason;
    use serde::de::Error as _;

    match reason {
        StopReason::Cancelled => Ok(PromptOutcome::Cancelled),
        StopReason::EndTurn => Ok(PromptOutcome::Completed(
            forge_provider_api::turn::TurnCompletionReason::Normal,
        )),
        StopReason::MaxTokens => Ok(PromptOutcome::Completed(
            forge_provider_api::turn::TurnCompletionReason::TokenLimit,
        )),
        StopReason::MaxTurnRequests => Ok(PromptOutcome::Completed(
            forge_provider_api::turn::TurnCompletionReason::RequestLimit,
        )),
        StopReason::Refusal => Ok(PromptOutcome::Completed(
            forge_provider_api::turn::TurnCompletionReason::Refusal,
        )),
        _ => Err(serde_json::Error::custom(
            "unsupported ACP prompt stop reason",
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Include cached reads once even when they exceed fresh input, and omit usage on handoff.
    #[test]
    fn prompt_reply_usage_maps_antigravity_counts() {
        let reply = Counts {
            input_tokens: Some(110731),
            cached_read_tokens: Some(265687),
            output_tokens: Some(4494),
            thought_tokens: Some(2587),
        };
        assert_eq!(
            NativePromptUsage::parse(reply).map(NativePromptUsage::tokens),
            Some(forge_provider_api::usage::TokenUsage {
                input: Some(376418),
                cached_input: Some(265687),
                reasoning: Some(2587),
                output: Some(4494),
            })
        );
        let partial = Counts {
            output_tokens: Some(7),
            ..Counts::default()
        };
        assert_eq!(
            NativePromptUsage::parse(partial).map(NativePromptUsage::tokens),
            Some(forge_provider_api::usage::TokenUsage {
                output: Some(7),
                ..Default::default()
            })
        );
        assert!(NativePromptUsage::parse(Counts::default()).is_none());
    }
}
