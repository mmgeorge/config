use serde::Deserialize;
use serde_json::Value;

#[derive(Deserialize)]
struct Report {
    usage: Option<Counts>,
}

#[derive(Default, Deserialize, serde::Serialize)]
#[serde(default, rename_all = "camelCase")]
struct Counts {
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "count")]
    input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "count")]
    cached_read_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "count")]
    output_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "count")]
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
pub(super) struct NativePromptUsage {
    input: Option<u64>,
    cached_input: Option<u64>,
    output: Option<u64>,
    reasoning: Option<u64>,
}

impl NativePromptUsage {
    /// Read the reply's `usage` object, or nothing when it reports no count.
    fn parse(value: &Value) -> Option<Self> {
        let usage = Report::deserialize(value).ok()?.usage?;
        // Antigravity 1.5 reports uncached input, but already includes thoughts in output.
        // Keep an unreported or unrepresentable total unknown.
        let cached_input = usage.cached_read_tokens;
        let input = usage
            .input_tokens
            .and_then(|fresh| fresh.checked_add(cached_input.unwrap_or_default()));
        let parsed = Self {
            input,
            cached_input,
            output: usage.output_tokens,
            reasoning: usage.thought_tokens,
        };
        (parsed != Self::default()).then_some(parsed)
    }

    /// Convert to the normalized counts, keeping unreported counts unavailable.
    pub(super) fn tokens(self) -> forge_provider_api::usage::TokenUsage {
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
pub(super) struct NativePromptEnd {
    outcome: PromptOutcome,
    completed_at_ms: i64,
    observed_order: u64,
    usage: Option<NativePromptUsage>,
}

impl NativePromptEnd {
    /// Decode exactly one native stop reason and its token counts at the response boundary.
    pub(super) fn parse(
        value: &Value,
        completed_at_ms: i64,
        observed_order: u64,
    ) -> Result<Self, serde_json::Error> {
        Ok(Self {
            outcome: prompt_outcome(value)?,
            completed_at_ms,
            observed_order,
            usage: NativePromptUsage::parse(value),
        })
    }

    /// Get the token counts this reply reported, if any.
    pub(super) fn usage(self) -> Option<NativePromptUsage> {
        self.usage
    }

    /// Select the later observed response on the same connection.
    pub(super) fn latest(self, other: Self) -> Self {
        if other.observed_order > self.observed_order {
            other
        } else {
            self
        }
    }
    /// Get the once-parsed native terminal outcome.
    pub(super) fn outcome(self) -> PromptOutcome {
        self.outcome
    }
    /// Get native response time independently of later receipt persistence and collection.
    pub(super) fn completed_at_ms(self) -> i64 {
        self.completed_at_ms
    }
}

/// Decode known ACP stop reasons without treating missing or unknown values as success.
pub(crate) fn prompt_outcome(value: &Value) -> Result<PromptOutcome, serde_json::Error> {
    use agent_client_protocol::schema::v1::StopReason;
    use serde::de::Error as _;

    let response = agent_client_protocol::schema::v1::PromptResponse::deserialize(value)?;
    match response.stop_reason {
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
    fn completed(usage: Option<Counts>) -> Value {
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Completion {
            stop_reason: agent_client_protocol::schema::v1::StopReason,
            #[serde(skip_serializing_if = "Option::is_none")]
            usage: Option<Counts>,
        }
        serde_json::to_value(Completion {
            stop_reason: agent_client_protocol::schema::v1::StopReason::EndTurn,
            usage,
        })
        .unwrap()
    }

    /// Include cached reads once even when they exceed fresh input, and omit usage on handoff.
    #[test]
    fn prompt_reply_usage_maps_antigravity_counts() {
        let reply = completed(Some(Counts {
            input_tokens: Some(110731),
            cached_read_tokens: Some(265687),
            output_tokens: Some(4494),
            thought_tokens: Some(2587),
        }));
        let end = NativePromptEnd::parse(&reply, 1, 0).unwrap();
        assert_eq!(
            end.usage().map(NativePromptUsage::tokens),
            Some(forge_provider_api::usage::TokenUsage {
                input: Some(376418),
                cached_input: Some(265687),
                reasoning: Some(2587),
                output: Some(4494),
            })
        );
        let partial = completed(Some(Counts {
            output_tokens: Some(7),
            ..Counts::default()
        }));
        assert_eq!(
            NativePromptEnd::parse(&partial, 1, 0)
                .unwrap()
                .usage()
                .map(NativePromptUsage::tokens),
            Some(forge_provider_api::usage::TokenUsage {
                output: Some(7),
                ..Default::default()
            })
        );
        for handoff in [completed(None), completed(Some(Counts::default()))] {
            assert!(
                NativePromptEnd::parse(&handoff, 1, 0)
                    .unwrap()
                    .usage()
                    .is_none()
            );
        }
    }
}
