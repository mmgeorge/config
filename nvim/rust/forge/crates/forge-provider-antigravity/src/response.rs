use serde_json::Value;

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
        let usage = value.get("usage")?;
        let count = |field: &str| usage.get(field).and_then(Value::as_u64);
        // Antigravity 1.5 reports uncached input, but already includes thoughts in output.
        // Keep an unreported or unrepresentable total unknown.
        let cached_input = count("cachedReadTokens");
        let input = count("inputTokens")
            .and_then(|fresh| fresh.checked_add(cached_input.unwrap_or_default()));
        let parsed = Self {
            input,
            cached_input,
            output: count("outputTokens"),
            reasoning: count("thoughtTokens"),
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

    let response =
        serde_json::from_value::<agent_client_protocol::schema::v1::PromptResponse>(value.clone())?;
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
    use serde_json::json;

    /// The cache can account for more tokens than all the new input combined.
    #[test]
    fn cached_reads_are_included_once_in_turn_input() {
        let usage = super::NativePromptUsage::parse(&json!({"usage":{
            "inputTokens":110731,"cachedReadTokens":265687,"outputTokens":4494,
            "thoughtTokens":2587,"totalTokens":380912
        }}))
        .unwrap()
        .tokens();
        assert_eq!(usage.input, Some(376418));
        assert_eq!(usage.cached_input, Some(265687));
        assert_eq!(usage.output, Some(4494));
    }

    /// Map Antigravity's turn-ending counts and treat a handoff reply as reporting none.
    #[test]
    fn prompt_reply_usage_maps_antigravity_counts() {
        let reply = json!({"stopReason":"end_turn","usage":{
            "inputTokens":16290,"outputTokens":3756,"cachedReadTokens":12485,
            "cachedWriteTokens":0,"thoughtTokens":2467,"totalTokens":32531}});
        let end = NativePromptEnd::parse(&reply, 1, 0).unwrap();
        assert_eq!(
            end.usage().map(NativePromptUsage::tokens),
            Some(forge_provider_api::usage::TokenUsage {
                input: Some(28775),
                cached_input: Some(12485),
                reasoning: Some(2467),
                output: Some(3756),
            })
        );
        let partial = json!({"stopReason":"end_turn","usage":{"outputTokens":7}});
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
        for handoff in [
            json!({"stopReason":"end_turn"}),
            json!({"stopReason":"end_turn","usage":{}}),
        ] {
            assert!(
                NativePromptEnd::parse(&handoff, 1, 0)
                    .unwrap()
                    .usage()
                    .is_none()
            );
        }
    }
}
