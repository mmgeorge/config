//! Share compaction facts across live rows, final storage and saved history.

use forge_provider_api::{Compaction, CompactionState};

impl crate::Exchange {
    /// Check whether the turn stopped by a completed manual compaction ran again.
    pub fn turn_restarted_after(&self, compaction: &Compaction) -> bool {
        compaction.manual
            && compaction.state == CompactionState::Completed
            && compaction
                .started_at_ms
                .is_some_and(|started| self.turn.iter().any(|turn| turn.started_at_ms() >= started))
    }
}

/// Select paired token counts from the same source around compaction.
pub fn compaction_context_tokens(compaction: &Compaction) -> Option<(u64, u64)> {
    // The two figures must be one measure taken around the compaction. The provider's own
    // counts come first: the context meter Harness captured at the start predates the
    // context of a turn the compaction stopped, so beside the provider's post-compaction
    // count it reads as a compaction that grew the context.
    let result = &compaction.result;
    result
        .pre_compaction_tokens
        .zip(result.post_compaction_tokens)
        .or_else(|| {
            result
                .before_context
                .as_ref()
                .and_then(|context| context.current_tokens)
                .zip(
                    result
                        .context_window
                        .as_ref()
                        .and_then(|context| context.current_tokens),
                )
        })
        .or_else(|| {
            result
                .context_tokens_before
                .zip(result.context_tokens_after)
        })
}

/// Format the durable compaction measurements and diagnostics as Markdown.
pub fn compaction_detail(compaction: &Compaction) -> Option<String> {
    let mut details = Vec::new();
    if let Some(count) = compaction.result.pre_compaction_tokens {
        details.push(format!("Conversation tokens before compaction: {count}"));
    }
    if let Some(count) = compaction.result.post_compaction_tokens {
        details.push(format!("Conversation tokens after compaction: {count}"));
    }
    if let Some(model) = &compaction.result.model {
        details.push(format!("Compaction model: `{model}`"));
    }
    if let Some(instructions) = &compaction.result.custom_instructions {
        details.push(format!("Focus instructions: {instructions}"));
    }
    if let Some(diagnostic) = &compaction.result.error {
        let label = if compaction.state == CompactionState::Failed {
            "Failure"
        } else {
            "Explanation"
        };
        details.push(format!("{label}: {} ({:?})", diagnostic, diagnostic.kind()));
    }
    if let Some(count) = compaction.result.tokens_removed {
        details.push(format!("Tokens removed: {count}"));
    }
    if let Some(count) = compaction.result.messages_removed {
        details.push(format!("Messages removed: {count}"));
    }
    if let Some(count) = compaction.result.pre_compaction_messages_length {
        details.push(format!("Messages before compaction: {count}"));
    }
    if let Some(usage) = &compaction.result.compaction_tokens_used {
        if let Some(cost) = &usage.billing {
            for measure in &cost.measurements {
                details.push(format!(
                    "{}: {} {}",
                    measure.label, measure.value, measure.unit
                ));
            }
        }
        if let Some(model) = &usage.model {
            details.push(format!("Compaction request model: `{model}`"));
        }
        if let Some(duration) = usage.duration_ms {
            details.push(format!("Compaction request duration: {duration} ms"));
        }
        for (name, count) in [
            ("Compaction input tokens", usage.input),
            ("Compaction output tokens", usage.output),
            ("Compaction cached input tokens", usage.cached_input),
        ] {
            if let Some(count) = count {
                details.push(format!("{name}: {count}"));
            }
        }
        if let Some(count) = usage.cache_write_tokens {
            details.push(format!("Compaction cache write tokens: {count}"));
        }
    }
    if let Some(context) = &compaction.result.before_context {
        for (name, count) in [
            (
                "Conversation tokens before compaction",
                context.message_tokens,
            ),
            ("System tokens before compaction", context.system_tokens),
            (
                "Tool definition tokens before compaction",
                context.tool_definitions_tokens,
            ),
        ] {
            if let Some(count) = count {
                details.push(format!("{name}: {count}"));
            }
        }
    }
    let context = compaction.result.context_window.as_ref();
    for (name, count) in [
        (
            "Conversation tokens",
            compaction
                .result
                .message_tokens
                .or_else(|| context.and_then(|context| context.message_tokens)),
        ),
        (
            "System tokens",
            compaction
                .result
                .system_tokens
                .or_else(|| context.and_then(|context| context.system_tokens)),
        ),
        (
            "Tool definition tokens",
            compaction
                .result
                .tool_definitions_tokens
                .or_else(|| context.and_then(|context| context.tool_definitions_tokens)),
        ),
        (
            "Context tokens",
            context.and_then(|context| context.current_tokens),
        ),
        (
            "Context capacity",
            context.and_then(|context| context.token_limit),
        ),
        (
            "Retained messages",
            context.and_then(|context| context.messages_length),
        ),
    ] {
        if let Some(count) = count {
            details.push(format!("{name}: {count}"));
        }
    }
    (!details.is_empty()).then(|| details.join("\n\n"))
}
