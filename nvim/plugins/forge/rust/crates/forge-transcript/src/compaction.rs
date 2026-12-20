use crate::heading::token_display;

/// Format a settled compaction heading from the same measurements in live and saved history.
pub fn compaction_heading_label(
    state: forge_provider_api::CompactionState,
    explanation: Option<&str>,
    context_tokens: Option<(u64, u64)>,
    timing: Option<(i64, i64)>,
    restarted: bool,
) -> Option<String> {
    use forge_provider_api::CompactionState;
    let label = match state {
        CompactionState::Running => return None,
        CompactionState::Completed => "Context compacted",
        CompactionState::Failed if explanation.is_some() => "Context not compacted",
        CompactionState::Failed => "Context compaction failed",
        CompactionState::Unconfirmed => "Context compaction completion unconfirmed",
    };
    let mut heading = format!("◇ {label}");
    if let Some(explanation) = explanation {
        heading.push_str(&format!(" · {explanation}"));
    }
    if let Some((before, after)) = context_tokens {
        heading.push_str(&format!(
            " · {} → {} tokens",
            token_display(before),
            token_display(after)
        ));
    }
    if let Some((started, completed)) = timing {
        heading.push_str(&format!(
            " · {}s",
            completed.saturating_sub(started).max(0) / 1_000
        ));
    }
    if restarted {
        heading.push_str(" · turn ran again");
    }
    Some(heading)
}

/// Select comparable provider measurements for a compaction heading.
pub fn compaction_context_tokens(
    compaction: &forge_provider_api::Compaction,
) -> Option<(u64, u64)> {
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
pub fn compaction_detail(compaction: &forge_provider_api::Compaction) -> Option<String> {
    use forge_provider_api::CompactionState;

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
                context.conversation_tokens,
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
                .conversation_tokens
                .or_else(|| context.and_then(|context| context.conversation_tokens)),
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
