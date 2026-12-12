use anyhow::Result;

use crate::exchange::ConversationSection;

use super::{MarkdownRole, TimelineRenderer, heading::token_display};

/// Draw the compaction's heading and any expandable measurements or summary.
pub(super) fn render(
    timeline: &mut TimelineRenderer<'_>,
    id: &str,
    compaction: &crate::provider::Compaction,
    restarted: bool,
) -> Result<()> {
    let result = &compaction.result;
    let context_tokens = compaction_context_tokens(compaction);
    let Some(heading) = compaction_heading_label(
        compaction.state,
        result
            .provider_explanation
            .as_ref()
            .map(|explanation| explanation.as_str()),
        context_tokens,
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        restarted,
    ) else {
        return Ok(());
    };
    timeline.literal(id, &heading, None)?;
    let detail = compaction_detail(compaction);
    let summary = compaction
        .result
        .summary_content
        .as_deref()
        .filter(|summary| !summary.trim().is_empty());
    if detail.is_none() && summary.is_none() {
        return Ok(());
    }
    let section = timeline.begin_section(2);
    if let Some(detail) = detail {
        timeline.markdown(&format!("{id}:metrics"), &detail, MarkdownRole::Detail)?;
    }
    if let Some(summary) = summary {
        timeline.markdown(&format!("{id}:summary"), summary, MarkdownRole::Detail)?;
    }
    timeline.finish_section(section, id, true);
    Ok(())
}

/// Format a settled compaction heading from the same measurements in live and saved history.
pub(crate) fn compaction_heading_label(
    state: crate::provider::CompactionState,
    explanation: Option<&str>,
    context_tokens: Option<(u64, u64)>,
    timing: Option<(i64, i64)>,
    restarted: bool,
) -> Option<String> {
    use crate::provider::CompactionState;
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
pub(crate) fn compaction_context_tokens(
    compaction: &crate::provider::Compaction,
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
pub(crate) fn compaction_detail(compaction: &crate::provider::Compaction) -> Option<String> {
    use crate::provider::CompactionState;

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

/// Report whether a manual compaction stopped this exchange's turn, which then ran again.
///
/// `/compact` during a turn records the attempt inside the exchange it stopped; every turn that
/// started after the compaction began is the replay on the compacted context.
pub(super) fn compaction_restarted(
    exchange: ConversationSection<'_>,
    compaction: &crate::provider::Compaction,
) -> bool {
    compaction.manual
        && compaction.state == crate::provider::CompactionState::Completed
        && compaction.started_at_ms.is_some_and(|started_at_ms| {
            exchange
                .turns()
                .iter()
                .any(|turn| turn.started_at_ms() >= started_at_ms)
        })
}
