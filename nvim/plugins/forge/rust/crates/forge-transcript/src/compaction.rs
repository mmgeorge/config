use crate::heading::token_display;
use forge_exchange::timeline::compaction::compaction_context_tokens;

pub fn heading(compaction: &forge_provider_api::Compaction, restarted: bool) -> Option<String> {
    heading_label(
        compaction.state,
        compaction
            .result
            .provider_explanation
            .as_ref()
            .map(|message| message.as_str()),
        compaction_context_tokens(compaction),
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        restarted,
    )
}

/// Format a settled compaction heading from the same measurements in live and saved history.
pub(crate) fn heading_label(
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
