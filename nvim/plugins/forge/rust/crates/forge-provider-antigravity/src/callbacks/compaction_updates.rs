//! Accumulate ACP compaction metadata and summary chunks for one turn.

use crate::events as wire;
use forge_provider_api::{
    Compaction, CompactionState, FailureDisposition, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase, ThreadId, compaction::CompactionResult,
};
use forge_provider_runtime::error::now_ms;
use std::collections::HashMap;

#[derive(Default)]
pub(super) struct CompactionUpdates {
    by_id: HashMap<String, Compaction>,
}

impl CompactionUpdates {
    /// Start collecting updates for the next turn.
    pub(super) fn clear(&mut self) {
        self.by_id.clear();
    }

    /// Keep the summary and manual marker when the agent omits them in a later update.
    pub(super) fn record(
        &mut self,
        thread_id: &ThreadId,
        metadata: Option<wire::Compaction<'_>>,
    ) -> Option<Compaction> {
        let mut update = normalize_compaction(metadata?, thread_id.as_str())?;
        if let Some(previous) = self.by_id.get(&update.id) {
            update.manual |= previous.manual;
            if update.result.summary_content.is_none() {
                update.result.summary_content = previous.result.summary_content.clone();
            }
        }
        self.by_id.insert(update.id.clone(), update.clone());
        Some(update)
    }

    /// Append a summary chunk after its compaction update has arrived.
    pub(super) fn append_summary(&mut self, chunk: wire::Chunk<'_>) -> Option<Compaction> {
        let text = chunk.content?.text?;
        let update = self.by_id.get_mut(chunk.compaction_id?)?;
        update
            .result
            .summary_content
            .get_or_insert_with(String::new)
            .push_str(text);
        Some(update.clone())
    }
}

/// Normalize optional compaction evidence without exposing native error text.
fn normalize_compaction(update: wire::Compaction<'_>, thread_id: &str) -> Option<Compaction> {
    let id = update.compaction_id;
    if id.trim().is_empty() {
        return None;
    }
    let state = match update.status {
        "in_progress" | "started" | "running" => CompactionState::Running,
        "completed" => CompactionState::Completed,
        "failed" => CompactionState::Failed,
        "cancelled" => CompactionState::Unconfirmed,
        _ => return None,
    };
    let summary_content = update.summary.map(|contents| {
        contents
            .iter()
            .filter_map(|content| content.text)
            .collect::<String>()
    });
    let error = (state == CompactionState::Failed).then(|| {
        ProviderOperationError::new(
            ProviderOperation::ThreadCompact,
            ProviderErrorKind::Unknown,
        )
        .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain)
    });
    let compaction = Compaction {
        id: id.into(),
        thread_id: thread_id.into(),
        state,
        manual: update.meta.and_then(|meta| meta.trigger) == Some("manual")
            || update.trigger == Some("manual"),
        started_at_ms: None,
        completed_at_ms: None,
        result: CompactionResult {
            context_tokens_before: None,
            context_tokens_after: None,
            model: None,
            before_context: None,
            custom_instructions: None,
            summary_content,
            error,
            pre_compaction_tokens: None,
            post_compaction_tokens: None,
            tokens_removed: None,
            pre_compaction_messages_length: None,
            messages_removed: None,
            compaction_tokens_used: None,
            context_window: None,
            message_tokens: None,
            system_tokens: None,
            tool_definitions_tokens: None,
            provider_explanation: None,
        },
    };
    Some(compaction.with_event_time(now_ms()))
}
