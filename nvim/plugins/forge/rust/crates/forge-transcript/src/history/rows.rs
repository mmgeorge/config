//! Format saved exchange rows from records already selected by history.

use crate::action::{DiffSource, TranscriptAction};
use crate::checks::SettledCheckHeading;
use crate::error::{Context, Result};
use crate::heading::{HeadingDisplay, HeadingMeasurements, ToolTally, settled_exchange_heading};
use crate::render::{RenderedEntry, saved_row_action};
use crate::{blocks, rows};
use forge_buffer::block::{BlockMetadata, BufferBlock, ContentLayout};
use forge_buffer::identity::BlockId;
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use forge_history::exchange_summary::record::CompletedExchangeSummary;
use forge_history::notice::{Notice, NoticeKind, PlanNotice, StatusNotice};
use forge_history::timeline::diff::SavedDiff;
use forge_history::timeline::exchange::{SavedExchange, TimelineExchange};
use forge_provider_api::usage::TokenUsage;

/// Separate this saved entry from the preceding one.
pub(crate) fn separator(width: &WidthProfile, exchange_id: &str) -> Result<BufferBlock> {
    blocks::literal(width, BlockId(format!("{exchange_id}:separator")), "", 0)
}

/// Render a notice and bind its action to its committed target.
pub(crate) fn render_notice(
    width: &WidthProfile,
    session_id: &str,
    exchange_id: Option<&str>,
    notice: &Notice,
) -> Result<RenderedEntry> {
    let id = BlockId(format!("notice:{}", notice.id));
    let mut heading = blocks::notice_heading(width, id.clone(), &notice.heading)?;
    heading.metadata.transcript_exchange = exchange_id.map(str::to_owned);
    let mut entry = RenderedEntry::saved_block(heading, width, false)?;
    if notice.body.is_some()
        || matches!(
            notice.kind,
            NoticeKind::Plan {
                review: Some(_),
                ..
            }
        )
    {
        defer_summary(&mut entry.entry.block, &id.0)?;
        blocks::fold_marker(&mut entry.entry.block[0]);
        blocks::resolve_marker(&mut entry.entry.block[0])?;
    }
    let action = match &notice.kind {
        NoticeKind::File { path } => Some(TranscriptAction::File {
            path: path.clone(),
            line: 1,
            column: None,
        }),
        NoticeKind::Plan {
            plan_id, revision, ..
        } => Some(TranscriptAction::Plan {
            plan_id: plan_id.clone(),
            revision: Some(*revision),
        }),
        NoticeKind::HostFileChange(artifact_id) => Some(TranscriptAction::Diff {
            source: DiffSource::Saved(SavedDiff::Host {
                session_id: session_id.to_owned(),
                notice_id: notice.id,
                artifact_id: *artifact_id,
            }),
        }),
        NoticeKind::ImplementationReport(_) => {
            exchange_id.map(crate::render::implementation_report::review_action)
        }
        NoticeKind::Status(_) => None,
    };
    if let Some(action) = action {
        saved_row_action(&mut entry, action);
    }
    Ok(entry)
}

/// Render the durable Thought heading or the interrupted opening summary.
pub(crate) fn thought_heading(
    width: &WidthProfile,
    record: &TimelineExchange,
    exchange_id: &str,
    heading_display: HeadingDisplay,
) -> Result<BufferBlock> {
    let id = BlockId(format!("{exchange_id}:summary"));
    let (state, measurements) = match &record.summary {
        Some(summary) => {
            let measurements = HeadingMeasurements {
                elapsed_ms: summary.exchange_elapsed_ms,
                tools: ToolTally {
                    successful: usize::try_from(summary.tool_success_count)?,
                    denied: usize::try_from(summary.tool_denial_count)?,
                    total: usize::try_from(summary.tool_count)?,
                },
                tool_duration_ms: summary.tool_duration_ms,
                usage: TokenUsage {
                    input: summary.token_input_count,
                    cached_input: summary.token_cached_input_count,
                    output: summary.token_output_count,
                    reasoning: None,
                },
                output_tokens: summary.response_token_output_count,
                estimated_model_active_ms: summary.estimated_model_active_ms,
                context_before: summary.context_before,
                context_after: summary.context_after,
            };
            (summary.exchange_outcome.state(), measurements)
        }
        None => (
            record.state,
            HeadingMeasurements {
                elapsed_ms: None,
                tools: ToolTally {
                    successful: 0,
                    denied: 0,
                    total: 0,
                },
                tool_duration_ms: None,
                usage: TokenUsage::default(),
                output_tokens: None,
                estimated_model_active_ms: 0,
                context_before: None,
                context_after: None,
            },
        ),
    };
    let mut heading =
        settled_exchange_heading(width, id.clone(), state, &measurements, heading_display)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    Ok(heading)
}

/// Format the saved Checks summary when it exists.
pub(crate) fn check_heading(summary: &CompletedExchangeSummary) -> Option<String> {
    summary.check_latest_state.map(|state| {
        SettledCheckHeading {
            state,
            diagnostic: summary.check_latest_diagnostic.as_deref(),
            duration_ms: summary.check_duration_ms,
            run_count: summary.check_run_count,
            definitions: (
                summary.check_definition_passed_count,
                summary.check_definition_count,
            ),
            cases: (summary.check_case_passed_count, summary.check_case_count),
        }
        .label()
    })
}

/// Format the saved Agents summary from committed measurements.
pub(crate) fn agent_heading(summary: &CompletedExchangeSummary, display: HeadingDisplay) -> String {
    crate::agent::summary_label(
        &summary.agent_totals,
        0,
        summary.agent_closed_count.unwrap_or_default(),
        summary.agent_incomplete_count.unwrap_or_default(),
        display,
    )
}

/// Format the short opening for a submitted set of answers.
pub(crate) fn answered_opening(
    width: &WidthProfile,
    id: BlockId,
    exchange_id: &str,
    count: u64,
) -> Result<BufferBlock> {
    let noun = if count == 1 { "question" } else { "questions" };
    let mut block = blocks::literal(width, id, &format!("▸ Answered {count} {noun}"), 0)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    blocks::question_prompt(&mut block);
    Ok(block)
}

/// Draw a placeholder for content loaded when the section expands.
pub(crate) fn deferred_block(heading: &BlockId, exchange_id: &str) -> BufferBlock {
    BufferBlock {
        id: BlockId(format!("{}:unloaded", heading.0)),
        text: Default::default(),
        metadata: BlockMetadata {
            transcript_exchange: Some(exchange_id.to_owned()),
            ..Default::default()
        },
    }
}

/// Mark the addressed summary's body as available from saved history.
pub(crate) fn defer_summary(blocks: &mut Vec<BufferBlock>, identity: &str) -> Result<()> {
    let Some(heading) = blocks.iter().position(|block| block.id.0 == identity) else {
        return Ok(());
    };
    blocks.push(BufferBlock {
        id: BlockId(format!("{identity}:summary")),
        text: Default::default(),
        metadata: BlockMetadata {
            layout: Some(ContentLayout {
                indent: 4,
                marker: None,
                source_indent: 0,
            }),
            ..Default::default()
        },
    });
    rows::saved_fold(blocks, heading, NodeKind::Group)?;
    blocks[heading]
        .metadata
        .node
        .as_mut()
        .context("retained summary fold has no node")?
        .more = true;
    Ok(())
}

/// Derive the stable transcript block ID from the retained message's address.
pub(crate) fn message_block_id(stream_id: &str, fallback: impl FnOnce() -> String) -> BlockId {
    BlockId(
        forge_history::message::display_address(stream_id)
            .map_or_else(fallback, |(turn, item)| format!("{turn}:content:{item}")),
    )
}

fn question_counts(summary: &CompletedExchangeSummary) -> [(u64, &str); 4] {
    [
        (summary.question_pending_count, "pending"),
        (summary.question_answered_count, "answered"),
        (summary.question_withdrawn_count, "withdrawn"),
        (summary.question_moved_count, "answered later"),
    ]
}

/// Format the counts shown on the saved Questions heading.
pub(crate) fn question_heading(summary: &CompletedExchangeSummary) -> String {
    let mut heading = String::from("Questions");
    for (count, label) in question_counts(summary) {
        if count > 0 {
            heading.push_str(&format!(" · {count} {label}"));
        }
    }
    heading
}

/// Check whether the summary declares retained question activity.
pub(crate) fn exchange_has_questions(exchange: &SavedExchange) -> bool {
    exchange
        .record
        .summary
        .as_deref()
        .is_some_and(|summary| question_counts(summary).iter().any(|(count, _)| *count > 0))
}

/// Check whether the exchange exposes retained Thought activity.
pub(crate) fn exchange_has_thought(exchange: &SavedExchange) -> bool {
    exchange.record.opening.has_agents
        || exchange.notices.iter().any(agent_interaction_notice)
        || exchange
            .record
            .summary
            .as_ref()
            .is_some_and(|summary| summary.thinking_has_detail)
}

fn terminal_notice(kind: &NoticeKind) -> bool {
    matches!(
        kind,
        NoticeKind::Status(
            StatusNotice::TurnDiagnostic
                | StatusNotice::TurnRefused
                | StatusNotice::TurnTokenLimit
                | StatusNotice::TurnRequestLimit
        )
    )
}

/// Check whether a notice belongs to Thought rather than the exchange body.
pub(crate) fn approval_timeout_notice(notice: &Notice) -> bool {
    matches!(
        notice.kind,
        NoticeKind::Status(StatusNotice::ApprovalTimeout)
    )
}

/// Check whether a notice belongs to a child interaction group.
pub(crate) fn agent_interaction_notice(notice: &Notice) -> bool {
    matches!(
        notice.kind,
        NoticeKind::Status(StatusNotice::AgentInteraction)
    )
}

/// Order an exchange notice relative to its final response.
pub(crate) fn before_response(notice: &Notice, response: Option<(&str, i64)>) -> bool {
    !terminal_notice(&notice.kind)
        && response.is_none_or(|(stream_id, at_ms)| {
            let response_turn = forge_history::message::display_address(stream_id)
                .and_then(|(turn, _)| turn.parse::<i64>().ok());
            notice.display_at_ms < at_ms
                || matches!(
                    notice.kind,
                    NoticeKind::Plan {
                        activity: PlanNotice::Submitted,
                        ..
                    }
                ) && response_turn.is_some()
                    && notice.turn_id == response_turn
        })
}
