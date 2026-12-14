//! Project saved Thought and compaction rows through the transcript renderers.

use std::path::Path;

use crate::error::{Context, Result};
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_harness_storage::delegation::history::ParentReference;
use rusqlite::Connection;

use crate::buffer::projection::{
    ProjectedEntry, TranscriptAction, activity_literal, retained_row_action,
};
use crate::storage::event_store::activity::{
    Activity, ActivityRow, Compaction, ToolCall, ToolOutcome,
};
use crate::turn::ToolState;
use forge_provider_api::ServiceTier;
use forge_transcript::{
    compaction::compaction_heading_label, identity::DisplayId, transcript::TranscriptRenderer,
};

use super::super::{Body, DocumentTextRole, retain_indexed_summary, retained_text};
use super::TextRead;

pub(super) fn render(
    connection: &Connection,
    root: &Path,
    session_id: &str,
    exchange_id: &str,
    width: &WidthProfile,
    row: &ActivityRow,
    text_read: TextRead<'_>,
) -> Result<Vec<ProjectedEntry>> {
    let renderer = TranscriptRenderer::new(width)?;
    match &row.activity {
        Activity::Tool(call) => render_tool(root, session_id, exchange_id, width, row, call),
        Activity::Skill(skill) => {
            let id = BlockId(format!("skill-read:{}", row.id));
            let heading = format!("≡ Skill · {}", skill.name);
            Ok(vec![render_read(
                &renderer,
                width,
                exchange_id,
                id,
                heading,
                skill.path.clone(),
            )?])
        }
        Activity::Instruction { path } => {
            let name = Path::new(path)
                .file_name()
                .and_then(|name| name.to_str())
                .unwrap_or(path);
            let id = BlockId(format!("instruction-read:{}", row.id));
            let heading = format!("≡ Instruction · {name}");
            Ok(vec![render_read(
                &renderer,
                width,
                exchange_id,
                id,
                heading,
                path.clone(),
            )?])
        }
        Activity::Text(text) => {
            let id = super::message_block_id(&text.body.stream_id, || {
                format!("exchange-text:{}", row.id)
            });
            let body = text_read.read(
                connection,
                Body {
                    stream_id: &text.body.stream_id,
                    byte_end: Some(text.body.end_byte),
                },
                DocumentTextRole::Commentary,
            )?;
            Ok(vec![retained_text(
                body,
                &renderer,
                id,
                exchange_id,
                width,
            )?])
        }
        Activity::Steer(steer) => {
            let id = BlockId(format!("steer:{}", row.id));
            let mut body = text_read.read(
                connection,
                Body {
                    stream_id: &steer.body.stream_id,
                    byte_end: Some(steer.body.end_byte),
                },
                DocumentTextRole::Prompt,
            )?;
            body.access_label.clone_from(&steer.access_label);
            Ok(vec![retained_text(
                body,
                &renderer,
                id,
                exchange_id,
                width,
            )?])
        }
        Activity::Compaction(compaction) => {
            Ok(
                render_compaction(width, Some(exchange_id), row.id, compaction)?
                    .into_iter()
                    .collect(),
            )
        }
    }
}

pub(super) fn render_agent_reference(
    width: &WidthProfile,
    exchange_id: &str,
    reference: &ParentReference,
    resumed: bool,
) -> Result<ProjectedEntry> {
    let name = if reference.name.is_empty() {
        &reference.profile
    } else {
        &reference.name
    };
    let speed = match reference.service_tier {
        ServiceTier::Standard => "",
        ServiceTier::Fast => "󱐌 ",
        ServiceTier::Ultrafast => "󱐋 ",
    };
    let action = if resumed { "Resumed" } else { "Spawned" };
    let label = format!(
        "◇ {action} {name} · {} · {speed}{}",
        reference.provider, reference.model_id
    );
    let delegation = reference.display(exchange_id);
    let id = BlockId(format!(
        "{exchange_id}:saved-agent-reference:{}",
        reference.row_id
    ));
    let renderer = TranscriptRenderer::new(width)?;
    let mut block = activity_literal(&renderer, id.clone(), &label)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(block, width, false)?;
    retained_row_action(
        &mut entry,
        TranscriptAction::AgentExchange {
            session_id: delegation.child_agent_id,
            exchange_id: delegation.child_exchange_id,
        },
    );
    Ok(entry)
}

/// Project a settled compaction at its saved standalone or Thought position.
pub(in crate::storage::event_store) fn render_compaction(
    width: &WidthProfile,
    exchange_id: Option<&str>,
    compaction_id: i64,
    compaction: &Compaction,
) -> Result<Option<ProjectedEntry>> {
    let heading = compaction_heading_label(
        compaction.state,
        compaction.provider_explanation.as_deref(),
        compaction
            .context_tokens
            .map(|counts| (counts.before, counts.after)),
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        compaction.turn_restarted,
    );
    render_compaction_heading(
        width,
        exchange_id,
        compaction_id,
        heading,
        compaction.detail.is_some() || compaction.summary.is_some(),
    )
}

/// Render the same collapsed heading from a committed standalone observation.
pub(crate) fn render_resident_compaction(
    width: &WidthProfile,
    compaction_id: i64,
    compaction: &forge_provider_api::Compaction,
    has_body: bool,
) -> Result<Option<ProjectedEntry>> {
    let heading = compaction_heading_label(
        compaction.state,
        compaction
            .result
            .provider_explanation
            .as_ref()
            .map(forge_provider_api::SanitizedMessage::as_str),
        forge_transcript::compaction::compaction_context_tokens(compaction),
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        false,
    );
    render_compaction_heading(width, None, compaction_id, heading, has_body)
}

fn render_compaction_heading(
    width: &WidthProfile,
    exchange_id: Option<&str>,
    compaction_id: i64,
    heading: Option<String>,
    has_body: bool,
) -> Result<Option<ProjectedEntry>> {
    let Some(heading) = heading else {
        return Ok(None);
    };
    let id = BlockId(format!("compaction:{compaction_id}"));
    let renderer = TranscriptRenderer::new(width)?;
    let mut block = renderer.literal(id.clone(), &heading, 0)?;
    block.metadata.transcript_exchange = exchange_id.map(str::to_owned);
    let mut entry = ProjectedEntry::retained_block(block, width, false)?;
    if has_body {
        retain_indexed_summary(&mut entry, &id.0)?;
        TranscriptRenderer::fold_marker(&mut entry.entry.block[0]);
        TranscriptRenderer::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(Some(entry))
}

fn render_tool(
    _root: &Path,
    session_id: &str,
    exchange_id: &str,
    width: &WidthProfile,
    row: &ActivityRow,
    tool: &ToolCall,
) -> Result<Vec<ProjectedEntry>> {
    let state = match tool.outcome {
        None => ToolState::Running,
        Some(ToolOutcome::Succeeded) => ToolState::Completed,
        Some(ToolOutcome::Failed) => ToolState::Failed,
        Some(ToolOutcome::Denied) => ToolState::Denied,
        Some(ToolOutcome::Cancelled) => ToolState::Cancelled,
        Some(ToolOutcome::Interrupted) => ToolState::Interrupted,
    };
    let finished_at_ms = tool
        .duration_ms
        .map(|duration| {
            row.display_at_ms
                .checked_add(i64::try_from(duration)?)
                .context("saved tool duration overflows its time range")
        })
        .transpose()?;
    let mut call = crate::turn::ToolCall::projection(
        tool.item_id.clone(),
        tool.kind.label().to_owned(),
        tool.title.clone(),
        state,
        finished_at_ms.map(|_| row.display_at_ms),
        finished_at_ms,
    );
    call.command_shell.clone_from(&tool.command_shell);
    let call_id = DisplayId::indexed(row.id);
    let mut rows = vec![ProjectedEntry::retained_tool(
        width,
        exchange_id,
        call_id,
        &call,
        tool.outcome_diagnostic.clone(),
    )?];
    if let Some(changes) = &tool.file_changes
        && let Some(count) = changes.count
    {
        let summary = crate::storage::EditsSummary::Compared {
            files: usize::try_from(count.files)?,
            additions: usize::try_from(count.added_lines)?,
            deletions: usize::try_from(count.deleted_lines)?,
        };
        rows.push(ProjectedEntry::retained_file_changes(
            width,
            exchange_id,
            call_id,
            summary,
            crate::storage::IndexedFileChanges::saved_tool(session_id, row.id),
        )?);
    }
    Ok(rows)
}

fn render_read(
    renderer: &TranscriptRenderer<'_>,
    width: &WidthProfile,
    exchange_id: &str,
    id: BlockId,
    heading: String,
    path: String,
) -> Result<ProjectedEntry> {
    let mut block = activity_literal(renderer, id, &heading)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(block, width, false)?;
    retained_row_action(
        &mut entry,
        TranscriptAction::File {
            path,
            line: 1,
            column: None,
        },
    );
    Ok(entry)
}
