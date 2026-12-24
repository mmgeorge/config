//! Order and group the stored activity for a saved Thought fold.

use std::{collections::HashMap, path::Path};

use forge_buffer::identity::BlockId;
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use forge_exchange::{agent::ChildSummary, turn::ToolState};
use forge_history::{
    activity::{self, Activity, ActivityRow, DisplayKind, DisplayOrder, ToolCall, ToolOutcome},
    notice::Notice,
    timeline::{Body, exchange::SavedExchange},
    reader::HistoryReader,
};

use crate::{
    blocks,
    error::{Context, Result},
    identity::DisplayId,
    action::TranscriptAction,
    render::{self, ActivityPart, ContentGroupKind, RenderedEntry, activity_literal, retained_row_action},
    saved::DocumentTextRole,
};

use super::super::rows::{self as saved_rows, render_notice};
use super::compaction::render_compaction;
use super::text::TextSource;

struct OrderedThoughtRow {
    position: DisplayOrder,
    after_tool: bool,
    kind: ThoughtRowKind,
    rows: Vec<RenderedEntry>,
    group_notices: Vec<RenderedEntry>,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum ThoughtRowKind {
    Steer,
    Tool,
    Commentary,
    Boundary,
    Direct,
    Group(ContentGroupKind),
}

/// Load and order only the selected exchange's activity.
pub(super) fn read(
    reader: &HistoryReader<'_>,
    viewer: &str,
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    children: &[ChildSummary],
    thought_preview: bool,
) -> Result<Vec<RenderedEntry>> {
    let rows = reader.exchange_activity(exchange.record.id)?;
    let mut thought_text = if thought_preview {
        TextSource::Preview(reader)
    } else {
        TextSource::Deferred
    };
    let tool_positions: HashMap<_, _> = rows
        .iter()
        .filter(|row| matches!(row.activity, Activity::Tool(_)))
        .map(|row| (row.id, row.display_order()))
        .collect();
    let mut approval_timeouts = HashMap::<(i64, &str), Vec<&Notice>>::new();
    for notice in exchange
        .notices
        .iter()
        .filter(|notice| saved_rows::approval_timeout_notice(notice))
    {
        if let Some(tool_key) = notice.turn_id.zip(notice.tool_item_id.as_deref()) {
            approval_timeouts.entry(tool_key).or_default().push(notice);
        }
    }
    let mut entries = children
        .iter()
        .map(|child| render_agent_spawn(width, exchange_id, child))
        .collect::<Result<Vec<_>>>()?;
    for notice in exchange
        .notices
        .iter()
        .filter(|notice| saved_rows::agent_interaction_notice(notice))
    {
        entries.push(OrderedThoughtRow {
            position: DisplayOrder(notice.display_at_ms, DisplayKind::Notice, notice.id),
            after_tool: false,
            kind: ThoughtRowKind::Group(ContentGroupKind::InteractedAgents),
            rows: vec![render_notice(
                width,
                viewer,
                Some(exchange_id),
                notice,
            )?],
            group_notices: Vec::new(),
        });
    }
    for row in &rows {
        let blocks = render_row(
            &exchange.record.opening.session_id, exchange_id, width, row, &mut thought_text,
        )?;
        let kind = match &row.activity {
            Activity::Tool(_) => ThoughtRowKind::Tool,
            Activity::Steer(_) => ThoughtRowKind::Steer,
            Activity::Text(text) => match text.kind {
                activity::TextKind::Commentary => ThoughtRowKind::Commentary,
                activity::TextKind::EarlierAnswer => ThoughtRowKind::Boundary,
            },
            Activity::Instruction { .. } => {
                ThoughtRowKind::Group(ContentGroupKind::Instructions)
            }
            Activity::Skill(_) => ThoughtRowKind::Group(ContentGroupKind::Skills),
            _ => ThoughtRowKind::Direct,
        };
        let group_notices = match &row.activity {
            Activity::Tool(tool) => row
                .turn_id
                .and_then(|turn| approval_timeouts.remove(&(turn, tool.item_id.as_str()))),
            _ => None,
        }
        .into_iter()
        .flatten()
        .map(|notice| render_notice(width, viewer, Some(exchange_id), notice))
        .collect::<Result<Vec<_>>>()?;
        let owning_tool = match &row.activity {
            Activity::Skill(skill) => tool_positions.get(&skill.tool_call_id).copied(),
            _ => None,
        };
        entries.push(OrderedThoughtRow {
            position: owning_tool.unwrap_or_else(|| row.display_order()),
            after_tool: owning_tool.is_some(),
            kind,
            rows: blocks,
            group_notices,
        });
    }
    entries.sort_by_key(|row| (row.position, row.after_tool));
    render_activity(width, exchange_id, entries)
}

fn render_agent_spawn(
    width: &WidthProfile,
    exchange_id: &str,
    child: &ChildSummary,
) -> Result<OrderedThoughtRow> {
    let id = BlockId(format!("{exchange_id}:spawn:{}", child.key));
    let label = crate::agent::summary::spawn_label(child);
    let mut block = blocks::notice_heading(width, id, &label)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut row = RenderedEntry::retained_block(block, width, false)?;
    retained_row_action(
        &mut row,
        TranscriptAction::AgentExchange {
            session_id: child.key.clone(),
            exchange_id: exchange_id.to_owned(),
        },
    );
    Ok(OrderedThoughtRow {
        // Keep the query's child order and place spawns before notices with the same timestamp.
        position: DisplayOrder(child.started, DisplayKind::Notice, 0),
        after_tool: false,
        kind: ThoughtRowKind::Group(ContentGroupKind::SpawnedAgents),
        rows: vec![row],
        group_notices: Vec::new(),
    })
}

fn render_activity(
    width: &WidthProfile,
    exchange_id: &str,
    mut ordered: Vec<OrderedThoughtRow>,
) -> Result<Vec<RenderedEntry>> {
    if let Some(first) = ordered.iter().position(|row| {
        matches!(
            row.kind,
            ThoughtRowKind::Commentary
                | ThoughtRowKind::Tool
                | ThoughtRowKind::Group(
                    ContentGroupKind::SpawnedAgents | ContentGroupKind::InteractedAgents
                )
                | ThoughtRowKind::Boundary
        )
    }) && matches!(
        ordered[first].kind,
        ThoughtRowKind::Tool
            | ThoughtRowKind::Group(
                ContentGroupKind::SpawnedAgents | ContentGroupKind::InteractedAgents
            )
    ) {
        let heading = RenderedEntry::retained_prose(
            BlockId(format!("{exchange_id}:initial")),
            render::INITIAL_COMMENTARY,
            render::MarkdownRole::Commentary,
            None,
            exchange_id,
            width,
        )?;
        ordered.insert(
            first,
            OrderedThoughtRow {
                position: ordered[first].position,
                after_tool: false,
                kind: ThoughtRowKind::Commentary,
                rows: vec![heading],
                group_notices: Vec::new(),
            },
        );
    }
    let spans = render::commentary_sections(ordered.iter().map(|row| match row.kind {
        ThoughtRowKind::Commentary => ActivityPart::Commentary {
            has_activity: false,
        },
        ThoughtRowKind::Tool | ThoughtRowKind::Steer | ThoughtRowKind::Group(_) => {
            ActivityPart::Activity
        }
        ThoughtRowKind::Boundary => ActivityPart::Boundary,
        _ => ActivityPart::Event,
    }));
    let mut entries = ordered.into_iter();
    let mut result = Vec::new();
    let mut position = 0;
    for span in spans {
        let before = entries.by_ref().take(*span.start() - position);
        result.extend(group_activity(width, exchange_id, before)?);
        let mut heading = entries
            .next()
            .and_then(|mut row| row.rows.pop())
            .context("missing saved commentary heading")?;
        let children = entries.by_ref().take(span.end() - span.start());
        heading.retain_rows(group_activity(width, exchange_id, children)?);
        let id = heading.entry.id.clone();
        heading.finish_activity(&id, NodeKind::Thought)?;
        result.push(heading);
        position = *span.end() + 1;
    }
    result.extend(group_activity(width, exchange_id, entries)?);
    Ok(result)
}

fn group_activity(
    width: &WidthProfile,
    exchange_id: &str,
    ordered: impl Iterator<Item = OrderedThoughtRow>,
) -> Result<Vec<RenderedEntry>> {
    let mut output = Vec::new();
    let mut entries = ordered.peekable();
    while let Some(OrderedThoughtRow {
        position,
        kind,
        mut rows,
        mut group_notices,
        ..
    }) = entries.next()
    {
        if matches!(kind, ThoughtRowKind::Tool) {
            while let Some(tool) = entries.next_if(|row| matches!(row.kind, ThoughtRowKind::Tool)) {
                rows.extend(tool.rows);
                group_notices.extend(tool.group_notices);
            }
            output.push(RenderedEntry::retained_tool_group(
                width,
                exchange_id,
                position.2,
                rows,
            )?);
            output.extend(group_notices);
            continue;
        }
        let ThoughtRowKind::Group(grouped_kind) = kind else {
            output.extend(rows);
            continue;
        };
        while let Some(next) = entries.next_if(|row| row.kind == kind) {
            rows.extend(next.rows);
        }
        if rows.len() == 1 {
            output.extend(rows);
        } else {
            output.push(retained_activity_group(
                width,
                exchange_id,
                grouped_kind,
                rows,
            )?);
        }
    }
    Ok(output)
}

fn retained_activity_group(
    width: &WidthProfile,
    exchange_id: &str,
    kind: ContentGroupKind,
    rows: Vec<RenderedEntry>,
) -> Result<RenderedEntry> {
    let key = kind.key();
    let label = kind.heading(rows.len());
    let first = rows
        .first()
        .context("activity group has no child rows")?
        .entry
        .id
        .clone();
    let id = BlockId(format!("{exchange_id}:activity-group:{key}:{first}"));
    let mut heading = render::activity_literal(width.into(), id.clone(), &label)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut group = RenderedEntry::retained_block(heading, width, false)?;
    group.retain_rows(rows);
    group.finish_activity(&id.0, NodeKind::Group)?;
    Ok(group)
}

fn render_row(
    session_id: &str,
    exchange_id: &str,
    width: &WidthProfile,
    row: &ActivityRow,
    text_read: &mut TextSource<'_, '_>,
) -> Result<Vec<RenderedEntry>> {
    match &row.activity {
        Activity::Tool(call) => render_tool(session_id, exchange_id, width, row, call),
        Activity::Skill(skill) => {
            let id = BlockId(format!("skill-read:{}", row.id));
            let heading = format!("≡ Skill · {}", skill.name);
            Ok(vec![render_read(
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
                width,
                exchange_id,
                id,
                heading,
                path.clone(),
            )?])
        }
        Activity::Text(text) => {
            let id = saved_rows::message_block_id(&text.body.stream_id, || {
                format!("exchange-text:{}", row.id)
            });
            let body = text_read.load(
                Body {
                    stream_id: &text.body.stream_id,
                    byte_end: Some(text.body.end_byte),
                },
                DocumentTextRole::Commentary,
            )?;
            Ok(vec![super::text::render(body, id, exchange_id, width, None)?])
        }
        Activity::Steer(steer) => {
            let id = BlockId(format!("steer:{}", row.id));
            let mut body = text_read.load(
                Body {
                    stream_id: &steer.body.stream_id,
                    byte_end: Some(steer.body.end_byte),
                },
                DocumentTextRole::Prompt,
            )?;
            body.access_label.clone_from(&steer.access_label);
            Ok(vec![super::text::render(body, id, exchange_id, width, None)?])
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


fn render_tool(
    session_id: &str,
    exchange_id: &str,
    width: &WidthProfile,
    row: &ActivityRow,
    tool: &ToolCall,
) -> Result<Vec<RenderedEntry>> {
    let state = match tool.outcome {
        None => ToolState::Interrupted,
        Some(ToolOutcome::Succeeded) => ToolState::Completed,
        Some(ToolOutcome::Failed) => ToolState::Failed,
        Some(ToolOutcome::Denied) => ToolState::Denied,
        Some(ToolOutcome::Cancelled) => ToolState::Cancelled,
        Some(ToolOutcome::Interrupted) => ToolState::Interrupted,
        Some(ToolOutcome::Unknown) => ToolState::Unknown,
    };
    let finished_at_ms = tool
        .duration_ms
        .map(|duration| {
            row.display_at_ms
                .checked_add(i64::try_from(duration)?)
                .context("saved tool duration overflows its time range")
        })
        .transpose()?;
    let mut call = forge_exchange::turn::ToolCall::for_display(
        tool.item_id.clone(),
        tool.kind.label().to_owned(),
        tool.title.clone(),
        state,
        finished_at_ms.map(|_| row.display_at_ms),
        finished_at_ms,
    );
    call.command_shell.clone_from(&tool.command_shell);
    let call_id = DisplayId::indexed(row.id);
    let mut rows = vec![RenderedEntry::retained_tool(
        width,
        exchange_id,
        call_id,
        &call,
        tool.outcome_diagnostic.clone(),
    )?];
    if let Some(changes) = &tool.file_changes
        && let Some(count) = changes.count
    {
        let stats = forge_diff::patch::PatchStats {
            file_count: usize::try_from(count.files)?,
            additions: usize::try_from(count.added_lines)?,
            deletions: usize::try_from(count.deleted_lines)?,
        };
        rows.push(RenderedEntry::saved_patch(
            width,
            exchange_id,
            format!("{call_id}:changes"),
            "Changed",
            "file",
            stats,
            forge_history::timeline::diff::SavedDiff::Tool { session_id: session_id.to_owned(), tool_id: row.id },
        )?);
    }
    Ok(rows)
}

fn render_read(
    width: &WidthProfile,
    exchange_id: &str,
    id: BlockId,
    heading: String,
    path: String,
) -> Result<RenderedEntry> {
    let mut block = activity_literal(width.into(), id, &heading)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = RenderedEntry::retained_block(block, width, false)?;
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
