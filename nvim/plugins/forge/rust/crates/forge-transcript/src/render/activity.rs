//! Merge child starts into the parent's commentary without copying child exchanges.
use super::{EntryRenderer, TranscriptAction};
use crate::agent::summary::ChildSummary;
use crate::error::Result;
use crate::rows::activity::{ActivityPart, ContentGroupKind};
use forge_exchange::{EntryPart, ExchangeContentView, ExchangeNode};

pub(super) enum Part<'view, 'source> {
    Exchange(&'view EntryPart<'source>),
    Agents(ContentGroupKind, Vec<Notice<'source>>),
}

pub(super) struct Notice<'a> {
    id: String,
    heading: String,
    detail: &'a str,
    action: Option<TranscriptAction>,
}

impl Part<'_, '_> {
    pub(super) fn activity(&self, content: &ExchangeContentView<'_>) -> ActivityPart {
        match self {
            Self::Exchange(part) => ActivityPart::exchange(content, part),
            Self::Agents(..) => ActivityPart::Activity,
        }
    }
}

pub(super) fn ordered<'view, 'source>(
    exchange: &str,
    content: &'view ExchangeContentView<'source>,
    children: &[ChildSummary],
    spawns: &[ChildSummary],
) -> Vec<Part<'view, 'source>> {
    let mut parts = Vec::with_capacity(content.part.len());
    let mut starts = spawns
        .iter()
        .filter(|child| !child.profile_pending)
        .peekable();
    for part in &content.part {
        let interaction = matches!(part, EntryPart::Event(nodes)
            if matches!(nodes.first(), Some(ExchangeNode::AgentInteraction { .. })));
        if let Some(time) = start_time(content, part) {
            while let Some(child) = starts
                .next_if(|child| child.started < time || (interaction && child.started == time))
            {
                spawn(&mut parts, exchange, child);
            }
        }
        if let EntryPart::Event(nodes) = part
            && let [
                ExchangeNode::AgentInteraction {
                    id,
                    target_id,
                    interaction,
                    ..
                },
            ] = nodes.as_slice()
        {
            let child = children
                .iter()
                .find(|child| child.native_id.as_ref() == Some(target_id));
            if child.is_some_and(|child| child.profile_pending) {
                continue;
            }
            push(
                &mut parts,
                ContentGroupKind::InteractedAgents,
                Notice {
                    id: id.clone(),
                    heading: child.map_or_else(
                        || interaction.summary.as_str().to_owned(),
                        forge_exchange::notice_text::interaction_heading,
                    ),
                    detail: interaction.detail.as_deref().unwrap_or_default(),
                    action: None,
                },
            );
            continue;
        }
        parts.push(Part::Exchange(part));
    }
    for child in starts {
        spawn(&mut parts, exchange, child);
    }
    parts
}

fn start_time(content: &ExchangeContentView<'_>, part: &EntryPart<'_>) -> Option<i64> {
    match part {
        EntryPart::Commentary(index) => {
            let view = &content.commentary[*index];
            view.message
                .map(|message| message.opened_at_ms())
                .or_else(|| {
                    view.tools
                        .call
                        .iter()
                        .chain(&view.writes.call)
                        .filter_map(|call| call.tool.started_at_ms)
                        .min()
                })
        }
        EntryPart::Event(nodes) => match nodes.first()? {
            ExchangeNode::AgentInteraction { received_at_ms, .. } => Some(*received_at_ms),
            ExchangeNode::ExchangeInput { prompt } => Some(prompt.created_at_ms),
            ExchangeNode::Compaction { compaction, .. } => compaction.started_at_ms,
            _ => None,
        },
    }
}

fn spawn(parts: &mut Vec<Part<'_, '_>>, exchange: &str, child: &ChildSummary) {
    push(
        parts,
        ContentGroupKind::SpawnedAgents,
        Notice {
            id: format!("{exchange}:spawn:{}", child.key),
            heading: crate::agent::summary::spawn_label(child),
            detail: "",
            action: Some(TranscriptAction::AgentExchange {
                session_id: child.key.clone(),
                exchange_id: exchange.to_owned(),
            }),
        },
    );
}

fn push<'source>(
    parts: &mut Vec<Part<'_, 'source>>,
    kind: ContentGroupKind,
    notice: Notice<'source>,
) {
    if let Some(Part::Agents(previous, members)) = parts.last_mut()
        && *previous == kind
    {
        members.push(notice);
        return;
    }
    parts.push(Part::Agents(kind, vec![notice]));
}

impl EntryRenderer<'_> {
    pub(super) fn agent_notices(
        &mut self,
        exchange: &str,
        kind: ContentGroupKind,
        notices: Vec<Notice<'_>>,
    ) -> Result<()> {
        let group = if notices.len() > 1 {
            let id = format!("{exchange}:activity-group:{}:{}", kind.key(), notices[0].id);
            self.literal(&id, &kind.heading(notices.len()), None)?;
            Some((self.blocks.begin_section(2), id))
        } else {
            None
        };
        for notice in notices {
            self.event_row(&notice.id, &notice.heading, notice.detail, notice.action)?;
        }
        if let Some((section, id)) = group {
            self.blocks.finish_section(section, &id, true);
        }
        Ok(())
    }
}
