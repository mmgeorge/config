use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_exchange::{EntryPart, Exchange, ExchangeNode, ExchangeState};

use crate::action::TranscriptAction;
use crate::blocks;
use crate::error::{Context, Result};
use crate::question::{self, QuestionGroup, QuestionHistory};
use crate::render::{
    ContentGroupKind, EntryRenderer, INITIAL_COMMENTARY, MarkdownRole, activity,
    checks::check_group, commentary_sections, compaction, file_changes, plan, tool,
};
use forge_exchange::{notice_text, question::QuestionMessageKind};

/// Draw commentary, its grouped tools, and the event rows between commentary folds.
pub(super) fn render_content<'exchange>(
    renderer: &mut EntryRenderer<'_>,
    exchange: &'exchange Exchange,
    content: &forge_exchange::ExchangeContentView<'exchange>,
    questions: Option<&QuestionHistory<'exchange>>,
    parts: Vec<activity::Part<'_, 'exchange>>,
) -> Result<()> {
    use activity::Part;
    let mut sections = commentary_sections(parts.iter().map(|part| part.activity(content)))
        .into_iter()
        .peekable();
    let mut active = None;
    let mut pending = Vec::new();
    for (position, part) in parts.into_iter().enumerate() {
        match part {
            Part::Agents(kind, notices) => {
                content_nodes(renderer, exchange, &pending, questions)?;
                pending.clear();
                renderer.agent_notices(&exchange.id, kind, notices)?;
            }
            Part::Exchange(EntryPart::Event(nodes)) => pending.extend_from_slice(nodes),
            Part::Exchange(EntryPart::Commentary(index)) => {
                content_nodes(renderer, exchange, &pending, questions)?;
                pending.clear();
                let thought = &content.commentary[*index];
                if let Some(message) = thought.message {
                    renderer.blocks.markdown(
                        &thought.id,
                        message.text(),
                        MarkdownRole::Commentary,
                    )?;
                } else if thought.initial_heading {
                    renderer.blocks.markdown(
                        &thought.id,
                        INITIAL_COMMENTARY,
                        MarkdownRole::Commentary,
                    )?;
                }
                if sections
                    .peek()
                    .is_some_and(|span| *span.start() == position)
                {
                    active = Some((renderer.blocks.begin_section(2), &thought.id, false));
                }
                if let Some((_, _, live)) = &mut active {
                    *live = thought.tools.live || thought.writes.live;
                }
                commentary_activity(renderer, exchange, thought)?;
            }
        }
        if sections.next_if(|span| *span.end() == position).is_some()
            && let Some((fold, id, live)) = active.take()
        {
            content_nodes(renderer, exchange, &pending, questions)?;
            pending.clear();
            if live && let Some(heading) = renderer.exchange_headings.get_mut(exchange.id.as_str())
            {
                heading.clock_sensitive_fold = true;
            }
            let node = renderer.blocks.finish_section(fold, id, !live);
            node.kind = NodeKind::Thought;
            node.lifecycle = if live {
                NodeLifecycle::Live
            } else {
                NodeLifecycle::Settled
            };
        }
    }
    content_nodes(renderer, exchange, &pending, questions)
}

fn commentary_activity<'exchange>(
    renderer: &mut EntryRenderer<'_>,
    interaction: &'exchange Exchange,
    thought: &forge_exchange::CommentaryView<'exchange>,
) -> Result<()> {
    tool::render_group(renderer, &thought.tools, interaction)?;
    approval_timeouts(renderer, &thought.tools, interaction)?;
    if let Some(first) = thought.writes.call.first() {
        file_changes::file_change_group(renderer, first.id, &thought.writes.call, interaction)?;
    }
    check_group(
        renderer,
        &format!("{}:results", thought.id),
        thought.checks.iter().copied(),
    )
}

/// Record each approval that expired for a call in this group directly beneath the group.
///
/// The expiry belongs with the request that asked for it. A continuation turn, when one
/// follows, opens later with the same notice; when the turn completed normally there is no
/// continuation, and this row is the transcript's only record of the expiry.
fn approval_timeouts(
    renderer: &mut EntryRenderer<'_>,
    group: &forge_exchange::ThoughtGroup<'_>,
    exchange: &Exchange,
) -> Result<()> {
    for call in &group.call {
        for event in &exchange.approval_resolution {
            let forge_exchange::approval::PermissionApprovalEvent::Resolved(resolution) = event
            else {
                continue;
            };
            let forge_exchange::approval::ApprovalScope::Item {
                thread_id,
                turn_id,
                item_id,
            } = &resolution.scope
            else {
                continue;
            };
            if thread_id != &call.turn.provider().thread_id
                || turn_id != &call.turn.provider().turn_id
                || item_id.as_str() != call.tool.id
                || !resolution.targets.iter().any(|target| {
                    matches!(
                        target.decision,
                        forge_exchange::approval::PermissionDecision::TimedOut
                    )
                })
            {
                continue;
            }
            let identity = format!("{}:approval-timeout", resolution.request_id.as_str());
            let detail = notice_text::approval_timeout_body(exchange, call)?;
            let heading = notice_text::APPROVAL_TIMEOUT_HEADING;
            // An event row with a body folds closed on its own, as task notices do.
            renderer.literal(&identity, &format!("{heading}\n{detail}"), None)?;
        }
    }
    Ok(())
}

/// Draw exchange nodes in order, including grouped read and question rows.
pub(super) fn content_nodes<'exchange>(
    renderer: &mut EntryRenderer<'_>,
    exchange: &'exchange Exchange,
    visible: &[&'exchange ExchangeNode],
    questions: Option<&QuestionHistory<'exchange>>,
) -> Result<()> {
    let mut remaining = visible;
    while let Some((node, following)) = remaining.split_first() {
        let current = remaining;
        remaining = following;
        if let Some(group) = questions.and_then(|history| history.group.get(node.id())) {
            question_group(renderer, group, exchange)?;
            continue;
        }
        match node {
            ExchangeNode::SessionEvent { event } => renderer.session_event(event)?,
            ExchangeNode::InstructionRead { .. } => {
                let count = 1 + following
                    .iter()
                    .take_while(|next| {
                        matches!(next, ExchangeNode::InstructionRead { .. })
                            && questions
                                .is_none_or(|history| !history.group.contains_key(next.id()))
                    })
                    .count();
                let (reads, rest) = current.split_at(count);
                render_reads(renderer, &exchange.id, reads)?;
                remaining = rest;
            }
            ExchangeNode::AgentInteraction {
                id, interaction, ..
            } => renderer.event_row(
                id,
                interaction.summary.as_str(),
                interaction.detail.as_deref().unwrap_or_default(),
                None,
            )?,
            ExchangeNode::Compaction { id, compaction } => compaction::render(
                renderer,
                id,
                compaction,
                exchange.turn_restarted_after(compaction),
            )?,
            ExchangeNode::TurnContent {
                item: forge_exchange::turn::TurnItem::Message { .. },
                ..
            } => {
                let message = exchange
                    .message_for_node(node)
                    .context("response references a missing provider message")?;
                if message.kind() == forge_exchange::turn::MessageKind::User {
                    renderer.native_user_message(node.id(), message.text())?;
                } else {
                    let prompt = (message.display()
                        == forge_exchange::turn::MessageDisplay::Response
                        && message.state() != forge_exchange::turn::MessageState::Streaming)
                        .then_some(exchange.prompt.as_str());
                    renderer.markdown_reply(
                        node.id(),
                        message.text(),
                        MarkdownRole::activity(message, questions.is_some()),
                        prompt,
                    )?;
                }
            }
            ExchangeNode::TurnContent { .. } => {
                crate::error::bail!("tool content requires a preceding commentary")
            }
            ExchangeNode::PlanEvent { event } => {
                plan::plan_event(renderer, event)?;
            }
            ExchangeNode::ExchangeInput { prompt } => {
                // The marker keeps response navigation from treating an input send attempt as a read.
                let unconfirmed =
                    prompt.consumption == forge_exchange::InputConsumption::Unconfirmed;
                let label = match &prompt.content {
                    forge_exchange::input::UserInputContent::UserText { .. } => None,
                    forge_exchange::input::UserInputContent::StatusChange { .. } => {
                        Some("Change request")
                    }
                    forge_exchange::input::UserInputContent::QuestionResponse { .. } => {
                        Some("Question response")
                    }
                    forge_exchange::input::UserInputContent::CheckResult { .. } => {
                        Some("Check result")
                    }
                };

                let id = BlockId(format!("{}:prompt", prompt.id));
                let text = match label {
                    Some(label) => format!("{label}: {}", prompt.text),
                    None => prompt.text.clone(),
                };
                let block = if unconfirmed {
                    blocks::unconfirmed_prompt(id, &text, prompt.access_label.as_deref())?
                } else {
                    blocks::prompt_with_access(id, &text, prompt.access_label.as_deref())?
                };
                renderer.prompt.push(block.id.clone());
                renderer.blocks.push(block);
            }
            ExchangeNode::QuestionPresented {
                id,
                question,
                answer,
            } => {
                renderer.question(id, question, answer.as_deref())?;
            }
            ExchangeNode::PlanCommentResolution { resolution } => {
                plan::plan_comment_resolution(renderer, resolution)?;
            }
            ExchangeNode::ImplementationReport {
                id,
                reference,
                report,
            } => renderer.implementation_report(id, reference, report.as_deref())?,
            ExchangeNode::ArtifactChange { change } => {
                plan::artifact_change(renderer, change)?;
            }
        }
    }
    Ok(())
}

/// Fold consecutive instruction reads, leaving an individual read directly clickable.
fn render_reads(
    renderer: &mut EntryRenderer<'_>,
    exchange_id: &str,
    reads: &[&ExchangeNode],
) -> Result<()> {
    let group = if reads.len() > 1 {
        let kind = ContentGroupKind::Instructions;
        let id = format!(
            "{exchange_id}:activity-group:{}:{}",
            kind.key(),
            reads[0].id()
        );
        renderer.literal(&id, &kind.heading(reads.len()), None)?;
        Some((renderer.blocks.begin_section(2), id))
    } else {
        None
    };
    for node in reads {
        let ExchangeNode::InstructionRead { read, .. } = node else {
            unreachable!("read group contains a different node kind");
        };
        renderer.literal(
            node.id(),
            &crate::rows::activity::instruction_label(&read.path),
            Some(TranscriptAction::File {
                path: read.path.clone(),
                line: 1,
                column: None,
            }),
        )?;
    }
    if let Some((section, id)) = group {
        renderer.blocks.finish_section(section, &id, true);
    }
    Ok(())
}

/// Draw a question set and its answers.
pub(super) fn question_group(
    renderer: &mut EntryRenderer<'_>,
    group: &QuestionGroup<'_>,
    exchange: &Exchange,
) -> Result<()> {
    let cancelled = exchange.state() == ExchangeState::Cancelled && !group.resolved;
    let settled = group.resolved || cancelled;
    let answered = group
        .branch
        .iter()
        .filter(|branch| branch.answer.is_some())
        .count();
    let label = if cancelled {
        format!(
            "▸ Questions · Cancelled · {answered}/{} answered",
            group.branch.len()
        )
    } else if group.resolved && answered > 0 {
        format!(
            "▸ Answered {answered} {}",
            if answered == 1 {
                "question"
            } else {
                "questions"
            }
        )
    } else {
        format!("▸ Questions · {answered}/{} answered", group.branch.len())
    };
    renderer.literal(
        group.id,
        &label,
        (!cancelled).then(|| TranscriptAction::Question {
            question_set_id: group.set.id.clone(),
        }),
    )?;
    if group.resolved && answered > 0 {
        let heading = renderer
            .blocks
            .last_mut()
            .expect("question heading was just rendered");
        if let Some(marker) = heading
            .metadata
            .layout
            .as_mut()
            .and_then(|layout| layout.marker.as_mut())
        {
            marker.capture = "ForgeHarnessPrompt".into();
        }
        mark_prompt(heading);
        renderer.prompt.push(heading.id.clone());
    }
    let section = renderer.blocks.begin_section(2);
    for branch in &group.branch {
        let id = format!("{}:question:{}", group.id, branch.question.id);
        let status = branch.answer.as_deref().unwrap_or(if cancelled {
            "Cancelled"
        } else if group.resolved {
            "Resolved"
        } else {
            "Awaiting answer"
        });
        let status = (!group.resolved || branch.answer.is_none()).then_some(status);
        renderer.literal(
            &id,
            &question::heading_label(&branch.question.question, status),
            (!cancelled).then(|| TranscriptAction::Question {
                question_set_id: branch.question_set_id.to_owned(),
            }),
        )?;
        let question_section = renderer.blocks.begin_section(2);
        for (index, option) in branch.question.options.iter().enumerate() {
            renderer.literal(
                &format!("{id}:option:{index}"),
                &question::option_label(&option.label, &option.description),
                None,
            )?;
        }
        if let Some(answer) = &branch.answer {
            let block = question::message_row(
                renderer.blocks.content_width(),
                BlockId(format!("{id}:answer")),
                QuestionMessageKind::Answer,
                answer,
                2,
            )?;
            renderer.prompt.push(block.id.clone());
            renderer.blocks.push(block);
        }
        renderer
            .blocks
            .finish_section(question_section, &id, settled && !group.resolved);
    }
    renderer.blocks.finish_section(section, group.id, settled);
    Ok(())
}

fn mark_prompt(block: &mut BufferBlock) {
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeHarnessPrompt".into(),
        priority: 100,
    });
}
