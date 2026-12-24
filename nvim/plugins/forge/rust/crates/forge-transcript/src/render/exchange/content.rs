use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_exchange::{EntryPart, Exchange, ExchangeNode, ExchangeState};

use crate::action::TranscriptAction;
use crate::blocks;
use crate::error::{Context, Result};
use crate::question::{Clarification, QuestionGroup, QuestionHistory};
use crate::render::{
    ContentGroupKind, EntryRenderer, INITIAL_COMMENTARY, MarkdownRole, activity,
    checks::check_group, commentary_sections, compaction, file_changes, plan, tool,
};
use crate::tool_outcome;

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
        let tail = file_changes::file_change_group(renderer, first.id, &thought.writes.call, interaction)?;
        if thought.writes.current
            && let Some(heading) = renderer.exchange_headings.get_mut(interaction.id.as_str())
        {
            heading.current_file_change = tail;
        }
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
            let detail = tool_outcome::approval_timeout_body(exchange, call)?;
            let heading = tool_outcome::APPROVAL_TIMEOUT_HEADING;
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
            ExchangeNode::TimelineEvent { event } => match event.as_ref() {
                forge_exchange::timeline::TimelineEvent::Check { .. } => {
                    crate::error::bail!("exchange checks must belong to commentary")
                }
                forge_exchange::timeline::TimelineEvent::Session { event } => {
                    renderer.session_event(event)?
                }
            },
            ExchangeNode::SkillRead { .. } | ExchangeNode::InstructionRead { .. } => {
                let kind = read_kind(node).expect("matched a skill or instruction read");
                let count = 1 + following.iter().take_while(|next| {
                    read_kind(next) == Some(kind)
                        && questions.is_none_or(|history| !history.group.contains_key(next.id()))
                }).count();
                let (reads, rest) = current.split_at(count);
                render_reads(renderer, &exchange.id, kind, reads)?;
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
                    let prompt = (message.display() == forge_exchange::turn::MessageDisplay::Response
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
                if matches!(prompt.intent, forge_exchange::InputIntent::Clarification | forge_exchange::InputIntent::Answer)
                    && exchange.node_list.iter().any(|node| matches!(node,
                        ExchangeNode::PlanEvent { event } if matches!(&event.content,
                            forge_plan::PlanEventContent::Lifecycle { lifecycle, .. }
                            if lifecycle.kind == forge_plan::PlanLifecycleKind::QuestionAnswered
                                && lifecycle.answer.as_deref() == Some(prompt.text.as_str())))) {
                    continue;
                }
                // The marker keeps response navigation from treating an input send attempt as a read.
                let unconfirmed =
                    prompt.consumption == forge_exchange::InputConsumption::Unconfirmed;
                let label = match &prompt.intent {
                    forge_exchange::InputIntent::User { content } => match content {
                        forge_exchange::input::UserInputContent::UserText { .. } => None,
                        forge_exchange::input::UserInputContent::StatusChange { .. } => {
                            Some("Change request")
                        }
                        forge_exchange::input::UserInputContent::QuestionResponse {
                            ..
                        } => Some("Question response"),
                        forge_exchange::input::UserInputContent::CheckResult { .. } => {
                            Some("Check result")
                        }
                    },
                    forge_exchange::InputIntent::Clarification => Some("You asked"),
                    forge_exchange::InputIntent::Answer => Some("You answered"),
                };
                let text = if prompt.intent == forge_exchange::InputIntent::Answer {
                    plan::answer_text(&prompt.text)
                } else {
                    prompt.text.clone()
                };

                let id = BlockId(format!("{}:prompt", prompt.id));
                let text = match label {
                    Some(label) => format!("{label}: {text}"),
                    None => text,
                };
                let block = if unconfirmed {
                    blocks::unconfirmed_prompt_with_access(
                        id,
                        &text,
                        prompt.access_label.as_deref(),
                    )?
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
            ExchangeNode::QuestionWithdrawn { .. } => {}
            ExchangeNode::PlanCommentResolution { resolution } => {
                plan::plan_comment_resolution(renderer, resolution)?;
            }
            ExchangeNode::ImplementationReport {
                id,
                reference,
                report,
            } => renderer.implementation_report(id, reference, report.as_deref())?,
            ExchangeNode::VerificationResult { id, result } => {
                crate::rows::verification::render(
                    &mut renderer.blocks,
                    id,
                    result,
                    &renderer.display,
                    &mut renderer.action,
                )?;
            }
            ExchangeNode::ArtifactChange { change } => {
                let label = if change.declaration.is_some() {
                    None
                } else {
                    remaining.iter()
                        .take_while(|node| !matches!(node, ExchangeNode::ArtifactChange { .. }))
                        .find_map(|node| match node {
                            ExchangeNode::PlanEvent { event } => {
                                plan::submitted_artifact_label(event)
                            }
                            _ => None,
                        })
                };
                plan::artifact_change(renderer, change, label.as_deref())?;
            }
        }
    }
    Ok(())
}

fn read_kind(node: &ExchangeNode) -> Option<ContentGroupKind> {
    match node {
        ExchangeNode::SkillRead { .. } => Some(ContentGroupKind::Skills),
        ExchangeNode::InstructionRead { .. } => Some(ContentGroupKind::Instructions),
        _ => None,
    }
}

/// Fold only consecutive reads of the same kind, leaving an individual read directly clickable.
fn render_reads(
    renderer: &mut EntryRenderer<'_>,
    exchange_id: &str,
    kind: ContentGroupKind,
    reads: &[&ExchangeNode],
) -> Result<()> {
    let group = if reads.len() > 1 {
        let id = format!("{exchange_id}:activity-group:{}:{}", kind.key(), reads[0].id());
        renderer.literal(&id, &kind.heading(reads.len()), None)?;
        Some((renderer.blocks.begin_section(2), id))
    } else {
        None
    };
    for node in reads {
        let (label, path) = match node {
            ExchangeNode::InstructionRead { read, .. } => (
                format!("≡ Instruction · {}", instruction_display_path(&read.path)),
                &read.path,
            ),
            ExchangeNode::SkillRead { read, .. } => (format!("≡ Skill · {}", read.name), &read.path),
            _ => unreachable!("read group contains a different node kind"),
        };
        renderer.literal(node.id(), &label, Some(TranscriptAction::File {
            path: path.clone(),
            line: 1,
            column: None,
        }))?;
    }
    if let Some((section, id)) = group {
        renderer.blocks.finish_section(section, &id, true);
    }
    Ok(())
}

fn instruction_display_path(path: &str) -> String {
    use std::path::Path;

    let path = Path::new(path);
    if let Ok(working_directory) = std::env::current_dir()
        && let Ok(relative_path) = path.strip_prefix(&working_directory)
    {
        return relative_path.display().to_string();
    }
    for home_directory in ["HOME", "USERPROFILE"]
        .into_iter()
        .filter_map(std::env::var_os)
        .map(std::path::PathBuf::from)
    {
        if let Ok(relative_path) = path.strip_prefix(home_directory) {
            return format!("~{}{}", std::path::MAIN_SEPARATOR, relative_path.display());
        }
    }
    path.display().to_string()
}

/// Draw a question set, its answers, and the commentary nested under clarifications.
pub(super) fn question_group(
    renderer: &mut EntryRenderer<'_>,
    group: &QuestionGroup<'_>,
    exchange: &Exchange,
) -> Result<()> {
    let cancelled =
        exchange.state() == ExchangeState::Cancelled && !group.resolved;
    let settled = group.resolved || cancelled;
    let answered = group
        .branch
        .iter()
        .filter(|branch| branch.answer.is_some())
        .count();
    let label = if group.withdrawal.is_some() {
        "▸ Questions · Withdrawn".into()
    } else if cancelled {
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
        let status = branch
            .answer
            .as_deref()
            .unwrap_or(if group.withdrawal.is_some() {
                "Withdrawn"
            } else if cancelled {
                "Cancelled"
            } else if group.resolved {
                "Resolved"
            } else {
                "Awaiting answer"
            });
        renderer.literal(
            &id,
            &if group.resolved && branch.answer.is_some() {
                branch.question.question.clone()
            } else {
                format!("▸ {} · {status}", branch.question.question)
            },
            (!cancelled).then(|| TranscriptAction::Question {
                question_set_id: branch.question_set_id.to_owned(),
            }),
        )?;
        let question_section = renderer.blocks.begin_section(2);
        for (index, option) in branch.question.options.iter().enumerate() {
            renderer.literal(
                &format!("{id}:option:{index}"),
                &format!("○ {}: {}", option.label, option.description),
                None,
            )?;
        }
        for (index, clarification) in branch.clarification.iter().enumerate() {
            render_clarification(
                renderer,
                clarification,
                exchange,
                settled || index + 1 < branch.clarification.len(),
            )?;
        }
        if let Some(answer) = &branch.answer {
            let label = if branch.source == forge_protocol::ResolutionSource::Timeout {
                "Automatic timeout"
            } else {
                "You answered"
            };
            let mut block = blocks::literal(
                renderer.blocks.content_width(),
                BlockId(format!("{id}:answer")),
                &format!("● {label}: {answer}"),
                2,
            )?;
            blocks::heading_marker(&mut block, "ForgeHarnessPrompt");
            mark_prompt(&mut block);
            renderer.prompt.push(block.id.clone());
            renderer.blocks.push(block);
        }
        renderer.blocks.finish_section(question_section, &id, settled && !group.resolved);
    }
    for clarification in &group.clarification {
        render_clarification(renderer, clarification, exchange, settled)?;
    }
    if let Some(reason) = group.withdrawal {
        renderer.blocks.markdown(
            &format!("{}:withdrawal", group.id),
            &format!("Clarification withdrawn: {reason}"),
            MarkdownRole::Detail,
        )?;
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

fn render_clarification(
    renderer: &mut EntryRenderer<'_>,
    clarification: &Clarification<'_>,
    exchange: &Exchange,
    closed: bool,
) -> Result<()> {
    let id = format!("{}:prompt", clarification.prompt.id);
    let block = blocks::prompt(
        BlockId(id.clone()),
        &format!("You asked: {}", clarification.prompt.text),
    )?;
    renderer.prompt.push(block.id.clone());
    renderer.blocks.push(block);
    let section = renderer.blocks.begin_section(2);
    let content = exchange.content(&clarification.content, false)?;
    render_content(
        renderer,
        exchange,
        &content,
        None,
        activity::ordered(&exchange.id, &content, &[], &[]),
    )?;
    renderer.blocks.finish_section(section, &id, closed);
    Ok(())
}
