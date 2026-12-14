use crate::error::{Context, Result};
pub(super) use forge_transcript::layout::{materialize, nest_retained};

use crate::exchange::{ConversationSection, EntryPart, ExchangeContentView, ExchangeNode};
use crate::timeline::{SessionEventKind, TimelineEvent};
use crate::turn::{MessageDelivery, TurnItem};
use std::collections::HashMap;

use super::question::QuestionHistory;

pub(super) struct ExchangeLayout<'exchange> {
    pub questions: QuestionHistory<'exchange>,
    pub opening: Vec<&'exchange ExchangeNode>,
    pub conclusion: Vec<&'exchange ExchangeNode>,
    pub results: Vec<&'exchange ExchangeNode>,
    pub thinking: ExchangeContentView<'exchange>,
    pub checks: Vec<&'exchange crate::checks::CheckRun>,
    pub output: Option<(&'exchange ExchangeNode, &'exchange crate::turn::Message)>,
    /// Current commentary and subsequent activity displayed outside Thinking.
    pub live: Vec<EntryPart<'exchange>>,
    /// User steering that a settled exchange draws below its folded heading.
    pub steering: Vec<&'exchange ExchangeNode>,
}

/// Keep partial messages visible while the provider is producing output.
pub(super) fn streams_output(section: ConversationSection<'_>) -> bool {
    section.state() == crate::exchange::ExchangeState::Running && section.collection().is_none()
}

/// Style the selected output without using its classification to decide visibility.
pub(super) fn output_role(
    section: ConversationSection<'_>,
    node: &ExchangeNode,
    message: &crate::turn::Message,
) -> super::projection::MarkdownRole {
    use super::projection::MarkdownRole;
    match message.delivery() {
        MessageDelivery::Unknown => MarkdownRole::Message,
        MessageDelivery::Commentary => MarkdownRole::Commentary,
        MessageDelivery::Final
            if section.awaits_check_result(node, message)
                || section.response_continues_with_checks(node) =>
        {
            MarkdownRole::Commentary
        }
        MessageDelivery::Final => MarkdownRole::Response,
    }
}

impl<'exchange> ExchangeLayout<'exchange> {
    /// Places review admission first, generated results before the outer response, and an
    /// execution's completion or failure after it. An execution transition recorded after the
    /// response's turn ended, such as a revision the user accepted between two turns, is not a
    /// result of that turn and keeps its place after the response.
    /// Question clarifications retain their branch ownership. Missing turn or message references fail.
    pub fn new(
        section: ConversationSection<'exchange>,
        depth: usize,
        steering_output: &HashMap<String, Option<String>>,
    ) -> Result<Self> {
        let exchange = section.exchange;
        let nodes = section.nodes().collect::<Vec<_>>();
        let questions = QuestionHistory::scoped(section, &nodes);
        let mut opening = Vec::new();
        let mut results = Vec::new();
        let mut conclusion = Vec::new();
        // Steering awaiting consumption and consumption anchors have no transcript position yet,
        // so they cannot mark where a response begins.
        let nodes = nodes
            .into_iter()
            .filter(|node| !questions.nested.contains(node.id()) && exchange.displays_node(node))
            .collect::<Vec<_>>();
        let answer = section.response_where(|node| {
            !questions.nested.contains(node.id()) && exchange.displays_node(node)
        });
        let streaming = depth == 0 && streams_output(section);
        let output = if streaming {
            nodes.iter().rev().find_map(|&node| {
                let message = exchange.message_for_node(node)?;
                (message.kind().is_assistant_prose() && message.has_visible_text)
                    .then_some((node, message))
            })
        } else {
            answer
        };
        let output_id = output.map(|(node, _)| node.id());
        let response = answer.map(|(node, _)| node.id());
        // Resolve tool and check ownership before lifting their anchors out of Thinking.
        let mut thinking = section.content(&nodes, true)?;
        let mut activity = nodes;
        // Results move ahead of the response of the turn that produced them, including
        // a plan submission recorded after that response. Once a later turn starts in
        // the same exchange (a continued plan revision, or a restart after interruption),
        // its results stay in source order after the earlier response instead.
        let mut first_response_turn = None;
        let mut later_turn_start = activity.len();
        for (position, node) in activity.iter().enumerate() {
            let ExchangeNode::TurnContent { turn_id, .. } = node else {
                continue;
            };
            match first_response_turn {
                None if is_response_boundary(&section, node, response)? => {
                    first_response_turn = Some(turn_id.as_str());
                }
                Some(response_turn) if response_turn != turn_id.as_str() => {
                    later_turn_start = position;
                    break;
                }
                _ => {}
            }
        }
        let response_completed_at_ms = first_response_turn.and_then(|response_turn| {
            exchange
                .turn_by_id(response_turn)
                .and_then(crate::turn::Turn::completed_at_ms)
        });
        let recorded_after_response = |event: &crate::plan::ExchangePlanEvent| {
            event
                .occurred_at_ms
                .zip(response_completed_at_ms)
                .is_some_and(|(occurred_at_ms, completed_at_ms)| occurred_at_ms > completed_at_ms)
        };
        let mut position = 0;
        activity.retain(|node| {
            let before_response = position < later_turn_start;
            position += 1;
            match node {
                ExchangeNode::PlanEvent { event } => match &event.content {
                    crate::plan::PlanEventContent::Lifecycle { lifecycle, .. }
                        if event.node_count == 0
                            && matches!(
                                lifecycle.kind,
                                crate::plan::PlanLifecycleKind::Accepted
                                    | crate::plan::PlanLifecycleKind::ChangesRequested
                            ) =>
                    {
                        opening.push(*node);
                        false
                    }
                    crate::plan::PlanEventContent::Lifecycle { lifecycle, .. }
                        if before_response
                            && matches!(
                                lifecycle.kind,
                                crate::plan::PlanLifecycleKind::Created
                                    | crate::plan::PlanLifecycleKind::RevisionCreated
                            ) =>
                    {
                        results.push(*node);
                        false
                    }
                    crate::plan::PlanEventContent::Execution {
                        event:
                            crate::plan::PlanExecutionLifecycleEvent::Completed { .. }
                            | crate::plan::PlanExecutionLifecycleEvent::Failed { .. },
                    } => {
                        conclusion.push(*node);
                        false
                    }
                    crate::plan::PlanEventContent::Execution { .. }
                    | crate::plan::PlanEventContent::Resolution { .. }
                        if before_response && !recorded_after_response(event) =>
                    {
                        results.push(*node);
                        false
                    }
                    _ => true,
                },
                ExchangeNode::TimelineEvent { event }
                    if matches!(
                        event.as_ref(),
                        TimelineEvent::Session { event }
                            if matches!(event.detail, SessionEventKind::TaskFinished { .. })
                    ) =>
                {
                    conclusion.push(*node);
                    false
                }
                ExchangeNode::ArtifactChange { .. }
                | ExchangeNode::ImplementationReport { .. }
                | ExchangeNode::VerificationResult { .. }
                    if before_response =>
                {
                    results.push(*node);
                    false
                }
                _ => true,
            }
        });
        // Host results can follow their turn's answer. Provider prose belongs to Thinking
        // or the response slot even when a provider publishes it out of order.
        let answer_position = answer
            .and_then(|(answer, _)| activity.iter().position(|node| node.id() == answer.id()));
        if let Some(position) = answer_position {
            let mut later = activity.split_off(position + 1);
            let mut later_results = Vec::new();
            later.retain(|node| {
                if matches!(
                    node,
                    ExchangeNode::PlanEvent { .. }
                        | ExchangeNode::ArtifactChange { .. }
                        | ExchangeNode::ImplementationReport { .. }
                        | ExchangeNode::VerificationResult { .. }
                ) {
                    later_results.push(*node);
                    false
                } else {
                    true
                }
            });
            activity.extend(later);
            later_results.append(&mut conclusion);
            conclusion = later_results;
        }
        // Keep confirmed native steers in Thought. An input without a confirmed read has no
        // position in the provider's activity, so settling still exposes its text separately.
        let steering = if section.is_finished() {
            let (steering, remaining) = activity.into_iter().partition(|node| {
                matches!(node, ExchangeNode::ExchangeInput { prompt } if ((prompt.submission_id.is_none()
                    && prompt.saved_steer_id.is_none())
                    || !prompt.consumption.is_consumed()) && matches!(
                    &prompt.intent,
                    crate::exchange::InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. }
                    }
                ))
            });
            activity = remaining;
            steering
        } else {
            Vec::new()
        };
        let activity_ids: std::collections::HashSet<_> =
            activity.iter().map(|node| node.id()).collect();
        thinking.part.retain_mut(|part| match part {
            EntryPart::Event(nodes) => {
                nodes.retain(|node| activity_ids.contains(node.id()));
                !nodes.is_empty()
            }
            EntryPart::Commentary(_) => true,
        });
        let turns = section.turns();
        let result_turns = first_response_turn
            .and_then(|id| turns.iter().position(|turn| turn.id() == id))
            .map_or(turns.as_slice(), |index| &turns[..=index]);
        let checks = thinking.take_checks(result_turns.iter().copied());
        let live = output_activity(&mut thinking, output_id, streaming, steering_output);
        Ok(Self {
            questions,
            opening,
            results,
            conclusion,
            thinking,
            checks,
            output,
            live,
            steering,
        })
    }
}

/// Separate the current output and its trailing siblings from folded Thinking.
fn output_activity<'exchange>(
    content: &mut ExchangeContentView<'exchange>,
    output: Option<&str>,
    streaming: bool,
    steering_output: &HashMap<String, Option<String>>,
) -> Vec<EntryPart<'exchange>> {
    use super::projection::ActivityPart;

    let Some(id) = output else {
        // A confirmed steer can arrive before the first assistant message.
        return if streaming {
            content
                .part
                .extract_if(.., |part| user_steer(part).is_some())
                .collect()
        } else {
            Vec::new()
        };
    };
    let Some(start) = content.part.iter().rposition(|part| match part {
        EntryPart::Commentary(index) => content.commentary[*index].id == id,
        EntryPart::Event(nodes) => nodes.iter().any(|node| node.id() == id),
    }) else {
        return Vec::new();
    };
    // Answers render separately. Commentary uses the same builder as its tools and edits.
    if matches!(content.part[start], EntryPart::Event(_)) {
        content.part.remove(start);
    }
    if !streaming {
        return Vec::new();
    }
    let count = content.part[start..]
        .iter()
        .take_while(|part| {
            !matches!(
                ActivityPart::resident(content, part),
                ActivityPart::Boundary
            )
        })
        .count();
    // A late receipt can move a steer past newer output in provider order. Keep it
    // inside Thinking when the assistant has already replaced the original message.
    content
        .part
        .extract_if(start..start + count, |part| {
            user_steer(part)
                .and_then(|input| steering_output.get(input))
                .is_none_or(|previous| previous.as_deref() == Some(id))
        })
        .collect()
}

/// Get the input identity of a user steer without selecting question replies or host input.
fn user_steer<'source>(part: &EntryPart<'source>) -> Option<&'source str> {
    let EntryPart::Event(nodes) = part else {
        return None;
    };
    nodes.iter().find_map(|node| match node {
        ExchangeNode::ExchangeInput { prompt }
            if matches!(
                prompt.intent,
                crate::exchange::InputIntent::User {
                    content: crate::input::UserInputContent::UserText { .. }
                }
            ) =>
        {
            Some(prompt.id.as_str())
        }
        _ => None,
    })
}

/// Preserve placement of results relative to the turn that produced them, even when
/// a subsequent answer changes which message gets the response marker.
fn is_response_boundary(
    section: &ConversationSection<'_>,
    node: &ExchangeNode,
    response: Option<&str>,
) -> Result<bool> {
    if response == Some(node.id()) {
        return Ok(true);
    }
    let ExchangeNode::TurnContent {
        turn_id,
        item: TurnItem::Message { id },
        ..
    } = node
    else {
        return Ok(false);
    };
    let turn = section
        .exchange
        .turn_by_id(turn_id)
        .context("timeline content references a missing provider turn")?;
    let message = turn
        .message(id)
        .context("timeline content references a missing message")?;
    Ok(message.has_visible_text
        && matches!(
            message.delivery(),
            MessageDelivery::Final | MessageDelivery::Unknown
        )
        && !section.awaits_check_result(node, message)
        && !section.response_continues_with_checks(node))
}
