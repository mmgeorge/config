use crate::error::Result;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_markdown::markdown::MarkdownRenderer;
use forge_plan::{
    PlanEventContent, PlanLifecycleKind, PlanQuestion, PlanQuestionResponse, PlanQuestionSet,
};
use forge_exchange::{Exchange, ExchangeInput, ExchangeNode, InputIntent};
use std::collections::{HashMap, HashSet};

/// Question feedback and nested clarification IDs for an exchange.
pub(super) struct QuestionHistory<'exchange> {
    pub group: HashMap<&'exchange str, QuestionGroup<'exchange>>,
    pub nested: HashSet<&'exchange str>,
}

/// Owns the presentation branches of one question-set occurrence.
pub(super) struct QuestionGroup<'exchange> {
    pub id: &'exchange str,
    pub set: std::borrow::Cow<'exchange, PlanQuestionSet>,
    pub branch: Vec<QuestionBranch<'exchange>>,
    pub clarification: Vec<Clarification<'exchange>>,
    pub resolved: bool,
    pub withdrawal: Option<&'exchange str>,
}

/// Keeps a question's decisions and explanations together across picker navigation.
pub(super) struct QuestionBranch<'exchange> {
    pub question_set_id: String,
    pub question: std::borrow::Cow<'exchange, PlanQuestion>,
    pub clarification: Vec<Clarification<'exchange>>,
    pub answer: Option<String>,
    pub source: forge_protocol::ResolutionSource,
}

/// Retains a clarification and provider content until the next interaction boundary.
pub(super) struct Clarification<'exchange> {
    pub prompt: &'exchange ExchangeInput,
    pub content: Vec<&'exchange ExchangeNode>,
}

/// Render the thought summary on a live review answer card.
pub fn answer_thought(entry_id: &str, summary: Option<&str>) -> Result<Option<BufferBlock>> {
    let Some(summary) = summary else {
        return Ok(None);
    };
    let Some(mut rendered) = MarkdownRenderer::styled_sentence(
        BlockId(format!("{entry_id}:thought")),
        summary,
        &WidthProfile::default(),
    )?
    else {
        return Ok(None);
    };
    let row = rendered
        .block
        .text
        .row(0)
        .expect("styled sentence has one row");
    rendered.block.metadata.thought.push(TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: 0,
            column: row.len(),
        },
    });
    Ok(Some(rendered.block))
}

impl<'exchange> QuestionHistory<'exchange> {
    pub fn scoped(
        exchange: &'exchange Exchange,
        nodes: &[&'exchange ExchangeNode],
    ) -> Self {
        let mut history = Self {
            group: HashMap::new(),
            nested: HashSet::new(),
        };
        let mut occurrence = Vec::new();
        for (position, node) in nodes.iter().copied().enumerate() {
            if let ExchangeNode::ExchangeInput { prompt } = node
                && let InputIntent::User { content } = &prompt.intent
            {
                if let Some(group) = QuestionGroup::from_content(&prompt.id, content) {
                    occurrence.push((position, group));
                }
                continue;
            }
            let source = match node {
                ExchangeNode::QuestionPresented {
                    id,
                    question,
                    answer,
                } => Some((id.as_str(), question.as_ref(), answer.as_deref())),
                ExchangeNode::QuestionWithdrawn { id, question, .. }
                    if !nodes[..position].iter().any(|node| match node {
                        ExchangeNode::QuestionPresented { question: prior, .. } => prior.id == question.id,
                        ExchangeNode::PlanEvent { event } => matches!(&event.content,
                            PlanEventContent::Lifecycle { lifecycle, .. }
                            if lifecycle.kind == PlanLifecycleKind::QuestionAsked
                                && lifecycle.question.as_ref().is_some_and(|prior| prior.id == question.id)),
                        _ => false,
                    }) => Some((id.as_str(), question, None)),
                ExchangeNode::PlanEvent { event } => match &event.content {
                    PlanEventContent::Lifecycle { lifecycle, .. }
                        if lifecycle.kind == PlanLifecycleKind::QuestionAsked =>
                    {
                        lifecycle.question.as_ref().map(|question| {
                            (event.id.as_str(), question, lifecycle.answer.as_deref())
                        })
                    }
                    _ => None,
                },
                _ => None,
            };
            if let Some((id, set, answer)) = source {
                let withdrawal = nodes.iter().copied().find_map(|node| match node {
                    ExchangeNode::QuestionWithdrawn {
                        question, reason, ..
                    } if question.id == set.id => Some(reason.as_str()),
                    ExchangeNode::PlanEvent { event } => match &event.content {
                        PlanEventContent::Lifecycle { lifecycle, .. }
                            if lifecycle.kind == PlanLifecycleKind::QuestionWithdrawn
                                && lifecycle
                                    .question
                                    .as_ref()
                                    .is_some_and(|question| question.id == set.id) =>
                        {
                            Some(lifecycle.answer.as_deref().unwrap_or("No decision remains"))
                        }
                        _ => None,
                    },
                    _ => None,
                });
                let mut group = QuestionGroup {
                    id,
                    set: std::borrow::Cow::Borrowed(set),
                    branch: set
                        .questions
                        .iter()
                        .map(|question| QuestionBranch {
                            question_set_id: set.id.clone(),
                            question: std::borrow::Cow::Borrowed(question),
                            clarification: Vec::new(),
                            answer: None,
                            source: forge_protocol::ResolutionSource::User,
                        })
                        .collect(),
                    clarification: Vec::new(),
                    resolved: answer.is_some() || withdrawal.is_some(),
                    withdrawal,
                };
                if let Some(answer) = answer.filter(|_| {
                    withdrawal.is_none() || matches!(node, ExchangeNode::QuestionPresented { .. })
                }) {
                    group.legacy_answer(answer);
                }
                for &node in nodes {
                    if let ExchangeNode::QuestionWithdrawn {
                        question, answer, ..
                    } = node
                        && question.id == set.id
                    {
                        for answer in answer {
                            if let Some(branch) = group.branch.iter_mut().find(|branch| {
                                branch.question.id == answer.question_id && branch.answer.is_none()
                            }) {
                                branch.answer = Some(response_text(&answer.response));
                                branch.source = answer.source;
                            }
                        }
                    }
                }
                occurrence.push((position, group));
            }
        }
        for &node in nodes {
            if let ExchangeNode::QuestionWithdrawn { id, question, .. } = node
                && occurrence
                    .iter()
                    .any(|(_, group)| group.set.id == question.id && group.id != id)
            {
                history.nested.insert(id);
            }
        }
        for (position, node) in nodes.iter().copied().enumerate() {
            let ExchangeNode::ExchangeInput { prompt } = node else {
                continue;
            };
            if matches!(prompt.intent, InputIntent::User { .. }) {
                continue;
            }
            let Some((_, group)) = occurrence.iter_mut().rev().find(|(start, group)| {
                *start < position
                    && prompt
                        .question
                        .as_ref()
                        .is_none_or(|target| target.set_id == group.set.id)
            }) else {
                continue;
            };
            history.nested.insert(node.id());
            if prompt.intent == InputIntent::Answer {
                group.resolved = true;
                group.legacy_answer(&prompt.text);
                if let Some(target) = &prompt.question {
                    for answer in &target.answer {
                        if let Some(branch) = group
                            .branch
                            .iter_mut()
                            .find(|branch| branch.question.id == answer.question_id)
                        {
                            branch.answer = Some(response_text(&answer.response));
                            branch.source = answer.source;
                        }
                    }
                }
                continue;
            }
            let content = nodes[position + 1..]
                .iter()
                .copied()
                .take_while(|node| {
                    matches!(
                        node,
                        ExchangeNode::TurnContent { .. }
                            | ExchangeNode::TimelineEvent { .. }
                            | ExchangeNode::ArtifactChange { .. }
                            | ExchangeNode::SkillRead { .. }
                            | ExchangeNode::InstructionRead { .. }
                            | ExchangeNode::Compaction { .. }
                    )
                })
                .collect::<Vec<_>>();
            history.nested.extend(content.iter().map(|node| node.id()));
            let clarification = Clarification { prompt, content };
            let target = prompt
                .question
                .as_ref()
                .and_then(|target| target.question_id.as_deref());
            let branch = if let Some(target) = target {
                group
                    .branch
                    .iter_mut()
                    .find(|branch| branch.question.id == target)
            } else if group.branch.len() == 1 {
                group.branch.first_mut()
            } else {
                None
            };
            if let Some(branch) = branch {
                branch.clarification.push(clarification);
            } else {
                // Records without question identity remain at set scope.
                group.clarification.push(clarification);
            }
        }
        for &node in nodes {
            if let ExchangeNode::PlanEvent { event } = node
                && let PlanEventContent::Lifecycle { lifecycle, .. } = &event.content
                && matches!(
                    lifecycle.kind,
                    PlanLifecycleKind::QuestionAnswered | PlanLifecycleKind::QuestionWithdrawn
                )
                && let Some((_, group)) = occurrence.iter_mut().rev().find(|(_, group)| {
                    lifecycle
                        .question
                        .as_ref()
                        .is_some_and(|question| question.id == group.set.id)
                })
            {
                group.resolved = true;
                if lifecycle.kind == PlanLifecycleKind::QuestionAnswered
                    && let Some(answer) = &lifecycle.answer
                {
                    group.legacy_answer(answer);
                }
                history.nested.insert(node.id());
            }
        }
        if let Some(elicitation) = exchange.elicitation()
            && let Some((_, group)) = occurrence
                .iter_mut()
                .rev()
                .find(|(_, group)| group.set.id == elicitation.question_set.id)
        {
            for branch in group.branch.iter_mut().filter(|_| !group.resolved) {
                branch.source = elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == branch.question.id)
                    .map_or(forge_protocol::ResolutionSource::User, |answer| {
                        answer.source
                    });
                branch.answer = elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == branch.question.id)
                    .map(|answer| response_text(&answer.response));
            }
        }
        // Merge adjacent answer categories without moving them across visible activity.
        let mut grouped: Vec<(usize, QuestionGroup<'exchange>)> = Vec::new();
        for (position, mut group) in occurrence {
            if group.answered()
                && let Some((previous_position, previous)) = grouped.last_mut()
                && previous.answered()
                && nodes[*previous_position + 1..position].iter().all(|node| {
                    history.nested.contains(node.id()) || !exchange.displays_node(node)
                })
            {
                history.nested.insert(group.id);
                previous.branch.append(&mut group.branch);
                previous.clarification.append(&mut group.clarification);
                *previous_position = position;
            } else {
                grouped.push((position, group));
            }
        }
        history.group = grouped
            .into_iter()
            .map(|(_, group)| (group.id, group))
            .collect();
        history
    }
}

impl<'content> QuestionGroup<'content> {
    pub(super) fn from_content(
        id: &'content str,
        content: &'content forge_exchange::input::UserInputContent,
    ) -> Option<Self> {
        let forge_exchange::input::UserInputContent::QuestionResponse { responses } = content
        else {
            return None;
        };
        if !responses.iter().all(|response| {
            matches!(
                response.reply.response,
                forge_provider_api::QuestionReplyResponse::Answer { .. }
            )
        }) {
            return None;
        }
        let branch = responses
            .iter()
            .map(|response| QuestionBranch {
                question_set_id: response.reply.question_id.clone(),
                question: std::borrow::Cow::Borrowed(&response.question),
                clarification: Vec::new(),
                answer: Some(response_text(&response.value)),
                source: forge_protocol::ResolutionSource::User,
            })
            .collect::<Vec<_>>();
        let first = branch.first()?;
        Some(Self {
            id,
            set: std::borrow::Cow::Owned(PlanQuestionSet {
                id: first.question_set_id.clone(),
                questions: branch
                    .iter()
                    .map(|branch| branch.question.as_ref().clone())
                    .collect(),
            }),
            branch,
            clarification: Vec::new(),
            resolved: true,
            withdrawal: None,
        })
    }

    /// Identify completed answer groups independently of their submission mechanism.
    fn answered(&self) -> bool {
        self.resolved
            && self.withdrawal.is_none()
            && self.branch.iter().any(|branch| branch.answer.is_some())
    }

    fn legacy_answer(&mut self, answer: &str) {
        for branch in &mut self.branch {
            let prefix = format!("{}:", branch.question.header);
            if let Some(answer) = answer
                .lines()
                .map(|line| line.trim().trim_start_matches("- "))
                .find_map(|line| line.strip_prefix(&prefix))
            {
                branch.answer = Some(answer.trim().to_owned());
            }
        }
        if self.branch.len() == 1 && self.branch[0].answer.is_none() {
            self.branch[0].answer = Some(
                answer
                    .trim()
                    .strip_prefix("Planning feedback:")
                    .unwrap_or(answer)
                    .trim()
                    .trim_start_matches("- ")
                    .to_owned(),
            );
        }
    }
}

pub(super) fn response_text(response: &PlanQuestionResponse) -> String {
    match response {
        PlanQuestionResponse::Selected { option, feedback } => feedback.as_ref().map_or_else(
            || option.clone(),
            |feedback| format!("{option} — {feedback}"),
        ),
        PlanQuestionResponse::Other { text } => text.clone(),
        PlanQuestionResponse::Skipped => "Skipped".into(),
    }
}
