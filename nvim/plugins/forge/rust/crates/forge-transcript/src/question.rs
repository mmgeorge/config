use crate::blocks;
use crate::error::Result;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_exchange::{Exchange, ExchangeNode, question::QuestionMessageKind};
use forge_markdown::markdown::MarkdownRenderer;
use forge_plan::{PlanQuestion, PlanQuestionResponse, PlanQuestionSet};
use std::collections::{HashMap, HashSet};

/// Question sets and the rows nested under them for an exchange.
pub(super) struct QuestionHistory<'exchange> {
    pub(crate) group: HashMap<&'exchange str, QuestionGroup<'exchange>>,
    pub(crate) nested: HashSet<&'exchange str>,
}

/// Owns the presentation branches of one question-set occurrence.
pub(super) struct QuestionGroup<'exchange> {
    pub(crate) id: &'exchange str,
    pub(crate) set: std::borrow::Cow<'exchange, PlanQuestionSet>,
    pub(crate) branch: Vec<QuestionBranch<'exchange>>,
    pub(crate) resolved: bool,
}

/// Keeps a question's decision across picker navigation.
pub(super) struct QuestionBranch<'exchange> {
    pub(crate) question_set_id: String,
    pub(crate) question: std::borrow::Cow<'exchange, PlanQuestion>,
    pub(crate) answer: Option<String>,
}

/// Label a question. An answered question has no status because its answer follows.
pub(crate) fn heading_label(wording: &str, status: Option<&str>) -> String {
    match status {
        Some(status) => format!("▸ {wording} · {status}"),
        None => wording.to_owned(),
    }
}

/// Label an answer the user could choose.
pub(crate) fn option_label(label: &str, description: &str) -> String {
    format!("○ {label}: {description}")
}

/// Render an answer or another discussion message under its question.
pub(crate) fn message_row<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    kind: QuestionMessageKind,
    text: &str,
    indent: usize,
) -> Result<BufferBlock> {
    let text = format!("● {}: {text}", kind.label());
    let mut block = blocks::literal(width, id, &text, indent)?;
    blocks::question_prompt(&mut block);
    Ok(block)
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
    pub(crate) fn scoped(exchange: &'exchange Exchange, nodes: &[&'exchange ExchangeNode]) -> Self {
        let mut history = Self {
            group: HashMap::new(),
            nested: HashSet::new(),
        };
        let mut occurrence = Vec::new();
        for (position, node) in nodes.iter().copied().enumerate() {
            if let ExchangeNode::ExchangeInput { prompt } = node {
                if let Some(group) = QuestionGroup::from_content(&prompt.id, &prompt.content) {
                    occurrence.push((position, group));
                }
                continue;
            }
            let ExchangeNode::QuestionPresented {
                id,
                question: set,
                answer,
            } = node
            else {
                continue;
            };
            let branch = set
                .questions
                .iter()
                .map(|question| QuestionBranch {
                    question_set_id: set.id.clone(),
                    question: std::borrow::Cow::Borrowed(question),
                    answer: answer.as_deref().map(str::to_owned),
                })
                .collect();
            occurrence.push((
                position,
                QuestionGroup {
                    id,
                    set: std::borrow::Cow::Borrowed(set),
                    branch,
                    resolved: answer.is_some(),
                },
            ));
        }
        // Merge adjacent answer categories without moving them across visible activity.
        let mut grouped: Vec<(usize, QuestionGroup<'exchange>)> = Vec::new();
        for (position, mut group) in occurrence {
            if group.answered()
                && let Some((previous_position, previous)) = grouped.last_mut()
                && previous.answered()
                && nodes[*previous_position + 1..position]
                    .iter()
                    .all(|node| history.nested.contains(node.id()) || !exchange.displays_node(node))
            {
                history.nested.insert(group.id);
                previous.branch.append(&mut group.branch);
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
                answer: Some(response_text(&response.value)),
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
            resolved: true,
        })
    }

    /// Identify completed answer groups independently of their submission mechanism.
    fn answered(&self) -> bool {
        self.resolved && self.branch.iter().any(|branch| branch.answer.is_some())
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
