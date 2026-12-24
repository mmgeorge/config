//! Place question rows and count decisions for exchange display.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::Arc;

use crate::error::{Result, ensure};
use crate::session::{Exchange, ExchangeNode};

use super::{
    QuestionMessageKind, QuestionRecord, QuestionRequirement, QuestionResolution, QuestionSnapshot,
    answer_text,
};

/// The authoritative question rows at stored-node boundaries within one exchange.
pub(crate) struct QuestionRows {
    by_boundary: BTreeMap<usize, Vec<ExchangeNode>>,
}

impl QuestionRows {
    /// Keep the session's latest answers and withdrawals when a provider snapshot changes.
    /// A question whose asking node disappeared belongs at the end of the new source.
    pub(crate) fn from_current(
        current: &Exchange,
        replacement: &Exchange,
    ) -> Self {
        let mut by_boundary = BTreeMap::<_, Vec<_>>::new();
        let positions = current.question_row_positions();
        if positions.len() == 0 {
            return Self { by_boundary };
        }
        let boundaries: HashMap<_, _> = replacement.node_list.iter()
            .filter(|node| !node.is_derived())
            .enumerate()
            .map(|(index, node)| (node.id(), index + 1))
            .collect();
        for position in positions {
            let boundary = match current.source_boundary(position) {
                0 => 0,
                count => current.source_node(count - 1)
                    .and_then(|node| boundaries.get(node.id()).copied())
                    .unwrap_or_else(|| replacement.source_node_count()),
            };
            by_boundary.entry(boundary).or_default().push(current.node_list[position].clone());
        }
        Self { by_boundary }
    }

    /// Prepare the current records of one exchange at their asking or trailing anchor.
    pub(crate) fn for_exchange(
        exchange: &Exchange,
        questions: &[QuestionRecord],
    ) -> Result<Option<Self>> {
        if questions.is_empty() {
            return Ok(None);
        }
        ensure!(
            questions
                .iter()
                .all(|question| question.exchange_id == exchange.id),
            "question rows belong to a different exchange"
        );
        Self::prepare(exchange, questions, &exchange.question_replies().collect()).map(Some)
    }

    fn prepare<'record>(
        exchange: &Exchange,
        questions: impl IntoIterator<Item = &'record QuestionRecord>,
        replies: &HashSet<(&str, &str)>,
    ) -> Result<Self> {
        let mut operations = HashMap::new();
        let boundaries: Vec<_> = exchange.question_call_boundaries().collect();
        let mut by_boundary = BTreeMap::<_, Vec<_>>::new();
        let mut trailing = Vec::new();
        for question in questions {
            let operation = question
                .id
                .as_str()
                .rsplit_once(':')
                .map_or(question.id.as_str(), |(operation, _)| operation);
            let next = operations.len();
            let ordinal = *operations.entry(operation).or_insert(next);
            if let QuestionResolution::Answered { message_id, .. } = &question.resolution
                && replies.contains(&(question.id.as_str(), message_id.as_str()))
            {
                continue;
            }
            let row = question_row(question)?;
            if let Some(&boundary) = boundaries.get(ordinal) {
                by_boundary.entry(boundary).or_default().push(row);
            } else {
                trailing.push(row);
            }
        }
        if !trailing.is_empty() {
            by_boundary
                .entry(exchange.source_node_count())
                .or_default()
                .extend(trailing);
        }
        Ok(Self { by_boundary })
    }

    /// Keep a shared exchange in place when a refresh repeats the current questions.
    pub(crate) fn apply_shared(self, exchange: &mut Arc<Exchange>) -> bool {
        if self.rows_match(exchange, same_question_row) {
            return false;
        }
        self.apply(Arc::make_mut(exchange))
    }

    /// Update answers in place. Add, withdraw or move questions with one ordered merge.
    pub(crate) fn apply(mut self, exchange: &mut Exchange) -> bool {
        if self.rows_match(exchange, |previous, row| previous.id() == row.id()) {
            let mut changed = false;
            exchange.update_question_rows(
                self.by_boundary.into_values().flatten(),
                |previous, row| {
                    if !same_question_row(previous, &row) {
                        *previous = row;
                        changed = true;
                    }
                },
            );
            return changed;
        }

        let previous_count = exchange.question_row_positions().len();
        let row_count = self.by_boundary.values().map(Vec::len).sum::<usize>();
        let mut nodes = Vec::with_capacity(exchange.node_list.len() - previous_count + row_count);
        let mut boundary = 0;
        for node in std::mem::take(&mut exchange.node_list) {
            if node.is_question_row() {
                continue;
            }
            if !node.is_derived() {
                nodes.extend(self.by_boundary.remove(&boundary).into_iter().flatten());
                boundary += 1;
            }
            nodes.push(node);
        }
        nodes.extend(self.by_boundary.into_values().flatten());
        exchange.node_list = nodes.into();
        exchange.reanchor_content();
        true
    }

    fn rows_match(
        &self,
        exchange: &Exchange,
        same: impl Fn(&ExchangeNode, &ExchangeNode) -> bool,
    ) -> bool {
        let mut positions = exchange.question_row_positions();
        for (&boundary, rows) in &self.by_boundary {
            for row in rows {
                let Some(position) = positions.next() else {
                    return false;
                };
                if exchange.source_boundary(position) != boundary
                    || !same(&exchange.node_list[position], row)
                {
                    return false;
                }
            }
        }
        positions.len() == 0
    }
}

fn same_question_row(previous: &ExchangeNode, next: &ExchangeNode) -> bool {
    use ExchangeNode::QuestionPresented;
    matches!((previous, next),
        (QuestionPresented { id, question, answer },
         QuestionPresented { id: next_id, question: next_question, answer: next_answer })
         if id == next_id && question == next_question && answer == next_answer)
}

fn question_row(question: &QuestionRecord) -> Result<ExchangeNode> {
    let mut text = question.content.question.clone();
    for message in &question.discussion {
        let author = match message.kind {
            QuestionMessageKind::Clarification => "You asked",
            QuestionMessageKind::Reply => "Explanation",
            QuestionMessageKind::Answer => continue,
            QuestionMessageKind::Correction => "You corrected",
        };
        text.push_str(&format!("\n\n{author}: {}", message.text));
    }
    let answer = match &question.resolution {
        QuestionResolution::Pending => None,
        QuestionResolution::Answered { answer, .. } => {
            Some(answer_text(&question.content, answer)?)
        }
        QuestionResolution::Dismissed => Some("Dismissed by user".into()),
        QuestionResolution::Withdrawn { reason } | QuestionResolution::Retired { reason } => {
            Some(reason.clone())
        }
    };
    Ok(ExchangeNode::question_row(
        question.id.as_str(),
        crate::session::planning::PlanQuestionSet {
            id: question.id.as_str().into(),
            questions: vec![crate::session::planning::PlanQuestion {
                id: question.id.as_str().into(),
                header: format!(
                    "{}{}",
                    question.content.header,
                    if question.requirement == QuestionRequirement::Required {
                        " · Required"
                    } else {
                        ""
                    }
                ),
                question: text,
                options: question
                    .content
                    .options
                    .iter()
                    .map(|option| crate::session::planning::PlanQuestionOption {
                        recommended: option.recommended,
                        label: option.label.clone(),
                        description: option.description.clone(),
                    })
                    .collect(),
                allow_freeform: true,
            }],
        },
        answer,
    ))
}

/// Attach saved question rows to the corresponding exchanges for display.
pub(crate) fn attach_rows(
    exchanges: &mut [Exchange],
    snapshot: &QuestionSnapshot,
) -> Result<()> {
    let mut questions = HashMap::<_, Vec<_>>::new();
    for question in &snapshot.questions {
        questions
            .entry(question.exchange_id.as_str())
            .or_default()
            .push(question);
    }
    if questions.is_empty() {
        return Ok(());
    }
    // A delivered reply can belong to a continuation exchange. Its input row owns the answer.
    let replies = exchanges
        .iter()
        .flat_map(|exchange| exchange.question_replies())
        .collect();
    let placements = exchanges
        .iter()
        .map(|exchange| {
            questions
                .remove(exchange.id.as_str())
                .map(|questions| QuestionRows::prepare(exchange, questions, &replies))
                .transpose()
        })
        .collect::<Result<Vec<_>>>()?;
    for (exchange, rows) in exchanges.iter_mut().zip(placements) {
        if let Some(rows) = rows {
            rows.apply(exchange);
        }
    }
    Ok(())
}

pub(super) fn count_decision_sets(
    counts: &mut forge_exchange::question::QuestionCounts,
    exchange: &Exchange,
    interaction: Option<&crate::session::planning::PlanElicitation>,
    plan: Option<&crate::session::planning::PlanRecord>,
) {
    use crate::session::planning::{
        PlanEventContent, PlanLifecycleKind, PlanQuestionResolutionKind, PlanQuestionResponse,
    };
    let mut sets = HashMap::new();
    let mut withdrawn = BTreeSet::new();
    let mut confirmed = BTreeSet::new();
    let mut decisions = HashMap::new();
    for node in exchange.node_list.iter() {
        // Workflow counts already include the question records behind these display rows.
        if node.is_question_row() {
            continue;
        }
        match node {
            ExchangeNode::QuestionPresented {
                question, answer, ..
            } => {
                sets.insert(question.id.as_str(), question.as_ref());
                if answer.is_some() {
                    confirmed.insert(question.id.as_str());
                }
            }
            ExchangeNode::QuestionWithdrawn {
                question, answer, ..
            } => {
                sets.insert(question.id.as_str(), question);
                withdrawn.insert(question.id.as_str());
                for decision in answer {
                    decisions.insert(
                        (question.id.as_str(), decision.question_id.as_str()),
                        &decision.response,
                    );
                }
            }
            ExchangeNode::PlanEvent { event } => {
                if let PlanEventContent::Lifecycle { lifecycle, .. } = &event.content
                    && let Some(set) = &lifecycle.question
                {
                    match lifecycle.kind {
                        PlanLifecycleKind::QuestionAsked => {
                            sets.insert(set.id.as_str(), set);
                        }
                        PlanLifecycleKind::QuestionWithdrawn => {
                            withdrawn.insert(set.id.as_str());
                        }
                        PlanLifecycleKind::QuestionAnswered => {
                            confirmed.insert(set.id.as_str());
                        }
                        _ => {}
                    }
                }
            }
            ExchangeNode::ExchangeInput { prompt } => {
                if let Some(input) = &prompt.question {
                    for answer in &input.answer {
                        decisions.insert(
                            (input.set_id.as_str(), answer.question_id.as_str()),
                            &answer.response,
                        );
                    }
                }
            }
            _ => {}
        }
    }
    if let Some(interaction) = interaction.or_else(|| exchange.elicitation()) {
        sets.insert(
            interaction.question_set.id.as_str(),
            &interaction.question_set,
        );
        for answer in &interaction.answer {
            decisions.insert(
                (
                    interaction.question_set.id.as_str(),
                    answer.question_id.as_str(),
                ),
                &answer.response,
            );
        }
    }
    if let Some(elicitation) = plan.and_then(|plan| plan.elicitation.as_ref())
        && sets.contains_key(elicitation.question_set.id.as_str())
    {
        sets.insert(
            elicitation.question_set.id.as_str(),
            &elicitation.question_set,
        );
        for answer in &elicitation.answer {
            decisions.insert(
                (
                    elicitation.question_set.id.as_str(),
                    answer.question_id.as_str(),
                ),
                &answer.response,
            );
        }
    }
    for (set_id, set) in sets {
        for question in &set.questions {
            let ledger = plan.and_then(|plan| {
                plan.question_ledger.resolution.iter().find(|item| {
                    item.question_id == question.id
                        || item.content_digest == question.content_digest()
                })
            });
            if let Some(answer) = decisions.get(&(set_id, question.id.as_str())) {
                if matches!(answer, PlanQuestionResponse::Skipped) {
                    counts.withdrawn += 1;
                } else {
                    counts.answered += 1;
                }
            } else if let Some(item) = ledger {
                match item.kind {
                    PlanQuestionResolutionKind::Answered => counts.answered += 1,
                    PlanQuestionResolutionKind::Skipped | PlanQuestionResolutionKind::Withdrawn => {
                        counts.withdrawn += 1
                    }
                }
            } else if withdrawn.contains(set_id) {
                counts.withdrawn += 1;
            } else if confirmed.contains(set_id) {
                counts.answered += 1;
            } else {
                counts.pending += 1;
            }
        }
    }
}
